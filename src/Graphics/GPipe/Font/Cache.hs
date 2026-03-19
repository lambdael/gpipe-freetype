{-# LANGUAGE ScopedTypeVariables #-}
-- | Dynamic glyph cache: rasterises glyphs on demand and uploads them
--   to a GPU texture atlas incrementally.
--
-- Usage:
--
-- @
-- cache <- newGlyphCache (defaultCacheConfig fontPath)
-- -- in render loop:
-- ensureGlyphs cache textToRender
-- let quads = cachedLayoutText cache textToRender (V2 x y)
-- -- use 'cacheTexture cache' for the sampler
-- @
module Graphics.GPipe.Font.Cache
  ( -- * Cache handle
    GlyphCache
    -- * Lifecycle
  , newGlyphCache
  , withGlyphCache
  , destroyGlyphCache
    -- * On-demand glyph loading
  , ensureGlyphs
    -- * Text layout
  , cachedLayoutText
    -- * Accessors
  , cacheTexture
  , cacheFontInfo
  , cacheLineH
  , cacheAscender
  , cacheGlyphs
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (when, forM_)
import Control.Monad.IO.Class (MonadIO, liftIO)
import qualified Data.ByteString as BS
import Data.IORef
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import qualified Data.Set as Set
import Data.Array.IO (IOUArray, newArray, writeArray, readArray)
import System.IO (hPutStrLn, stderr)
import Numeric (showHex)

import Graphics.GPipe

import Graphics.GPipe.Font.Types
import Graphics.GPipe.Font.FreeType
import FreeType.Core.Base (FT_Face, FT_Library)

------------------------------------------------------------------------
-- Types
------------------------------------------------------------------------

-- | Opaque handle to a dynamic glyph cache backed by a GPU texture.
data GlyphCache os = GlyphCache
  { gcState   :: !(IORef CacheState)
  , gcTexture :: !(Texture2D os (Format RFloat))
  , gcFace    :: !FT_Face
  , gcLib     :: !FT_Library
  , gcFallbackFaces :: ![(FT_Face, FT_Library)]
  , gcBitmap  :: !(IOUArray Int Float)  -- ^ Mutable atlas bitmap (row-major Float)
  }

-- | Mutable packing state.
data CacheState = CacheState
  { csGlyphs   :: !(Map Char GlyphRegion)
  , csCursorX   :: !Int   -- ^ Current X on current shelf
  , csCursorY   :: !Int   -- ^ Y origin of current shelf
  , csShelfH    :: !Int   -- ^ Height of current shelf
  , csAtlasW    :: !Int
  , csAtlasH    :: !Int
  , csLineH     :: !Int
  , csAscender  :: !Int
  } deriving (Show)

------------------------------------------------------------------------
-- Lifecycle
------------------------------------------------------------------------

-- | Create a new dynamic glyph cache.
--
-- Allocates a GPU texture of the configured size, initialises FreeType,
-- and pre-loads the initial character set.
newGlyphCache
  :: (MonadIO m, ContextHandler ctx)
  => GlyphCacheConfig
  -> ContextT ctx os m (GlyphCache os)
newGlyphCache cfg = do
  -- Initialise FreeType (persistent)
  (lib, face) <- liftIO $ initFontFace (gccFontPath cfg) (gccFaceIndex cfg) (gccPixelSize cfg)
  (lineH, ascender) <- liftIO $ readFaceMetrics face

  -- Allocate atlas texture
  let aw = gccAtlasWidth cfg
      ah = gccAtlasHeight cfg
  tex <- newTexture2D R8 (V2 aw ah) 1

  -- Mutable atlas bitmap (all zeros)
  bitmap <- liftIO $ newArray (0, aw * ah - 1) (0 :: Float)

  ref <- liftIO $ newIORef CacheState
    { csGlyphs  = Map.empty
    , csCursorX  = 0
    , csCursorY  = 0
    , csShelfH   = 0
    , csAtlasW   = aw
    , csAtlasH   = ah
    , csLineH    = lineH
    , csAscender = ascender
    }

  -- Initialise fallback fonts
  fallbacks <- liftIO $ mapM (\(fp, fi) -> do
    (l, f) <- initFontFace fp fi (gccPixelSize cfg)
    pure (f, l)) (gccFallbackFonts cfg)

  let cache = GlyphCache ref tex face lib fallbacks bitmap

  -- Pre-load initial characters
  ensureGlyphs cache (gccInitialChars cfg)

  pure cache

-- | Bracket-style wrapper: creates a cache, runs the action, cleans up.
withGlyphCache
  :: (MonadIO m, ContextHandler ctx)
  => GlyphCacheConfig
  -> (GlyphCache os -> ContextT ctx os m a)
  -> ContextT ctx os m a
withGlyphCache cfg action = do
  cache <- newGlyphCache cfg
  result <- action cache
  liftIO $ destroyGlyphCache cache
  pure result

-- | Release FreeType resources held by the cache.
--   The GPU texture is managed by GPipe and freed with the context.
destroyGlyphCache :: GlyphCache os -> IO ()
destroyGlyphCache cache = do
  doneFontFace (gcLib cache) (gcFace cache)
  mapM_ (\(f, l) -> doneFontFace l f) (gcFallbackFaces cache)

------------------------------------------------------------------------
-- On-demand glyph loading
------------------------------------------------------------------------

-- | Ensure all characters in the list are present in the cache.
--
-- Characters already cached are skipped.  New characters are rasterised
-- via FreeType and uploaded to the atlas texture individually per glyph.
ensureGlyphs
  :: (MonadIO m, ContextHandler ctx)
  => GlyphCache os
  -> [Char]
  -> ContextT ctx os m ()
ensureGlyphs cache chars = do
  st <- liftIO $ readIORef (gcState cache)
  let known  = Map.keysSet (csGlyphs st)
      needed = Set.toList $ Set.fromList chars `Set.difference` known

  -- Rasterise, pack, and upload each new glyph individually
  st' <- packGlyphs cache st needed
  liftIO $ writeIORef (gcState cache) st'

-- | Rasterise a list of characters and pack them into the atlas.
packGlyphs
  :: (MonadIO m, ContextHandler ctx)
  => GlyphCache os -> CacheState -> [Char]
  -> ContextT ctx os m CacheState
packGlyphs _     st []     = pure st
packGlyphs cache st (c:cs) = do
  -- メインフォントでグリフの有無を確認
  hasPrimary <- liftIO $ hasGlyph (gcFace cache) c
  let faces = if hasPrimary
              then [gcFace cache]
              else map fst (gcFallbackFaces cache) ++ [gcFace cache]
  mLg <- liftIO $ tryFaces faces c
  case mLg of
    Nothing -> packGlyphs cache st cs
    Just lg -> do
      st' <- uploadGlyph cache st c lg
      packGlyphs cache st' cs

-- | フォントリストから最初にグリフを持つフォントでロードする
tryFaces :: [FT_Face] -> Char -> IO (Maybe LoadedGlyph)
tryFaces [] _ = pure Nothing
tryFaces (f:fs) ch = do
  has <- hasGlyph f ch
  if has
    then do
      result <- try (loadGlyph f ch)
      case (result :: Either SomeException LoadedGlyph) of
        Left _   -> tryFaces fs ch
        Right lg -> pure (Just lg)
    else tryFaces fs ch

-- | Pack a single rasterised glyph into the atlas and upload its bitmap.
uploadGlyph
  :: (MonadIO m, ContextHandler ctx)
  => GlyphCache os -> CacheState -> Char -> LoadedGlyph
  -> ContextT ctx os m CacheState
uploadGlyph cache st ch lg = do
  let w  = gmWidth  (lgMetrics lg)
      h  = gmHeight (lgMetrics lg)
      aw = csAtlasW st
      ah = csAtlasH st
      pad = 1

  -- Determine placement
  let (gx, gy, cx', cy', sh') =
        if csCursorX st + w + pad <= aw
        then -- fits on current shelf
          ( csCursorX st, csCursorY st
          , csCursorX st + w + pad
          , csCursorY st
          , max (csShelfH st) h
          )
        else -- new shelf
          let ny = csCursorY st + csShelfH st + pad
          in ( 0, ny, w + pad, ny, h )

  -- Out of vertical space — log and skip
  if gy + h > ah
    then do
      liftIO $ hPutStrLn stderr $
        "GlyphCache: atlas full, skipping '" ++ [ch] ++ "' (U+" ++ showHex (fromEnum ch) "" ++ ")"
      pure st
    else do
      -- Blit glyph bitmap into the mutable atlas bitmap AND upload to GPU
      when (w > 0 && h > 0) $ do
        let bmpBytes = BS.unpack (lgBitmap lg)
            floatPixels = map (\b -> fromIntegral b / 255.0 :: Float) bmpBytes
        -- CPU bitmap (kept as source of truth)
        liftIO $ forM_ [0 .. h - 1] $ \dy ->
          forM_ [0 .. w - 1] $ \dx -> do
            let srcIdx = dy * w + dx
                dstIdx = (gy + dy) * aw + (gx + dx)
            writeArray (gcBitmap cache) dstIdx (floatPixels !! srcIdx)
        -- GPU texture: upload just this glyph's rectangle
        writeTexture2D (gcTexture cache) 0 (V2 gx gy) (V2 w h) floatPixels

      let region = GlyphRegion
            { grU0      = fromIntegral gx / fromIntegral aw
            , grV0      = fromIntegral gy / fromIntegral ah
            , grU1      = fromIntegral (gx + w) / fromIntegral aw
            , grV1      = fromIntegral (gy + h) / fromIntegral ah
            , grMetrics = lgMetrics lg
            }

      pure st
        { csGlyphs  = Map.insert ch region (csGlyphs st)
        , csCursorX  = cx'
        , csCursorY  = cy'
        , csShelfH   = sh'
        }

------------------------------------------------------------------------
-- Text layout
------------------------------------------------------------------------

-- | Lay out text using cached glyph data.
--
-- Call 'ensureGlyphs' first to make sure all characters are present.
-- Unknown characters are skipped with a default advance.
cachedLayoutText :: MonadIO m => GlyphCache os -> String -> V2 Float -> m [TextVertex]
cachedLayoutText cache text origin = do
  st <- liftIO $ readIORef (gcState cache)
  pure $ layoutFromMap (csGlyphs st) (csAscender st) (csLineH st) text origin

-- | Pure layout helper — identical logic to 'layoutText' in Font.hs.
layoutFromMap :: Map Char GlyphRegion -> Int -> Int -> String -> V2 Float -> [TextVertex]
layoutFromMap glyphs ascender lineH text (V2 startX startY) =
  go startX text
  where
    asc = fromIntegral ascender

    go _   []     = []
    go pen (c:cs) =
      case Map.lookup c glyphs of
        Nothing -> go (pen + defaultAdv) cs
        Just gr ->
          let gm  = grMetrics gr
              x0  = pen + fromIntegral (gmBearingX gm)
              y0  = startY - fromIntegral (gmBearingY gm) + asc
              x1  = x0 + fromIntegral (gmWidth gm)
              y1  = y0 + fromIntegral (gmHeight gm)
              u0  = grU0 gr; v0 = grV0 gr
              u1  = grU1 gr; v1 = grV1 gr
              quad =
                [ TextVertex (V2 x0 y0) (V2 u0 v0)
                , TextVertex (V2 x1 y0) (V2 u1 v0)
                , TextVertex (V2 x1 y1) (V2 u1 v1)
                , TextVertex (V2 x0 y0) (V2 u0 v0)
                , TextVertex (V2 x1 y1) (V2 u1 v1)
                , TextVertex (V2 x0 y1) (V2 u0 v1)
                ]
              pen' = pen + fromIntegral (gmAdvanceX gm)
          in quad ++ go pen' cs

    defaultAdv = fromIntegral lineH * 0.5

------------------------------------------------------------------------
-- Accessors
------------------------------------------------------------------------

-- | The GPU texture backing the glyph atlas.
cacheTexture :: GlyphCache os -> Texture2D os (Format RFloat)
cacheTexture = gcTexture

-- | Line height in pixels.
cacheLineH :: MonadIO m => GlyphCache os -> m Int
cacheLineH cache = csLineH <$> liftIO (readIORef (gcState cache))

-- | Ascender from baseline in pixels.
cacheAscender :: MonadIO m => GlyphCache os -> m Int
cacheAscender cache = csAscender <$> liftIO (readIORef (gcState cache))

-- | Current glyph map (for advanced use).
cacheGlyphs :: MonadIO m => GlyphCache os -> m (Map Char GlyphRegion)
cacheGlyphs cache = csGlyphs <$> liftIO (readIORef (gcState cache))

-- | Get a 'FontInfo' snapshot of the current cache state.
cacheFontInfo :: MonadIO m => GlyphCache os -> m FontInfo
cacheFontInfo cache = do
  st <- liftIO $ readIORef (gcState cache)
  pure FontInfo
    { fiGlyphs   = csGlyphs st
    , fiLineH    = csLineH st
    , fiAscender = csAscender st
    }
