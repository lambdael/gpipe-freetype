-- | Public API for GPipe font rendering.
--
-- Usage:
--
-- @
-- import Graphics.GPipe
-- import Graphics.GPipe.Font
--
-- -- In your ContextT:
-- atlas <- liftIO $ buildAtlas (defaultTextConfig "/path/to/font.ttf")
-- fontTex <- uploadAtlasTexture atlas
-- let quads = layoutText atlas "Hello, GPipe!" (V2 100 100)
-- @
module Graphics.GPipe.Font
  ( -- * Atlas building (static)
    buildAtlas
  , TextConfig(..)
  , defaultTextConfig
    -- * Atlas upload (GPipe Texture2D)
  , uploadAtlasTexture
    -- * Text layout → quad vertices
  , layoutText
  , TextVertex(..)
    -- * Dynamic glyph cache
  , GlyphCache
  , GlyphCacheConfig(..)
  , defaultCacheConfig
  , newGlyphCache
  , withGlyphCache
  , destroyGlyphCache
  , ensureGlyphs
  , cachedLayoutText
  , cacheTexture
  , cacheFontInfo
  , cacheLineH
  , cacheAscender
  , cacheGlyphs
    -- * Re-exports
  , FontAtlas(..)
  , FontInfo(..)
  , fontAtlasToInfo
  , GlyphRegion(..)
  , GlyphMetrics(..)
    -- * Font metrics query
  , queryCellMetrics
  ) where

import qualified Data.ByteString as BS
import qualified Data.Map.Strict as Map
import Control.Monad.IO.Class (MonadIO)

import Graphics.GPipe
import Graphics.GPipe.Font.Types
import Graphics.GPipe.Font.Atlas (buildAtlas)
import Graphics.GPipe.Font.FreeType (queryCellMetrics)
import Graphics.GPipe.Font.Cache

-- | A single vertex for text rendering.
--   Each glyph quad is made of 4 TextVertex values (or 6 for triangles).
-- (Re-exported from Types)

-- | Upload a 'FontAtlas' as a GPipe 'Texture2D' with R8 format.
uploadAtlasTexture
  :: (MonadIO m, ContextHandler ctx)
  => FontAtlas
  -> ContextT ctx os m (Texture2D os (Format RFloat))
uploadAtlasTexture atlas = do
  let w = faWidth atlas
      h = faHeight atlas
      size = V2 w h
  tex <- newTexture2D R8 size 1
  -- Convert ByteString to pixel list
  let pixels = map (\b -> fromIntegral b / 255.0 :: Float) (BS.unpack (faBitmap atlas))
  writeTexture2D tex 0 0 size pixels
  pure tex

-- | Lay out a string of text as a list of textured quads.
--
-- Each character produces 6 vertices (two triangles).
-- Positions are in screen pixels, origin at (x, y) where y is the baseline.
layoutText :: FontAtlas -> String -> V2 Float -> [TextVertex]
layoutText atlas text (V2 startX startY) =
  go startX text
  where
    ascender = fromIntegral (faAscender atlas)

    go _   []     = []
    go pen (c:cs) =
      case Map.lookup c (faGlyphs atlas) of
        Nothing -> go (pen + defaultAdvance) cs  -- skip unknown chars
        Just gr ->
          let gm  = grMetrics gr
              -- Glyph quad position (screen pixels)
              x0  = pen + fromIntegral (gmBearingX gm)
              y0  = startY - fromIntegral (gmBearingY gm) + ascender
              x1  = x0 + fromIntegral (gmWidth gm)
              y1  = y0 + fromIntegral (gmHeight gm)
              -- UV coords
              u0  = grU0 gr; v0 = grV0 gr
              u1  = grU1 gr; v1 = grV1 gr
              -- Two triangles (CCW)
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

    defaultAdvance = fromIntegral (faLineH atlas) * 0.5
