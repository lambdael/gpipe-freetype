-- | Texture atlas packing: rasterize a set of glyphs via FreeType
--   and pack them into a single R8 bitmap with UV lookup.
module Graphics.GPipe.Font.Atlas
  ( buildAtlas
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (sortBy)
import Data.Ord (Down(..), comparing)
import Data.Word (Word8)
import Foreign.Storable (peek)

import FreeType.Core.Base hiding (gmWidth, gmHeight, gmHoriBearingX, gmHoriBearingY, gmHoriAdvance, gmVertBearingX, gmVertBearingY, gmVertAdvance)

import Graphics.GPipe.Font.Types
import Graphics.GPipe.Font.FreeType

-- | Build a 'FontAtlas' from a 'TextConfig'.
--
-- Rasterizes every character in 'tcCharSet', packs them into a
-- power-of-two texture using a simple shelf-packing algorithm,
-- and returns the atlas with UV lookup per character.
buildAtlas :: TextConfig -> IO FontAtlas
buildAtlas cfg = do
  withFreeType (tcFontPath cfg) (tcPixelSize cfg) $ \face -> do
    -- Rasterize all glyphs
    glyphs <- mapM (\ch -> (ch,) <$> loadGlyph face ch) (tcCharSet cfg)

    -- Read face metrics for line height / ascender
    faceRec <- peek face
    let sizePtr = frSize faceRec
    sizeRec <- peek sizePtr
    let sm       = srMetrics sizeRec
        lineH    = fromIntegral (smHeight sm) `div` 64
        ascender = fromIntegral (smAscender sm) `div` 64

    -- Sort glyphs by height (tallest first) for better packing
    let sorted = sortBy (comparing (Down . gmHeight . lgMetrics . snd)) glyphs

    -- Estimate atlas size (start with a reasonable width, grow height)
    let atlasW = nextPow2 (tcPixelSize cfg * 16)  -- e.g. 768 → 1024
        (regions, atlasH) = shelfPack atlasW sorted

    -- Blit all glyphs into the atlas bitmap
    let bitmap = blitGlyphs atlasW atlasH regions

    pure FontAtlas
      { faWidth    = atlasW
      , faHeight   = atlasH
      , faBitmap   = bitmap
      , faGlyphs   = Map.fromList
          [ (ch, toGlyphRegion atlasW atlasH x y gm)
          | (ch, (x, y, gm)) <- regions
          ]
      , faLineH    = lineH
      , faAscender = ascender
      }

-- | Simple shelf-packing: place glyphs left-to-right in rows ("shelves").
-- Returns (char, (x, y, LoadedGlyph)) positions and the final atlas height.
shelfPack :: Int -> [(Char, LoadedGlyph)] -> ([(Char, (Int, Int, LoadedGlyph))], Int)
shelfPack atlasW glyphs = go glyphs 0 0 0 []
  where
    padding = 1  -- 1px padding between glyphs

    go [] _curX curY shelfH acc =
      (reverse acc, nextPow2 (curY + shelfH))

    go ((ch, lg):rest) curX curY shelfH acc
      -- Does this glyph fit on the current shelf?
      | curX + w + padding <= atlasW =
          go rest (curX + w + padding) curY (max shelfH h)
             ((ch, (curX, curY, lg)) : acc)
      -- Start a new shelf
      | otherwise =
          let newY = curY + shelfH + padding
          in go ((ch, lg):rest) 0 newY 0 acc
      where
        w = gmWidth (lgMetrics lg)
        h = gmHeight (lgMetrics lg)

-- | Blit all glyphs into a zero-initialized atlas bitmap.
blitGlyphs :: Int -> Int -> [(Char, (Int, Int, LoadedGlyph))] -> ByteString
blitGlyphs atlasW atlasH regions =
  fst $ BS.unfoldrN (atlasW * atlasH) gen (0, 0, glyphMap)
  where
    -- Build a map from (x, y) -> pixel value for fast lookup
    -- This is O(n) per pixel which is slow, but correct & simple.
    -- For a production version, use a mutable vector.
    glyphMap = buildPixelMap atlasW regions

    gen (px, py, gmap)
      | py >= atlasH = Nothing
      | otherwise =
          let val = Map.findWithDefault 0 (px, py) gmap
              px' = px + 1
              (px'', py') = if px' >= atlasW then (0, py + 1) else (px', py)
          in Just (val, (px'', py', gmap))

-- | Build a sparse pixel map from glyph data.
buildPixelMap :: Int -> [(Char, (Int, Int, LoadedGlyph))] -> Map (Int, Int) Word8
buildPixelMap _atlasW regions =
  Map.fromList
    [ ((gx + dx, gy + dy), BS.index bmp (dy * w + dx))
    | (_ch, (gx, gy, lg)) <- regions
    , let bmp = lgBitmap lg
          w = gmWidth (lgMetrics lg)
          h = gmHeight (lgMetrics lg)
    , dx <- [0 .. w - 1]
    , dy <- [0 .. h - 1]
    , dy * w + dx < BS.length bmp
    ]

-- | Convert pixel coordinates to normalised UV region.
toGlyphRegion :: Int -> Int -> Int -> Int -> LoadedGlyph -> GlyphRegion
toGlyphRegion atlasW atlasH gx gy lg = GlyphRegion
  { grU0      = fromIntegral gx / fromIntegral atlasW
  , grV0      = fromIntegral gy / fromIntegral atlasH
  , grU1      = fromIntegral (gx + w) / fromIntegral atlasW
  , grV1      = fromIntegral (gy + h) / fromIntegral atlasH
  , grMetrics = lgMetrics lg
  }
  where
    w = gmWidth (lgMetrics lg)
    h = gmHeight (lgMetrics lg)

-- | Next power of two >= n.
nextPow2 :: Int -> Int
nextPow2 n
  | n <= 0    = 1
  | otherwise = head $ dropWhile (< n) $ iterate (* 2) 1
