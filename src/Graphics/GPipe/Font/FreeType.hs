{-# LANGUAGE PatternSynonyms #-}
-- | FreeType2 glue: load a font face and rasterize individual glyphs.
module Graphics.GPipe.Font.FreeType
  ( withFreeType
  , loadGlyph
  , LoadedGlyph(..)
  ) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Foreign.Ptr (Ptr, plusPtr)
import Foreign.Storable (peek)

import FreeType.Core.Base hiding (gmWidth, gmHeight, gmHoriBearingX, gmHoriBearingY, gmHoriAdvance, gmVertBearingX, gmVertBearingY, gmVertAdvance)
import FreeType.Core.Types

import Graphics.GPipe.Font.Types (GlyphMetrics(..))

-- | A glyph that has been rasterized by FreeType.
data LoadedGlyph = LoadedGlyph
  { lgBitmap  :: !ByteString   -- ^ Raw 8-bit grayscale bitmap (row-major)
  , lgMetrics :: !GlyphMetrics
  } deriving (Show)

-- | Run an action with an initialized FreeType library + loaded face.
withFreeType :: FilePath -> Int -> (FT_Face -> IO a) -> IO a
withFreeType fontPath pixelSize action =
  ft_With_FreeType $ \lib ->
    ft_With_Face lib fontPath 0 $ \face -> do
      ft_Set_Pixel_Sizes face (fromIntegral pixelSize) (fromIntegral pixelSize)
      action face

-- | Load and rasterize a single character glyph.
loadGlyph :: FT_Face -> Char -> IO LoadedGlyph
loadGlyph face ch = do
  ft_Load_Char face (fromIntegral (fromEnum ch)) FT_LOAD_RENDER

  -- Read the glyph slot
  faceRec <- peek face
  let slot = frGlyph faceRec
  slotRec <- peek slot

  let bitmap     = gsrBitmap slotRec
      bitmapLeft = gsrBitmap_left slotRec
      bitmapTop  = gsrBitmap_top slotRec
      advance    = gsrAdvance slotRec

  -- Extract bitmap dimensions from FT_Bitmap fields
  let w   = fromIntegral (bWidth bitmap)  :: Int
      h   = fromIntegral (bRows bitmap)   :: Int
      p   = fromIntegral (bPitch bitmap)  :: Int
      buf = bBuffer bitmap

  -- Copy bitmap data row by row (pitch may differ from width)
  bitmapData <- copyBitmapRows buf w h p

  let gm = GlyphMetrics
        { gmWidth    = w
        , gmHeight   = h
        , gmBearingX = fromIntegral bitmapLeft
        , gmBearingY = fromIntegral bitmapTop
        , gmAdvanceX = fromIntegral (vX advance) `div` 64
        }

  pure $ LoadedGlyph
    { lgBitmap  = bitmapData
    , lgMetrics = gm
    }

-- | Copy bitmap row by row, handling pitch != width.
copyBitmapRows :: Ptr FT_Byte -> Int -> Int -> Int -> IO ByteString
copyBitmapRows _   _     0      _     = pure BS.empty
copyBitmapRows buf width height pitch =
  BS.concat <$> mapM copyRow [0 .. height - 1]
  where
    copyRow row =
      BS.packCStringLen (plusPtr buf (row * pitch), width)
