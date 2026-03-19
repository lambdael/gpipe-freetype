{-# LANGUAGE PatternSynonyms #-}
-- | FreeType2 glue: load a font face and rasterize individual glyphs.
module Graphics.GPipe.Font.FreeType
  ( withFreeType
  , initFontFace
  , doneFontFace
  , readFaceMetrics
  , loadGlyph
  , hasGlyph
  , queryCellMetrics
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

-- | Initialise FreeType and load a font face for persistent use.
--   Must be paired with 'doneFontFace' when done.
--   The face index selects which face to use from a .ttc collection (0 for .ttf/.otf).
initFontFace :: FilePath -> Int -> Int -> IO (FT_Library, FT_Face)
initFontFace fontPath faceIndex pixelSize = do
  lib  <- ft_Init_FreeType
  face <- ft_New_Face lib fontPath (fromIntegral faceIndex)
  ft_Set_Pixel_Sizes face (fromIntegral pixelSize) (fromIntegral pixelSize)
  pure (lib, face)

-- | Release resources acquired by 'initFontFace'.
doneFontFace :: FT_Library -> FT_Face -> IO ()
doneFontFace lib face = do
  ft_Done_Face face
  ft_Done_FreeType lib

-- | Read line height and ascender from a loaded face (in pixels).
readFaceMetrics :: FT_Face -> IO (Int, Int)
readFaceMetrics face = do
  faceRec <- peek face
  let sizePtr = frSize faceRec
  sizeRec <- peek sizePtr
  let sm       = srMetrics sizeRec
      lineH    = fromIntegral (smHeight sm) `div` 64
      ascender = fromIntegral (smAscender sm) `div` 64
  pure (lineH, ascender)

-- | Check whether a face contains a glyph for the given character.
hasGlyph :: FT_Face -> Char -> IO Bool
hasGlyph face ch = do
  idx <- ft_Get_Char_Index face (fromIntegral (fromEnum ch))
  pure (idx /= 0)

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

-- | Query cell metrics without retaining FreeType resources.
--   Returns @(cellWidth, lineHeight, ascender)@ by loading a space glyph.
--   For .ttc files, supply the face index; for .ttf/.otf, use 0.
queryCellMetrics :: FilePath -> Int -> Int -> IO (Float, Int, Int)
queryCellMetrics fontPath faceIndex pixelSize = do
  (lib, face) <- initFontFace fontPath faceIndex pixelSize
  (lineH, ascender) <- readFaceMetrics face
  lg <- loadGlyph face ' '
  let cw = fromIntegral (gmAdvanceX (lgMetrics lg)) :: Float
  doneFontFace lib face
  pure (cw, lineH, ascender)
