{-# LANGUAGE StrictData #-}
-- | Core types for GPipe font rendering.
module Graphics.GPipe.Font.Types
  ( -- * Glyph metrics
    GlyphMetrics(..)
    -- * Atlas
  , GlyphRegion(..)
  , FontAtlas(..)
    -- * Text rendering config
  , TextConfig(..)
  , defaultTextConfig
  ) where

import Data.Map.Strict (Map)
import Data.Word (Word8)
import Data.ByteString (ByteString)

-- | Metrics for a single rendered glyph, in pixels.
data GlyphMetrics = GlyphMetrics
  { gmWidth    :: !Int    -- ^ Bitmap width in pixels
  , gmHeight   :: !Int    -- ^ Bitmap height in pixels
  , gmBearingX :: !Int    -- ^ Left-side bearing (pixels)
  , gmBearingY :: !Int    -- ^ Top bearing (pixels from baseline)
  , gmAdvanceX :: !Int    -- ^ Horizontal advance (pixels, 26.6 fixed → rounded)
  } deriving (Show, Eq)

-- | Where a glyph lives in the atlas texture, in normalised UV coordinates.
data GlyphRegion = GlyphRegion
  { grU0      :: !Float   -- ^ Left   U (0..1)
  , grV0      :: !Float   -- ^ Top    V (0..1)
  , grU1      :: !Float   -- ^ Right  U (0..1)
  , grV1      :: !Float   -- ^ Bottom V (0..1)
  , grMetrics :: !GlyphMetrics
  } deriving (Show, Eq)

-- | A font atlas: a single-channel bitmap + lookup table of glyph regions.
data FontAtlas = FontAtlas
  { faWidth   :: !Int                  -- ^ Atlas texture width  (pixels)
  , faHeight  :: !Int                  -- ^ Atlas texture height (pixels)
  , faBitmap  :: !ByteString           -- ^ Raw R8 bitmap data (row-major)
  , faGlyphs  :: !(Map Char GlyphRegion) -- ^ Per-character UV + metrics
  , faLineH   :: !Int                  -- ^ Line height (pixels)
  , faAscender :: !Int                 -- ^ Ascender from baseline (pixels)
  } deriving (Show)

-- | Configuration for text rendering.
data TextConfig = TextConfig
  { tcFontPath  :: !FilePath   -- ^ Path to .ttf / .otf file
  , tcPixelSize :: !Int        -- ^ Pixel size for rasterization
  , tcCharSet   :: ![Char]     -- ^ Characters to include in the atlas
  } deriving (Show, Eq)

-- | Sensible defaults: ASCII printable range at 48px.
defaultTextConfig :: FilePath -> TextConfig
defaultTextConfig fontPath = TextConfig
  { tcFontPath  = fontPath
  , tcPixelSize = 48
  , tcCharSet   = [' '..'~']   -- ASCII 32..126
  }
