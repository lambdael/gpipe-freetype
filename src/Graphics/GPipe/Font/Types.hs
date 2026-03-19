{-# LANGUAGE StrictData #-}
-- | Core types for GPipe font rendering.
module Graphics.GPipe.Font.Types
  ( -- * Glyph metrics
    GlyphMetrics(..)
    -- * Atlas
  , GlyphRegion(..)
  , FontAtlas(..)
    -- * Font info snapshot (for rendering)
  , FontInfo(..)
  , fontAtlasToInfo
    -- * Text vertex
  , TextVertex(..)
    -- * Text rendering config (static atlas)
  , TextConfig(..)
  , defaultTextConfig
    -- * Dynamic glyph cache config
  , GlyphCacheConfig(..)
  , defaultCacheConfig
  ) where

import Data.Map.Strict (Map)
import Data.ByteString (ByteString)
import Linear (V2(..))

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

-- | Lightweight snapshot of font data for rendering.
--   Contains only the fields needed by the renderer.
data FontInfo = FontInfo
  { fiGlyphs   :: !(Map Char GlyphRegion)
  , fiLineH    :: !Int
  , fiAscender :: !Int
  } deriving (Show)

-- | Extract a 'FontInfo' from a 'FontAtlas'.
fontAtlasToInfo :: FontAtlas -> FontInfo
fontAtlasToInfo atlas = FontInfo
  { fiGlyphs   = faGlyphs atlas
  , fiLineH    = faLineH atlas
  , fiAscender = faAscender atlas
  }

-- | A single vertex for text rendering.
--   Each glyph quad is made of 6 TextVertex values (two triangles).
data TextVertex = TextVertex
  { tvPos :: !(V2 Float)   -- ^ Screen-space position (pixels)
  , tvUV  :: !(V2 Float)   -- ^ Texture coordinate into the atlas
  } deriving (Show, Eq)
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

-- | Configuration for the dynamic glyph cache.
data GlyphCacheConfig = GlyphCacheConfig
  { gccFontPath     :: !FilePath   -- ^ Path to .ttf / .otf file
  , gccFaceIndex    :: !Int        -- ^ Face index (0 for .ttf/.otf, 0–4 for .ttc)
  , gccPixelSize    :: !Int        -- ^ Pixel size for rasterization
  , gccAtlasWidth   :: !Int        -- ^ Atlas texture width  (pixels, power of 2)
  , gccAtlasHeight  :: !Int        -- ^ Atlas texture height (pixels, power of 2)
  , gccInitialChars :: ![Char]     -- ^ Characters to pre-load at creation
  , gccFallbackFonts :: ![(FilePath, Int)]  -- ^ Fallback fonts: [(path, faceIndex)]
  } deriving (Show, Eq)

-- | Sensible defaults: 2048×2048 atlas, pre-load ASCII printable, face index 0.
defaultCacheConfig :: FilePath -> GlyphCacheConfig
defaultCacheConfig fontPath = GlyphCacheConfig
  { gccFontPath     = fontPath
  , gccFaceIndex    = 0
  , gccPixelSize    = 48
  , gccAtlasWidth   = 2048
  , gccAtlasHeight  = 2048
  , gccInitialChars = [' '..'~']
  , gccFallbackFonts = []
  }
