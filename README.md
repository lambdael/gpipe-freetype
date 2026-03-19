# gpipe-freetype

GPU text rendering for [GPipe](https://hackage.haskell.org/package/GPipe) using FreeType2.

Rasterises font glyphs into a texture atlas and renders text as textured quads
via GPipe's type-safe shader DSL. Supports Unicode (CJK, emoji, etc.) through
on-demand glyph rasterisation.

## Features

- **Dynamic glyph cache** — rasterises only the characters you actually display,
  uploaded incrementally to a GPU texture via `writeTexture2D`
- **Static atlas** — pre-build an atlas for a fixed character set (legacy API)
- **TrueType Collection (.ttc) support** — select individual faces by index
- **Shelf-packing** layout for compact atlas utilisation
- **Pure Haskell** — no C shims beyond the `freetype2` bindings

## Quick start

### Dynamic glyph cache (recommended)

```haskell
import Graphics.GPipe
import Graphics.GPipe.Font

main :: IO ()
main = runContextT handleConfig $ do
  win <- newWindow (WindowFormatColor RGBA8) winConf

  -- 1. Create cache (pre-loads ASCII, 2048×2048 atlas)
  let cfg = (defaultCacheConfig "/path/to/font.ttf")
  cache <- newGlyphCache cfg

  -- 2. Ensure characters are rasterised
  let msg = "Hello, GPipe!日本語"
  ensureGlyphs cache msg

  -- 3. Get vertices for rendering
  vertices <- cachedLayoutText cache msg (V2 50 100)

  -- 4. Use cacheTexture as your sampler source
  let fontTex = cacheTexture cache

  -- ... set up shader, vertex buffer, render loop ...
```

### TrueType Collection (.ttc)

For fonts bundled as `.ttc` (e.g. Noto CJK), set the face index:

```haskell
let cfg = (defaultCacheConfig "/path/to/NotoSansMonoCJK-VF.otf.ttc")
            { gccFaceIndex = 2 }  -- 0=SC, 1=TC, 2=JP, 3=KR, 4=HK
cache <- newGlyphCache cfg
```

### Static atlas (legacy)

```haskell
atlas <- buildAtlas (defaultTextConfig "/path/to/font.ttf")
fontTex <- uploadAtlasTexture atlas
let vertices = layoutText atlas "Hello!" (V2 50 100)
```

## API overview

### Dynamic cache (`Graphics.GPipe.Font.Cache`)

| Function | Description |
|---|---|
| `newGlyphCache` | Create cache, allocate GPU texture, pre-load initial chars |
| `withGlyphCache` | Bracket-style: create → use → destroy |
| `destroyGlyphCache` | Release FreeType resources |
| `ensureGlyphs` | Rasterise & upload any missing characters |
| `cachedLayoutText` | Lay out a string as textured quad vertices |
| `cacheTexture` | Get the backing `Texture2D` for the shader sampler |
| `cacheLineH` | Line height in pixels |
| `cacheAscender` | Ascender from baseline in pixels |
| `cacheGlyphs` | Current `Map Char GlyphRegion` |

### Configuration

```haskell
data GlyphCacheConfig = GlyphCacheConfig
  { gccFontPath     :: FilePath  -- path to .ttf / .otf / .ttc
  , gccFaceIndex    :: Int       -- face index (0 for single-face fonts)
  , gccPixelSize    :: Int       -- rasterisation size (default: 48)
  , gccAtlasWidth   :: Int       -- texture width  (default: 2048)
  , gccAtlasHeight  :: Int       -- texture height (default: 2048)
  , gccInitialChars :: [Char]    -- pre-loaded charset (default: ASCII 32..126)
  }
```

### Text vertex

Each character produces 6 `TextVertex` values (two triangles):

```haskell
data TextVertex = TextVertex
  { tvPos :: V2 Float   -- screen-space position (pixels)
  , tvUV  :: V2 Float   -- texture coordinate into the atlas
  }
```

## How it works

```
Text to render: "Hello, 世界"
        │
        ▼
┌─ ensureGlyphs ──────────────────────────────┐
│  For each char:                              │
│    Cache hit?  → skip                        │
│    Cache miss? → FreeType rasterise          │
│                → shelf-pack into atlas       │
│                → writeTexture2D (sub-region) │
│                → store GlyphRegion in Map    │
└──────────────────────────────────────────────┘
        │
        ▼
┌─ cachedLayoutText ───────────────────────────┐
│  For each char:                              │
│    Look up GlyphRegion (UV + metrics)        │
│    Emit 6 vertices (2 triangles) with:       │
│      - screen position (bearing + advance)   │
│      - UV coords into atlas texture          │
└──────────────────────────────────────────────┘
        │
        ▼
  GPU shader samples atlas texture (R8)
  as alpha channel → blended text on screen
```

## Shader setup

The atlas is a single-channel (R8) texture. A typical fragment shader:

```haskell
-- Sample the atlas as an alpha value
let a = sample2D sampler SampleAuto Nothing Nothing uv
-- White text with alpha blending
in  V4 1 1 1 a
```

Use alpha blending:

```haskell
BlendRgbAlpha
  (FuncAdd, FuncAdd)
  (BlendingFactors SrcAlpha OneMinusSrcAlpha, BlendingFactors One Zero)
  (V4 0 0 0 0)
```

## Building

```bash
cabal build
```

### Running the example

```bash
cabal run gpipe-hello-text
```

## Dependencies

- [GPipe](https://hackage.haskell.org/package/GPipe) (>= 2.2)
- [freetype2](https://hackage.haskell.org/package/freetype2) (>= 0.2)
- [linear](https://hackage.haskell.org/package/linear)
- [GPipe-GLFW](https://hackage.haskell.org/package/GPipe-GLFW) (example only)

## License

MIT
