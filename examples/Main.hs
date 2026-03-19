{-# LANGUAGE ScopedTypeVariables, TypeFamilies, FlexibleContexts #-}
-- | Hello Text — minimal GPipe + gpipe-freetype demo.
--
-- Opens a GLFW window and renders "Hello, GPipe!" using a dynamic glyph cache.
module Main where

import Control.Monad (unless)

import Graphics.GPipe
import qualified Graphics.GPipe.Context.GLFW as GLFW

import Graphics.GPipe.Font

-- | Shader environment: the primitive array and font texture sampler input.
data ShaderEnv os = ShaderEnv
  { envPrimitives :: PrimitiveArray Triangles (B2 Float, B2 Float)
  , envTexture    :: (Texture2D os (Format RFloat), SamplerFilter RFloat, (EdgeMode2, BorderColor RFloat))
  }

screenW, screenH :: Int
screenW = 800
screenH = 600

main :: IO ()
main =
  runContextT GLFW.defaultHandleConfig $ do
    let winConf = GLFW.defaultWindowConfig "gpipe-freetype demo"
    win <- newWindow (WindowFormatColor RGBA8) winConf

    -- Create dynamic glyph cache (pre-loads ASCII)
    --   NotoSansMonoCJK-VF.otf.ttc: face 0=SC, 1=TC, 2=JP, 3=KR, 4=HK
    let fontPath = "/nix/store/p8hr52x29j5jj9lhmpx5mhfhn1fd461f-noto-fonts-cjk-sans-2.004/share/fonts/opentype/noto-cjk/NotoSansMonoCJK-VF.otf.ttc"
        cfg = (defaultCacheConfig fontPath) { gccFaceIndex = 2 }  -- JP
    cache <- newGlyphCache cfg

    let message = "Hello, GPipe!日本語"

    -- Ensure all characters (including Japanese) are in the cache
    ensureGlyphs cache message

    -- Layout text
    vertices <- cachedLayoutText cache message (V2 50 100)

    -- Upload vertex buffer
    buf :: Buffer os (B2 Float, B2 Float) <- newBuffer (length vertices)
    writeBuffer buf 0 [(tvPos v, tvUV v) | v <- vertices]

    -- Compile shader
    shader <- compileShader $ do
      samp <- newSampler2D (\s -> envTexture s)
      primitiveStream <- toPrimitiveStream envPrimitives

      let sw = fromIntegral screenW :: VFloat
          sh = fromIntegral screenH :: VFloat
          vertShader (pos, uv) =
            let V2 px py = pos
                cx = px * 2 / sw - 1
                cy = 1 - py * 2 / sh
            in  (V4 cx cy 0 1, uv)
          projected = fmap vertShader primitiveStream

      fragmentStream <- rasterize
        (const ( FrontAndBack
               , ViewPort (V2 0 0) (V2 screenW screenH)
               , DepthRange 0 1
               ))
        projected

      let coloredFrags = fmap (\uv ->
            let a = sample2D samp SampleAuto Nothing Nothing uv
            in  V4 1 1 1 a
            ) fragmentStream

      drawWindowColor
        (const (win, ContextColorOption (BlendRgbAlpha
          (FuncAdd, FuncAdd)
          (BlendingFactors SrcAlpha OneMinusSrcAlpha, BlendingFactors One Zero)
          (V4 0 0 0 0)) (pure True)))
        coloredFrags

    -- Main loop
    let fontTex = cacheTexture cache
    loop win buf fontTex shader

loop
  :: Window os RGBAFloat ()
  -> Buffer os (B2 Float, B2 Float)
  -> Texture2D os (Format RFloat)
  -> CompiledShader os (ShaderEnv os)
  -> ContextT GLFW.Handle os IO ()
loop win buf fontTex shader = do
  render $ do
    clearWindowColor win (V4 0.1 0.1 0.15 1.0)
    vertexArray <- newVertexArray buf
    let primitives = toPrimitiveArray TriangleList vertexArray
    shader $ ShaderEnv
      { envPrimitives = primitives
      , envTexture    = (fontTex, SamplerFilter Linear Linear Linear Nothing, (pure ClampToEdge, 0))
      }

  swapWindowBuffers win
  closeRequested <- GLFW.windowShouldClose win
  unless (closeRequested == Just True) $
    loop win buf fontTex shader
