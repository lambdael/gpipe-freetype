{-# LANGUAGE ScopedTypeVariables, TypeFamilies, FlexibleContexts #-}
-- | Hello Text — minimal GPipe + gpipe-freetype demo.
--
-- Opens a GLFW window and renders "Hello, GPipe!" using a font atlas.
module Main where

import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)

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
main = do
  -- Build the font atlas on the CPU side
  let fontPath = "/nix/store/dml7jig0fh35chx530ga4icf68j4qayf-dejavu-fonts-2.37/share/fonts/truetype/DejaVuSansMono.ttf"
  atlas <- buildAtlas (defaultTextConfig fontPath)
  putStrLn $ "Atlas size: " ++ show (faWidth atlas) ++ "x" ++ show (faHeight atlas)
  putStrLn $ "Glyphs loaded: " ++ show (length $ faGlyphs atlas)

  let vertices = layoutText atlas "Hello, GPipe!" (V2 50 100)

  -- Run GPipe
  runContextT GLFW.defaultHandleConfig $ do
    let winConf = GLFW.defaultWindowConfig "gpipe-freetype demo"
    win <- newWindow (WindowFormatColor RGBA8) winConf

    -- Upload atlas texture
    fontTex <- uploadAtlasTexture atlas

    -- Upload vertex buffer
    buf :: Buffer os (B2 Float, B2 Float) <- newBuffer (length vertices)
    writeBuffer buf 0 [(tvPos v, tvUV v) | v <- vertices]

    -- Compile shader
    shader <- compileShader $ do
      -- Get texture sampler
      samp <- newSampler2D (\s -> envTexture s)

      -- Vertex → primitive stream
      primitiveStream <- toPrimitiveStream envPrimitives

      -- Orthographic projection: map [0,W]×[0,H] → [-1,1]²
      let sw = fromIntegral screenW :: VFloat
          sh = fromIntegral screenH :: VFloat
          vertShader (pos, uv) =
            let V2 px py = pos
                cx = px * 2 / sw - 1
                cy = 1 - py * 2 / sh  -- flip Y
            in  (V4 cx cy 0 1, uv)
          projected = fmap vertShader primitiveStream

      -- Rasterize
      fragmentStream <- rasterize
        (const ( FrontAndBack
               , ViewPort (V2 0 0) (V2 screenW screenH)
               , DepthRange 0 1
               ))
        projected

      -- Fragment shader: sample atlas as alpha, white text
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
