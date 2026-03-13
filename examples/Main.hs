-- | Hello Text — minimal GPipe + gpipe-freetype demo.
--
-- Opens a GLFW window and renders "Hello, GPipe!" using a font atlas.
module Main where

import Control.Monad (unless)
import qualified Data.ByteString as BS

import Graphics.GPipe
import qualified Graphics.GPipe.Context.GLFW as GLFW

import Graphics.GPipe.Font
import Linear (V2(..), V4(..), M44, identity, (!*!))

main :: IO ()
main = do
  -- Build the font atlas on the CPU side
  let fontPath = "/usr/share/fonts/truetype/dejavu/DejaVuSansMono.ttf"
  atlas <- buildAtlas (defaultTextConfig fontPath)
  putStrLn $ "Atlas size: " ++ show (faWidth atlas) ++ "x" ++ show (faHeight atlas)
  putStrLn $ "Glyphs loaded: " ++ show (length $ faGlyphs atlas)

  -- Run GPipe
  runContextT GLFW.defaultHandleConfig $ do
    let winConf = GLFW.defaultWindowConfig "gpipe-freetype demo"

    win <- newWindow (WindowFormatColor RGBA8) winConf

    -- Upload atlas texture
    fontTex <- uploadAtlasTexture atlas

    -- Create the text geometry
    let screenW = 800 :: Float
        screenH = 600 :: Float
        vertices = layoutText atlas "Hello, GPipe!" (V2 50 100)

    -- Upload vertex buffer
    buf <- newBuffer (length vertices)
    writeBuffer buf 0 [(tvPos v, tvUV v) | v <- vertices]

    -- Create a sampler
    -- Main loop
    loop win buf fontTex screenW screenH

loop
  :: Window os RGBAFloat ()
  -> Buffer os (B2 Float, B2 Float)
  -> Texture2D os (Format RFloat)
  -> Float -> Float
  -> ContextT GLFW.Handle os IO ()
loop win buf fontTex screenW screenH = do
  -- Build orthographic projection matrix
  let proj = orthoProj 0 screenW screenH 0 (-1) 1

  -- Render
  render $ do
    clearWindowColor win (V4 0.1 0.1 0.15 1.0)

    vertexArray <- newVertexArray buf
    let primitives = toPrimitiveArray TriangleList vertexArray

    -- Text shader: sample from R8 atlas, use as alpha
    samp <- newSampler2D (fontTex,
              SamplerFilter Linear Linear Linear Nothing,
              (pure ClampToEdge, undefined))

    let fragShader (uv, _) = sample2D samp SampleAuto Nothing Nothing uv

    -- Projection is applied in the vertex shader
    let vertShader (pos, uv) = (projPos, uv)
          where
            p = V4 (pos ^._x) (pos ^._y) 0 1
            projPos = proj !* p

    let shaderProg = do
          primitiveStream <- toPrimitiveStream primitives
          let projected = fmap vertShader primitiveStream
          fragmentStream <- rasterize
            (const (FrontAndBack, ViewPort (V2 0 0) (V2 (round screenW) (round screenH)), DepthRange 0 1))
            projected
          let coloredFrags = fmap (\(uv, _frontFacing) ->
                let a = sample2D samp SampleAuto Nothing Nothing uv
                in V4 1 1 1 a
                ) fragmentStream
          drawWindowColor
            (const (win, ContextColorOption (BlendRgbAlpha
              (FuncAdd, FuncAdd)
              (BlendingFactors SrcAlpha OneMinusSrcAlpha, BlendingFactors One Zero)
              (V4 0 0 0 0)) (pure True)))
            coloredFrags

    shaderProg

  swapWindowBuffers win

  closeRequested <- GLFW.windowShouldClose win
  unless (closeRequested == Just True) $
    loop win buf fontTex screenW screenH

-- | Build a 4x4 orthographic projection matrix (row-major).
orthoProj :: Float -> Float -> Float -> Float -> Float -> Float -> M44 (S V Float)
orthoProj l r b t n f =
  V4 (V4 (2/(r-l))  0        0            (-(r+l)/(r-l)))
     (V4 0          (2/(t-b)) 0            (-(t+b)/(t-b)))
     (V4 0          0         (-2/(f-n))   (-(f+n)/(f-n)))
     (V4 0          0         0            1)
