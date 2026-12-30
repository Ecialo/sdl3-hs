{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Example     : GPUPullSpriteBatch
-- Description : Demonstrates a pull-based vertex shader workflow.
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Ported from SDL_gpu_examples/PullSpriteBatch.c
module Main where

import Control.Monad (forM, void)
import Data.Word (Word32)
import Foreign.C.Types (CFloat)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import GPUCommon
import Linear (M44, ortho, transpose)
import SDL3
import System.FilePath ((</>))

-- | Constants
spriteCount :: Word32
spriteCount = 8192

-- | Resources
data AppResources = AppResources
  { resRenderPipeline :: SDLGPUGraphicsPipeline,
    resSampler :: SDLGPUSampler,
    resTexture :: SDLGPUTexture,
    resSpriteStorageTransferBuffer :: SDLGPUTransferBuffer,
    resSpriteStorageBuffer :: SDLGPUBuffer
  }

main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU PullSpriteBatch",
        appWindowFlags = [],
        appCreate = createResources,
        appRender = renderFrameGPU,
        appHandleEvent = \_ _ _ -> return False,
        appRelease = releaseResources
      }

-- | createResources
createResources :: Context -> IO (Maybe AppResources)
createResources Context {..} = do
  -- Shaders
  vertShader <- loadShader contextDevice "PullSpriteBatch.vert" SDL_GPU_SHADERSTAGE_VERTEX (defaultShaderCreateInfo {shaderNumStorageBuffers = 1, shaderNumUniformBuffers = 1})
  fragShader <- loadShader contextDevice "TexturedQuadColor.frag" SDL_GPU_SHADERSTAGE_FRAGMENT (defaultShaderCreateInfo {shaderNumSamplers = 1})

  case (vertShader, fragShader) of
    (Just vs, Just fs) -> do
      swapchainFormat <- sdlGetGPUSwapchainTextureFormat contextDevice contextWindow

      let renderPipelineCI =
            (defaultGraphicsPipelineCreateInfo vs fs swapchainFormat)
              { vertexInputState = SDLGPUVertexInputState [] [],
                targetInfo =
                  (defaultGraphicsPipelineTargetInfo swapchainFormat)
                    { colorTargets =
                        [ (defaultColorTargetDescription {targetFormat = swapchainFormat})
                            { targetBlendState =
                                defaultColorTargetBlendState
                                  { enableBlend = True,
                                    blendOp = SDL_GPU_BLENDOP_ADD,
                                    alphaOp = SDL_GPU_BLENDOP_ADD,
                                    srcColorFactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA,
                                    dstColorFactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA,
                                    srcAlphaFactor = SDL_GPU_BLENDFACTOR_SRC_ALPHA,
                                    dstAlphaFactor = SDL_GPU_BLENDFACTOR_ONE_MINUS_SRC_ALPHA
                                  }
                            }
                        ]
                    }
              }

      maybeRenderPipeline <- sdlCreateGPUGraphicsPipeline contextDevice renderPipelineCI
      maybeAtlasSurface <- loadImage ("Content" </> "Images" </> "ravioli_atlas.bmp")

      case (maybeRenderPipeline, maybeAtlasSurface) of
        (Just rp, Just surfPtr) -> do
          surf <- peek surfPtr
          let w = fromIntegral $ surfaceW surf
              h = fromIntegral $ surfaceH surf

          let texCI = (defaultTextureCreateInfo w h) {texInfoUsage = SDL_GPU_TEXTUREUSAGE_SAMPLER}
          maybeTex <- sdlCreateGPUTexture contextDevice texCI

          let samplerCI =
                (defaultSamplerCreateInfo SDL_GPU_FILTER_NEAREST)
                  { samplerAddressModeU = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE,
                    samplerAddressModeV = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE,
                    samplerAddressModeW = SDL_GPU_SAMPLERADDRESSMODE_CLAMP_TO_EDGE,
                    samplerMipmapMode = SDL_GPU_SAMPLERMIPMAPMODE_NEAREST
                  }
          maybeSamp <- sdlCreateGPUSampler contextDevice samplerCI

          let instSize = fromIntegral $ sizeOf (undefined :: ComputeSpriteInstance)

          maybeStorageTB <- createTransferBuffer contextDevice (spriteCount * instSize) SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD "SpriteStorageTransfer"
          maybeStorageBuf <- createGPUBuffer contextDevice SDL_GPU_BUFFERUSAGE_GRAPHICS_STORAGE_READ (spriteCount * instSize) "SpriteStorageBuffer"

          case (maybeTex, maybeSamp, maybeStorageTB, maybeStorageBuf) of
            (Just tex, Just samp, Just stb, Just sb) -> do
              maybeAtlasTB <- createTransferBuffer contextDevice (fromIntegral $ w * h * 4) SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD "AtlasTransfer"

              case maybeAtlasTB of
                Just atb -> do
                  mAtlasPtr <- sdlMapGPUTransferBuffer contextDevice atb False
                  case mAtlasPtr of
                    Just ptr -> copyBytes ptr (castPtr $ surfacePixels surf) (fromIntegral $ w * h * 4) >> sdlUnmapGPUTransferBuffer contextDevice atb
                    Nothing -> return ()

                  maybeCmd <- sdlAcquireGPUCommandBuffer contextDevice
                  case maybeCmd of
                    Just cmd -> do
                      maybeCP <- sdlBeginGPUCopyPass cmd
                      case maybeCP of
                        Just cp_pass -> do
                          let texTrans = SDLGPUTextureTransferInfo atb 0 0 0
                          let texRegion = SDLGPUTextureRegion tex 0 0 0 0 0 (fromIntegral w) (fromIntegral h) 1
                          sdlUploadToGPUTexture cp_pass texTrans texRegion False

                          sdlEndGPUCopyPass cp_pass
                        Nothing -> return ()
                      void $ sdlSubmitGPUCommandBuffer cmd
                    Nothing -> return ()

                  sdlReleaseGPUTransferBuffer contextDevice atb
                  sdlDestroySurface surfPtr
                  sdlReleaseGPUShader contextDevice vs
                  sdlReleaseGPUShader contextDevice fs

                  return $ Just $ AppResources rp samp tex stb sb
                _ -> return Nothing
            _ -> return Nothing
        _ -> return Nothing
    _ -> return Nothing

-- | releaseResources
releaseResources :: Context -> AppResources -> IO ()
releaseResources Context {..} AppResources {..} = do
  sdlReleaseGPUGraphicsPipeline contextDevice resRenderPipeline
  sdlReleaseGPUSampler contextDevice resSampler
  sdlReleaseGPUTexture contextDevice resTexture
  sdlReleaseGPUTransferBuffer contextDevice resSpriteStorageTransferBuffer
  sdlReleaseGPUBuffer contextDevice resSpriteStorageBuffer

-- | atlas coords
uCoords, vCoords :: [CFloat]
uCoords = [0.0, 0.5, 0.0, 0.5]
vCoords = [0.0, 0.0, 0.5, 0.5]

-- | renderFrameGPU
renderFrameGPU :: Context -> Frame -> AppResources -> IO ()
renderFrameGPU context@Context {..} _ AppResources {..} =
  withCommandBuffer context $ \cmd ->
    withSwapchainTexture context cmd $ \swapTex _ _ -> do
      let instSize = fromIntegral $ sizeOf (undefined :: ComputeSpriteInstance)
      mPtr <- sdlMapGPUTransferBuffer contextDevice resSpriteStorageTransferBuffer True
      case mPtr of
        Just ptr -> do
          instances <- forM [0 .. spriteCount - 1] $ \_ -> do
            ravioli <- rand 4
            x <- rand 640
            y <- rand 480
            rot <- randf
            let u = uCoords !! fromIntegral ravioli
                v = vCoords !! fromIntegral ravioli
            return $
              ComputeSpriteInstance
                { csiX = fromIntegral x,
                  csiY = fromIntegral y,
                  csiZ = 0,
                  csiRotation = rot * 3.14159 * 2,
                  csiW = 32,
                  csiH = 32,
                  csiPaddingA = 0,
                  csiPaddingB = 0,
                  csiTexU = u,
                  csiTexV = v,
                  csiTexW = 0.5,
                  csiTexH = 0.5,
                  csiR = 1,
                  csiG = 1,
                  csiB = 1,
                  csiA = 1
                }
          pokeArray (castPtr ptr) instances
          sdlUnmapGPUTransferBuffer contextDevice resSpriteStorageTransferBuffer
        Nothing -> return ()

      withCopyPass cmd $ \cp -> do
        let loc = SDLGPUTransferBufferLocation resSpriteStorageTransferBuffer 0
            region = SDLGPUBufferRegion resSpriteStorageBuffer 0 (spriteCount * instSize)
        sdlUploadToGPUBuffer cp loc region True

      withRenderPass cmd [clearColorTarget swapTex (SDLFColor 0 0 0 1)] Nothing $ \rp -> do
        sdlBindGPUGraphicsPipeline rp resRenderPipeline
        sdlBindGPUVertexStorageBuffers rp 0 [resSpriteStorageBuffer]
        sdlBindGPUFragmentSamplers rp 0 [SDLGPUTextureSamplerBinding resTexture resSampler]

        let projection = ortho 0 640 480 0 0 (-1) :: M44 CFloat
        sdlPushGPUVertexUniformData cmd 0 (transpose projection)

        sdlDrawGPUPrimitives rp (spriteCount * 6) 1 0 0
