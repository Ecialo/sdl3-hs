{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Example     : GPUComputeUniforms (Gradient Texture)
-- Description : Generates an animated gradient texture using a compute shader with uniforms, then blits it to the screen.
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Based on the SDL_gpu_examples/GradientTexture C example.
-- This example demonstrates a more advanced use of compute shaders by:
-- - Defining a simple uniform structure (`GradientUniforms`) containing a 'time' variable.
-- - Creating a compute pipeline (`GradientTexture.comp`) that:
--     - Expects one uniform buffer (for `GradientUniforms`).
--     - Expects one read/write storage texture (to write the gradient into).
-- - Creating a 2D texture with usage flags allowing it to be written to by a compute shader
--   (`SDL_GPU_TEXTUREUSAGE_COMPUTE_STORAGE_WRITE`) and subsequently sampled/read from
--   (`SDL_GPU_TEXTUREUSAGE_SAMPLER`).
-- - In each frame:
--     - Updating the 'time' value in the `GradientUniforms`.
--     - Beginning a compute pass.
--     - Binding the target texture as a read/write storage texture.
--     - Binding the compute pipeline.
--     - Pushing the updated `GradientUniforms` to the compute shader using `SDL_PushGPUComputeUniformData`.
--     - Dispatching the compute shader to fill the texture based on the current time and invocation ID.
--     - Ending the compute pass.
--     - Blitting the generated (and now animated) gradient texture to the swapchain (window)
--       using `SDL_BlitGPUTexture` with a linear filter.
-- - This showcases a common pattern: generate dynamic content with a compute shader into an
--   offscreen texture, then use that texture in a graphics pass (here, a simple blit).
-- |
module Main where

-- Import common setup, GradientUniforms, helpers

-- For Storable class constraints
-- For time type

import Data.Bits ((.|.))
import Foreign.C.Types (CFloat (..))
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..))
import GPUCommon
import SDL3

-- AppResources for this example
data AppResources = AppResources
  { resGradientPipeline :: SDLGPUComputePipeline,
    resGradientTexture :: SDLGPUTexture
  }
  deriving (Show)

newtype GradientUniforms = GradientUniforms
  { time :: CFloat
  }
  deriving (Show, Eq)

instance Storable GradientUniforms where
  sizeOf _ = sizeOf (undefined :: CFloat)
  alignment _ = alignment (undefined :: CFloat)
  peek ptr = GradientUniforms <$> peek (castPtr ptr)
  poke ptr (GradientUniforms t) = poke (castPtr ptr) t

-- main
main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU Gradient Texture",
        appWindowFlags = [],
        appCreate = createResources,
        appRender = renderFrameGPU,
        appHandleEvent = \_ _ _ -> return False,
        appRelease = releaseResources
      }

-- createResources
createResources :: Context -> IO (Maybe AppResources)
createResources Context {contextDevice = dev, contextWindow = win} = do
  sdlLog "--- Beginning Resource Creation ---"

  -- 1. Create Compute Pipeline for Gradient
  sdlLog "Creating gradient compute pipeline..."
  let computeCI =
        defaultComputePipelineCreateInfo
          { numReadWriteStorageTextures = 1, -- We write to one texture
            numUniformBuffers = 1, -- We use one uniform buffer for time
            threadCountX = 8,
            threadCountY = 8,
            threadCountZ = 1
          }
  maybeGradientPipeline <- createComputePipelineFromShader dev "GradientTexture.comp" computeCI

  case maybeGradientPipeline of
    Nothing -> sdlLog "!!! Failed to create gradient compute pipeline." >> return Nothing
    Just pipeline -> do
      sdlLog "Gradient compute pipeline created successfully."

      -- 2. Get window size for texture dimensions
      maybeDims <- sdlGetWindowSizeInPixels win
      case maybeDims of
        Nothing -> do
          sdlLog "!!! Failed to get window size for texture creation."
          sdlReleaseGPUComputePipeline dev pipeline -- Clean up already created pipeline
          return Nothing
        Just (w, h) -> do
          -- 3. Create Texture (target for compute, source for blit)
          swapchainFormat <- sdlGetGPUSwapchainTextureFormat dev win
          let textureCI =
                (defaultTextureCreateInfo w h)
                  { texInfoFormat = swapchainFormat,
                    texInfoUsage = SDL_GPU_TEXTUREUSAGE_SAMPLER .|. SDL_GPU_TEXTUREUSAGE_COMPUTE_STORAGE_WRITE
                  }
          maybeTexture <- sdlCreateGPUTexture dev textureCI

          case maybeTexture of
            Nothing -> do
              sdlLog "!!! Failed to create gradient render texture."
              sdlReleaseGPUComputePipeline dev pipeline
              return Nothing
            Just tex -> do
              sdlLog "Gradient render texture created successfully."
              return $
                Just
                  AppResources
                    { resGradientPipeline = pipeline,
                      resGradientTexture = tex
                    }

-- releaseResources
releaseResources :: Context -> AppResources -> IO ()
releaseResources Context {contextDevice = dev} AppResources {..} = do
  sdlLog "--> Releasing AppResources..."
  sdlLog $ "  --> Releasing Gradient Compute Pipeline: " ++ show resGradientPipeline
  sdlReleaseGPUComputePipeline dev resGradientPipeline
  sdlLog $ "  --> Releasing Gradient Texture: " ++ show resGradientTexture
  sdlReleaseGPUTexture dev resGradientTexture
  sdlLog "<-- AppResources Released."

-- renderFrameGPU
renderFrameGPU :: Context -> Frame -> AppResources -> IO ()
renderFrameGPU context@Context {} frame AppResources {..} =
  withCommandBuffer context $ \cmdbuf ->
    withSwapchainTexture context cmdbuf $ \swapchainTexture w h -> do
      -- Begin Compute Pass to generate gradient
      withComputePass
        cmdbuf
        [SDLGPUStorageTextureReadWriteBinding resGradientTexture 0 0 True] -- Cycle the texture
        [] -- No storage buffers
        $ \computePass -> do
          sdlBindGPUComputePipeline computePass resGradientPipeline
          sdlPushGPUComputeUniformData cmdbuf 0 (GradientUniforms {time = CFloat (frameElapsed frame)})
          sdlDispatchGPUCompute computePass (w `div` 8) (h `div` 8) 1

      -- Blit the generated gradient texture to the swapchain
      let srcRegion =
            SDLGPUBlitRegion
              { gpuBlitRegTexture = resGradientTexture,
                gpuBlitRegMipLevel = 0,
                gpuBlitRegLayerOrDepthPlane = 0, -- It's a 2D texture
                gpuBlitRegX = 0,
                gpuBlitRegY = 0,
                gpuBlitRegW = w, -- Blit entire texture
                gpuBlitRegH = h
              }
      let dstRegion =
            SDLGPUBlitRegion
              { gpuBlitRegTexture = swapchainTexture,
                gpuBlitRegMipLevel = 0,
                gpuBlitRegLayerOrDepthPlane = 0,
                gpuBlitRegX = 0,
                gpuBlitRegY = 0,
                gpuBlitRegW = w, -- Blit to entire swapchain
                gpuBlitRegH = h
              }
      let blitInfo =
            SDLGPUBlitInfo
              { gpuBlitInfoSource = srcRegion,
                gpuBlitInfoDestination = dstRegion,
                gpuBlitInfoLoadOp = SDL_GPU_LOADOP_DONT_CARE, -- Destination content doesn't matter before blit
                gpuBlitInfoClearColor = SDLFColor 0 0 0 0, -- Not used
                gpuBlitInfoFlipMode = SDL_FLIP_NONE,
                gpuBlitInfoFilter = SDL_GPU_FILTER_LINEAR, -- Linear filter as in C example
                gpuBlitInfoCycle = False
              }
      sdlBlitGPUTexture cmdbuf blitInfo
