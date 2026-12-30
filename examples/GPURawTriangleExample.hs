{-# LANGUAGE RecordWildCards #-}

-- |
-- Example     : GPURawTriangle
-- Description : SDL Example: Drawing a single triangle with configurable pipeline state
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Based on the SDL_gpu_examples/RawTriangle C example.
-- Demonstrates:
-- - Loading vertex and fragment shaders.
-- - Creating graphics pipelines (fill and wireframe).
-- - Binding pipelines and drawing primitives.
-- - Using viewport and scissor rectangles.
-- - Handling keyboard input to toggle rendering states.
-- |
module Main where

import Control.Monad (when)
import Data.IORef
import Data.Maybe (fromJust, isJust, isNothing)
import GPUCommon
import SDL3

-- Managed resources: the two pipelines and the toggles the keys switch.
data AppResources = AppResources
  { resFillPipeline :: SDLGPUGraphicsPipeline,
    resLinePipeline :: SDLGPUGraphicsPipeline,
    appUseWireframe :: IORef Bool,
    appUseSmallViewport :: IORef Bool,
    appUseScissorRect :: IORef Bool
  }

-- Constant Rendering Parameters
smallViewport :: SDLGPUViewport
smallViewport =
  SDLGPUViewport
    { gpuViewportX = 160,
      gpuViewportY = 120,
      gpuViewportW = 320,
      gpuViewportH = 240,
      gpuViewportMinDepth = 0.1,
      gpuViewportMaxDepth = 1.0
    }

scissorRect :: SDLRect -- SDLRect uses CInt by default, but SetScissor takes SDLRect CFloat
scissorRect =
  SDLRect
    { rectX = 320, -- Use CFloat literals
      rectY = 240,
      rectW = 320,
      rectH = 240
    }

main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU Raw Triangle",
        appWindowFlags = [SDL_WINDOW_RESIZABLE],
        appCreate = createResources,
        appRender = renderFrameGPU,
        appHandleEvent = handleEventGPU,
        appRelease = releaseResources
      }

-- | Creates the pipelines (and loads the shaders).
createResources :: Context -> IO (Maybe AppResources)
createResources Context {contextDevice = dev, contextWindow = win} = do
  -- Load Shaders (using GPUCommon helper)
  maybeVertShader <- loadShader dev "RawTriangle.vert" SDL_GPU_SHADERSTAGE_VERTEX defaultShaderCreateInfo
  maybeFragShader <- loadShader dev "SolidColor.frag" SDL_GPU_SHADERSTAGE_FRAGMENT defaultShaderCreateInfo

  -- Ensure shaders loaded before proceeding
  case (maybeVertShader, maybeFragShader) of
    (Just vertShader, Just fragShader) -> do
      sdlLog "Shaders loaded successfully."
      -- Get swapchain format for pipeline
      swapchainFormat <- sdlGetGPUSwapchainTextureFormat dev win

      -- Define pipeline create info (using defaults)
      let colorTargetDesc =
            SDLGPUColorTargetDescription
              { targetFormat = swapchainFormat,
                targetBlendState = defaultColorTargetBlendState
              }
          targetInfo =
            SDLGPUGraphicsPipelineTargetInfo
              { colorTargets = [colorTargetDesc],
                depthStencilFormat = SDL_GPU_TEXTUREFORMAT_INVALID,
                hasDepthStencil = False
              }
          basePipelineCI =
            (defaultGraphicsPipelineCreateInfo vertShader fragShader swapchainFormat)
              { targetInfo = targetInfo
              }

      -- Create Fill Pipeline & GET ERROR ON FAILURE
      sdlLog "Attempting to create Fill pipeline..."
      let fillRasterState = defaultRasterizerState {fillMode = SDL_GPU_FILLMODE_FILL}
      maybeFillPipeline <- sdlCreateGPUGraphicsPipeline dev (basePipelineCI {rasterizerState = fillRasterState})
      fillError <-
        if isNothing maybeFillPipeline
          then Just <$> sdlGetError -- Get error if creation failed
          else return Nothing -- No error if succeeded

      -- Create Line Pipeline & GET ERROR ON FAILURE
      sdlLog "Attempting to create Line pipeline..."
      let lineRasterState = defaultRasterizerState {fillMode = SDL_GPU_FILLMODE_LINE}
      maybeLinePipeline <- sdlCreateGPUGraphicsPipeline dev (basePipelineCI {rasterizerState = lineRasterState})
      lineError <-
        if isNothing maybeLinePipeline
          then Just <$> sdlGetError -- Get error if creation failed
          else return Nothing -- No error if succeeded

      -- Release shaders (no longer needed after pipeline creation)
      sdlReleaseGPUShader dev vertShader
      sdlReleaseGPUShader dev fragShader
      sdlLog "Shaders released."

      -- Check pipeline creation results and log specific errors
      case (maybeFillPipeline, maybeLinePipeline) of
        (Just fillP, Just lineP) -> do
          sdlLog "Pipelines created successfully."
          sdlLog "Press Left to toggle wireframe mode"
          sdlLog "Press Down to toggle small viewport"
          sdlLog "Press Right to toggle scissor rect"
          state <-
            AppResources fillP lineP
              <$> newIORef False
              <*> newIORef False
              <*> newIORef False
          return $ Just state
        _ -> do
          sdlLog "!!! Failed to create one or both pipelines."
          when (isJust fillError) $ sdlLog $ "  - Fill Pipeline Error: " ++ fromJust fillError
          when (isJust lineError) $ sdlLog $ "  - Line Pipeline Error: " ++ fromJust lineError
          -- Clean up potentially created pipeline if one succeeded and other failed
          maybe (return ()) (sdlReleaseGPUGraphicsPipeline dev) maybeFillPipeline
          maybe (return ()) (sdlReleaseGPUGraphicsPipeline dev) maybeLinePipeline
          return Nothing
    _ -> do
      sdlLog "Failed to load one or both shaders."
      -- Clean up potentially loaded shader if one succeeded
      maybe (return ()) (sdlReleaseGPUShader dev) maybeVertShader
      maybe (return ()) (sdlReleaseGPUShader dev) maybeFragShader
      return Nothing

-- | Releases the pipelines.
releaseResources :: Context -> AppResources -> IO ()
releaseResources Context {..} AppResources {..} = do
  sdlLog "Releasing pipelines..."
  sdlReleaseGPUGraphicsPipeline contextDevice resFillPipeline
  sdlReleaseGPUGraphicsPipeline contextDevice resLinePipeline
  sdlLog "Pipelines released."

-- | Modifies the state IORefs
handleEventGPU :: Context -> SDLEvent -> AppResources -> IO Bool
handleEventGPU _ event AppResources {..} = case event of
  SDLEventKeyboard (SDLKeyboardEvent _ _ _ _ scancode _ _ _ down _) | down ->
    case scancode of
      SDL_SCANCODE_LEFT -> do
        modifyIORef' appUseWireframe not -- Toggle wireframe state
        sdlLog . ("Wireframe mode: " ++) . show =<< readIORef appUseWireframe
        return False
      SDL_SCANCODE_DOWN -> do
        modifyIORef' appUseSmallViewport not -- Toggle viewport state
        sdlLog . ("Small viewport: " ++) . show =<< readIORef appUseSmallViewport
        return False
      SDL_SCANCODE_RIGHT -> do
        modifyIORef' appUseScissorRect not -- Toggle scissor state
        sdlLog . ("Scissor rect: " ++) . show =<< readIORef appUseScissorRect
        return False
      _ -> return False -- Other key press, don't quit
  _ -> return False -- Other event, don't quit

-- | Render a frame using the appropriate pipeline and state
renderFrameGPU :: Context -> Frame -> AppResources -> IO ()
renderFrameGPU context@Context {} _ AppResources {..} = do
  -- Read current state flags
  useWireframe <- readIORef appUseWireframe
  useSmallVP <- readIORef appUseSmallViewport
  useScissor <- readIORef appUseScissorRect

  withCommandBuffer context $ \cmdbuf ->
    withSwapchainTexture context cmdbuf $ \swapchainTexture _ _ -> do
      withRenderPass cmdbuf [clearColorTarget swapchainTexture (SDLFColor 0.0 0.0 0.0 1.0)] Nothing $ \renderPass -> do
        -- Bind correct pipeline
        let currentPipeline = if useWireframe then resLinePipeline else resFillPipeline
        sdlBindGPUGraphicsPipeline renderPass currentPipeline

        -- Set viewport (conditionally)
        when useSmallVP $
          sdlSetGPUViewport renderPass smallViewport

        -- Set scissor rect (conditionally)
        when useScissor $
          sdlSetGPUScissor renderPass scissorRect

        -- Draw the triangle (3 vertices, 1 instance)
        sdlDrawGPUPrimitives renderPass 3 1 0 0
