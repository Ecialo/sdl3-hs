{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Example     : GPUWindowResize
-- Description : Demonstrates window resizing with GPU rendering.
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Based on the SDL_gpu_examples/WindowResize C example.
-- This example demonstrates:
-- - Dynamically resizing the window using keyboard input
-- - Maintaining correct GPU swapchain behavior during resize
-- - Using predefined common resolutions
-- - Using SDL_SyncWindow to synchronize window state
module Main where

import Control.Monad (void)
import Data.IORef (IORef, newIORef, readIORef, writeIORef)
import GPUCommon
import SDL3

-- | Predefined resolutions
data Resolution = Resolution !Int !Int deriving (Show)

resolutions :: [Resolution]
resolutions =
  [ Resolution 640 480,
    Resolution 1280 720,
    Resolution 1024 1024,
    Resolution 1600 900,
    Resolution 1920 1080,
    Resolution 3200 1800,
    Resolution 3840 2160
  ]

resolutionCount :: Int
resolutionCount = length resolutions

-- | Application resources
data AppResources = AppResources
  { resPipeline :: SDLGPUGraphicsPipeline,
    resIndexRef :: IORef Int -- Index into 'resolutions' of the current window size
  }

-- | main
main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU Window Resize",
        appWindowFlags = [SDL_WINDOW_RESIZABLE],
        appCreate = createResources,
        appRender = renderFrameGPU,
        appHandleEvent = handleEventGPU,
        appRelease = releaseResources
      }

-- | createResources - Creates the graphics pipeline
createResources :: Context -> IO (Maybe AppResources)
createResources Context {..} = do
  sdlLog "--- Beginning Resource Creation ---"

  -- Load shaders (RawTriangle.vert, SolidColor.frag)
  let vertInfo = defaultShaderCreateInfo
  let fragInfo = defaultShaderCreateInfo
  maybeVertShader <- loadShader contextDevice "RawTriangle.vert" SDL_GPU_SHADERSTAGE_VERTEX vertInfo
  maybeFragShader <- loadShader contextDevice "SolidColor.frag" SDL_GPU_SHADERSTAGE_FRAGMENT fragInfo

  case (maybeVertShader, maybeFragShader) of
    (Just vertS, Just fragS) -> do
      -- Get swapchain format and create pipeline
      swapchainFormat <- sdlGetGPUSwapchainTextureFormat contextDevice contextWindow

      let pipelineCI = defaultGraphicsPipelineCreateInfo vertS fragS swapchainFormat

      maybePipeline <- sdlCreateGPUGraphicsPipeline contextDevice pipelineCI

      -- Release shaders after pipeline creation
      sdlReleaseGPUShader contextDevice vertS
      sdlReleaseGPUShader contextDevice fragS

      case maybePipeline of
        Just pipeline -> do
          sdlLog "--- Resource Creation Successful ---"
          sdlLog "Press Left/Right to resize the window!"
          resIndexRef <- newIORef 0
          return $ Just AppResources {resPipeline = pipeline, resIndexRef = resIndexRef}
        Nothing -> do
          sdlLog "!!! Failed to create pipeline."
          return Nothing
    _ -> do
      sdlLog "!!! Failed to load shaders."
      return Nothing

-- | releaseResources
releaseResources :: Context -> AppResources -> IO ()
releaseResources Context {..} AppResources {..} = do
  sdlLog "--> Releasing AppResources..."
  sdlReleaseGPUGraphicsPipeline contextDevice resPipeline
  sdlLog "<-- AppResources Released."

-- | handleEventGPU - Handle input events
handleEventGPU :: Context -> SDLEvent -> AppResources -> IO Bool
handleEventGPU Context {..} event AppResources {..} = case event of
  SDLEventKeyboard (SDLKeyboardEvent _ _ _ _ sc _ _ _ down _)
    | down -> case sc of
        _ | sc == SDL_SCANCODE_RIGHT -> do
              resIndex <- readIORef resIndexRef
              let newIndex = (resIndex + 1) `mod` resolutionCount
              writeIORef resIndexRef newIndex
              changeResolution newIndex
              return False
        _ | sc == SDL_SCANCODE_LEFT -> do
              resIndex <- readIORef resIndexRef
              let newIndex = if resIndex <= 0 then resolutionCount - 1 else resIndex - 1
              writeIORef resIndexRef newIndex
              changeResolution newIndex
              return False
        _ -> return False
    | otherwise -> return False
  _ -> return False
  where
    changeResolution idx = do
      let Resolution w h = resolutions !! idx
      sdlLog $ "Setting resolution to: " ++ show w ++ "x" ++ show h
      void $ sdlSetWindowSize contextWindow w h
      void $ sdlSetWindowPosition contextWindow sdlWindowPosCentered sdlWindowPosCentered
      sdlSyncWindow contextWindow

-- | sdlWindowPosCentered - Constant for centered window position
sdlWindowPosCentered :: Int
sdlWindowPosCentered = 0x2FFF0000 -- SDL_WINDOWPOS_CENTERED

-- | renderFrameGPU
renderFrameGPU :: Context -> Frame -> AppResources -> IO ()
renderFrameGPU context@Context {} _ AppResources {..} =
  withCommandBuffer context $ \cmdbuf ->
    withSwapchainTexture context cmdbuf $ \swapchainTexture _ _ -> do
      withRenderPass cmdbuf [clearColorTarget swapchainTexture (SDLFColor 0 0 0 1)] Nothing $ \rp -> do
        sdlBindGPUGraphicsPipeline rp resPipeline
        sdlDrawGPUPrimitives rp 3 1 0 0
