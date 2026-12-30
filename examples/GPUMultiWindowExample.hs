{-# LANGUAGE RecordWildCards #-}

-- |
-- Example     : GPUMultiWindowClear
-- Description : SDL Example: Clearing two windows with different colors using SDL_gpu
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Based on the SDL_gpu_examples/ClearScreenMultiWindow C example.
-- Demonstrates creating two windows, claiming both for the same GPU device,
-- and clearing each with a distinct color within a single command buffer submission.
-- |
module Main where

import GPUCommon
import SDL3

-- | The app's state is the second window; 'runGPUApp' owns the first one.
main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU Multi-Window Clear (1)",
        appWindowFlags = [SDL_WINDOW_RESIZABLE],
        appCreate = createSecondWindow,
        appRender = renderFrameGPU,
        appHandleEvent = \_ _ _ -> return False,
        appRelease = releaseSecondWindow
      }

-- | Creates the second window and claims it for the device of the first one.
createSecondWindow :: Context -> IO (Maybe SDLWindow)
createSecondWindow Context {contextDevice = device} = do
  maybeWindow <- sdlCreateWindow "SDL3 Haskell GPU Multi-Window Clear (2)" 640 480 []
  case maybeWindow of
    Nothing -> do
      sdlGetError >>= sdlLog . ("Failed to create second window: " ++)
      return Nothing
    Just window -> do
      claimed <- sdlClaimWindowForGPUDevice device window
      if claimed
        then return (Just window)
        else do
          sdlGetError >>= sdlLog . ("Failed to claim second window for GPU device: " ++)
          sdlDestroyWindow window
          return Nothing

-- | Releases the second window from the device and destroys it.
releaseSecondWindow :: Context -> SDLWindow -> IO ()
releaseSecondWindow Context {contextDevice = device} window = do
  sdlReleaseWindowFromGPUDevice device window
  sdlDestroyWindow window

-- | Clears both windows with different colors, in one command buffer.
renderFrameGPU :: Context -> Frame -> SDLWindow -> IO ()
renderFrameGPU context@Context {contextWindow = firstWindow} _ secondWindow =
  withCommandBuffer context $ \cmdbuf -> do
    clearWindow cmdbuf firstWindow (SDLFColor 0.3 0.4 0.5 1.0)
    clearWindow cmdbuf secondWindow (SDLFColor 1.0 0.5 0.6 1.0)
  where
    -- The clear happens via the load op of a render pass on the window's swapchain texture.
    clearWindow cmdbuf window clearColor =
      withSwapchainTexture context {contextWindow = window} cmdbuf $ \swapchain _ _ ->
        withRenderPass cmdbuf [clearColorTarget swapchain clearColor] Nothing $ \_ -> return ()
