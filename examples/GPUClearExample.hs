{-# LANGUAGE RecordWildCards #-}

-- |
-- Example     : SDL.GPUClear
-- Description : SDL Window, Event, and Basic GPU Rendering Example
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Based on the examples from: https://github.com/TheSpydog/SDL_gpu_examples/
-- |
module Main where

import GPUCommon
import SDL3

main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU Example",
        appWindowFlags = [SDL_WINDOW_RESIZABLE],
        appCreate = \_ -> return (Just ()),
        appRender = renderFrameGPU,
        appHandleEvent = \_ _ _ -> return False,
        appRelease = \_ _ -> return ()
      }

-- | Clears the window: the render pass loads its target with CLEAR, and nothing is drawn.
renderFrameGPU :: Context -> Frame -> () -> IO ()
renderFrameGPU context _ _ =
  withCommandBuffer context $ \cmdbuf ->
    withSwapchainTexture context cmdbuf $ \swapchain _ _ ->
      withRenderPass cmdbuf [clearColorTarget swapchain (SDLFColor 0.3 0.4 0.5 1.0)] Nothing $ \_ -> return ()
