{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Example     : GPULatency
-- Description : Frame latency testing using cursor tracking and texture blitting.
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Based on the SDL_gpu_examples/Latency C example.
-- This example demonstrates:
-- - Using SDL_SetGPUAllowedFramesInFlight to control frame pacing
-- - Using SDL_BlitGPUTexture to draw sprites on the swapchain
-- - Tracking mouse cursor position for latency visualization
-- - Testing input-to-display latency by moving cursor and drawing under it
--
-- Color legend for latency:
-- - Gray:   -1 frames lag
-- - White:   0 frames lag
-- - Green:   1 frame lag
-- - Yellow:  2 frames lag
-- - Red:     3 frames lag
-- - Cyan:    4 frames lag
-- - Purple:  5 frames lag
-- - Blue:    6 frames lag
-- |
module Main where

import Control.Exception (bracket)
import Control.Monad (void, when)
import Data.IORef (IORef, modifyIORef', newIORef, readIORef, writeIORef)
import Data.Maybe (isJust)
import Data.Word (Word32)
import Foreign.Marshal.Utils (copyBytes)
import Foreign.Ptr (castPtr)
import Foreign.Storable (peek)
import GPUCommon
import SDL3
import System.FilePath ((</>))

-- | Application state
data AppState = AppState
  { lagX :: !Int, -- X position for cursor warping
    captureCursor :: !Bool, -- Whether to capture and warp cursor
    allowedFramesInFlight :: !Int, -- GPU frame pipelining (1-3)
    isFullscreen :: !Bool -- Fullscreen mode toggle
  }
  deriving (Show)

-- | Application resources
data AppResources = AppResources
  { resLagTexture :: SDLGPUTexture,
    resStateRef :: IORef AppState -- Cursor capture, frames in flight, fullscreen state
  }

-- | Initial application state
initialState :: AppState
initialState =
  AppState
    { lagX = 1,
      captureCursor = False,
      allowedFramesInFlight = 2,
      isFullscreen = False
    }

-- | main
main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU Latency Test",
        appWindowFlags = [],
        appCreate = createResources,
        appRender = renderFrameGPU,
        appHandleEvent = handleEventGPU,
        appRelease = releaseResources
      }

-- | Print latency test instructions
printInstructions :: IO ()
printInstructions = do
  sdlLog "=== Latency Test Instructions ==="
  sdlLog "Press Left/Right to toggle capturing the mouse cursor."
  sdlLog "Press Down to change the number of allowed frames in flight."
  sdlLog "Press Up to toggle fullscreen mode."
  sdlLog "When the mouse cursor is captured the color directly above the cursor's point shows the lag."
  sdlLog "Negative lag can occur when cursor is below tear line with tearing enabled."
  sdlLog "Color Legend:"
  sdlLog "  Gray:   -1 frames lag"
  sdlLog "  White:   0 frames lag"
  sdlLog "  Green:   1 frame lag"
  sdlLog "  Yellow:  2 frames lag"
  sdlLog "  Red:     3 frames lag"
  sdlLog "  Cyan:    4 frames lag"
  sdlLog "  Purple:  5 frames lag"
  sdlLog "  Blue:    6 frames lag"

-- | createResources - Creates the latency test texture
createResources :: Context -> IO (Maybe AppResources)
createResources Context {..} = do
  sdlLog "--- Beginning Resource Creation ---"

  -- Create the latency indicator texture (8x32 pixels)
  let texCI =
        SDLGPUTextureCreateInfo
          { texInfoType = SDL_GPU_TEXTURETYPE_2D,
            texInfoFormat = SDL_GPU_TEXTUREFORMAT_R8G8B8A8_UNORM,
            texInfoUsage = SDL_GPU_TEXTUREUSAGE_SAMPLER,
            texInfoWidth = 8,
            texInfoHeight = 32,
            texInfoLayerCountOrDepth = 1,
            texInfoNumLevels = 1,
            texInfoSampleCount = SDL_GPU_SAMPLECOUNT_1,
            texInfoProps = 0
          }
  maybeLagTexture <- sdlCreateGPUTexture contextDevice texCI

  case maybeLagTexture of
    Nothing -> do
      sdlLog "!!! Failed to create lag texture."
      return Nothing
    Just lagTexture -> do
      sdlLog "Created lag texture."

      -- Load the latency.bmp image
      maybeSurf <- loadImage ("Content" </> "Images" </> "latency.bmp")
      case maybeSurf of
        Nothing -> do
          sdlLog "!!! Failed to load latency.bmp."
          sdlReleaseGPUTexture contextDevice lagTexture
          return Nothing
        Just surfPtr -> do
          sdlLog "Loaded latency.bmp."

          -- Upload texture data
          let byteCount = 8 * 32 * 4 :: Word32

          uploadSuccess <- bracket
            (createTransferBuffer contextDevice byteCount SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD "LagTextureTransfer")
            (cleanupTransferBuffer contextDevice)
            $ \case
              Nothing -> return False
              Just tb -> do
                -- Map and copy pixel data
                mapOk <- bracket
                  (sdlMapGPUTransferBuffer contextDevice tb False)
                  (\mptr -> when (isJust mptr) $ sdlUnmapGPUTransferBuffer contextDevice tb)
                  $ \case
                    Nothing -> return False
                    Just ptr -> do
                      surfData <- peek surfPtr
                      copyBytes (castPtr ptr) (surfacePixels surfData) (fromIntegral byteCount)
                      return True

                if mapOk
                  then do
                    -- Upload to GPU
                    bracket
                      (sdlAcquireGPUCommandBuffer contextDevice)
                      cleanupCommandBuffer
                      $ \case
                        Nothing -> return False
                        Just cmd -> do
                          mcp <- sdlBeginGPUCopyPass cmd
                          case mcp of
                            Nothing -> return False
                            Just cp -> do
                              sdlUploadToGPUTexture
                                cp
                                (SDLGPUTextureTransferInfo tb 0 0 0)
                                (SDLGPUTextureRegion lagTexture 0 0 0 0 0 8 32 1)
                                False
                              sdlEndGPUCopyPass cp
                              submitted <- sdlSubmitGPUCommandBuffer cmd
                              if submitted
                                then do
                                  void $ sdlWaitForGPUIdle contextDevice
                                  return True
                                else return False
                  else return False

          -- Clean up surface
          sdlDestroySurface surfPtr

          if uploadSuccess
            then do
              sdlLog "--- Resource Creation and Upload Successful ---"
              stateRef <- newIORef initialState
              printInstructions
              -- Set initial frames in flight
              void $ sdlSetGPUAllowedFramesInFlight contextDevice 2
              return $ Just AppResources {resLagTexture = lagTexture, resStateRef = stateRef}
            else do
              sdlLog "!!! Failed to upload lag texture."
              sdlReleaseGPUTexture contextDevice lagTexture
              return Nothing

-- | releaseResources
releaseResources :: Context -> AppResources -> IO ()
releaseResources Context {..} AppResources {..} = do
  sdlLog "--> Releasing AppResources..."
  sdlReleaseGPUTexture contextDevice resLagTexture
  sdlLog "<-- AppResources Released."

-- | handleEventGPU - Handle input events
handleEventGPU :: Context -> SDLEvent -> AppResources -> IO Bool
handleEventGPU Context {..} event AppResources {..} = case event of
  SDLEventKeyboard (SDLKeyboardEvent _ _ _ _ sc _ _ _ down _)
    | down -> case sc of
        _ | sc == SDL_SCANCODE_LEFT || sc == SDL_SCANCODE_RIGHT -> do
              modifyIORef' resStateRef $ \s -> s {captureCursor = not (captureCursor s)}
              state <- readIORef resStateRef
              sdlLog $ "Cursor capture: " ++ show (captureCursor state)
              return False
        _ | sc == SDL_SCANCODE_DOWN -> do
              state <- readIORef resStateRef
              let newFrames = ((allowedFramesInFlight state) `mod` 3) + 1
              writeIORef resStateRef $ state {allowedFramesInFlight = newFrames}
              void $ sdlSetGPUAllowedFramesInFlight contextDevice (fromIntegral newFrames)
              sdlLog $ "Allowed frames in flight: " ++ show newFrames
              return False
        _ | sc == SDL_SCANCODE_UP -> do
              state <- readIORef resStateRef
              let newFullscreen = not (isFullscreen state)
              writeIORef resStateRef $ state {isFullscreen = newFullscreen}
              void $ sdlSetWindowFullscreen contextWindow newFullscreen
              sdlLog $ "Fullscreen: " ++ show newFullscreen
              return False
        _ -> return False
    | otherwise -> return False
  _ -> return False

-- | renderFrameGPU
renderFrameGPU :: Context -> Frame -> AppResources -> IO ()
renderFrameGPU context@Context {..} _ AppResources {..} =
  withCommandBuffer context $ \cmdbuf ->
    withSwapchainTexture context cmdbuf $ \swapchainTexture w h -> do
      -- Get current mouse position (using global state for low latency)
      (_, (globalX, globalY)) <- sdlGetGlobalMouseState
      (winX, winY) <- sdlGetWindowPosition contextWindow

      let cursorXBase = globalX - fromIntegral winX
      let cursorY = globalY - fromIntegral winY

      state <- readIORef resStateRef

      -- Handle cursor capture and warping
      cursorX <-
        if captureCursor state
          then do
            let newLagX = lagX state
            sdlWarpMouseInWindow (Just contextWindow) (fromIntegral newLagX) cursorY
            -- Update lagX for next frame
            let nextLagX = if newLagX >= fromIntegral w - 8 then 1 else newLagX + 1
            writeIORef resStateRef $ state {lagX = nextLagX}
            return (fromIntegral newLagX)
          else return cursorXBase

      -- Draw sprite under cursor if within valid bounds
      if cursorX >= 1 && cursorX <= fromIntegral w - 8 && cursorY >= 5 && cursorY <= fromIntegral h - 27
        then do
          -- Use SDL_BlitGPUTexture to draw the latency indicator
          let blitInfo =
                SDLGPUBlitInfo
                  { gpuBlitInfoSource = SDLGPUBlitRegion resLagTexture 0 0 0 0 8 32,
                    gpuBlitInfoDestination = SDLGPUBlitRegion swapchainTexture 0 0 (Prelude.floor cursorX - 1) (Prelude.floor cursorY - 5) 8 32,
                    gpuBlitInfoLoadOp = SDL_GPU_LOADOP_CLEAR,
                    gpuBlitInfoClearColor = SDLFColor 0 0 0 1,
                    gpuBlitInfoFlipMode = SDL_FLIP_NONE,
                    gpuBlitInfoFilter = SDL_GPU_FILTER_NEAREST,
                    gpuBlitInfoCycle = False
                  }
          sdlBlitGPUTexture cmdbuf blitInfo
        else do
          -- Just clear the screen if cursor is out of bounds
          withRenderPass cmdbuf [clearColorTarget swapchainTexture (SDLFColor 0 0 0 1)] Nothing $ \_ -> return ()
