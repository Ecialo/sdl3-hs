{-# LANGUAGE RecordWildCards #-}

-- |
-- Example     : GPUVertexBuffer
-- Description : SDL Example: Drawing a triangle using a vertex buffer
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Based on the SDL_gpu_examples/VertexBuffer C example.
-- Demonstrates:
-- - Defining a vertex structure (PositionColorVertex).
-- - Creating a GPU vertex buffer.
-- - Uploading vertex data using a transfer buffer.
-- - Defining vertex input state in the pipeline.
-- - Binding the vertex buffer and drawing.
-- |
module Main where

import Control.Exception (bracket, bracketOnError) -- For resource management
import Control.Monad (unless, void, when)
import Data.Maybe (fromJust, isJust, isNothing)
import Data.Word (Word32)
import Foreign.C.Types (CFloat, CSize)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (castPtr)
import Foreign.Storable (Storable (..), sizeOf)
import GPUCommon
import SDL3

-- Define vertex data
vertexData :: [PositionColorVertex]
vertexData =
  [ PositionColorVertex (-1) (-1) 0 255 0 0 255, -- Red
    PositionColorVertex 1 (-1) 0 0 255 0 255, -- Green
    PositionColorVertex 0 1 0 0 0 255 255 -- Blue
  ]

-- Managed Resources (Pipeline and Vertex Buffer)
data AppResources = AppResources
  { resPipeline :: SDLGPUGraphicsPipeline,
    resVertexBuffer :: SDLGPUBuffer
  }

main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU Vertex Buffer",
        appWindowFlags = [SDL_WINDOW_RESIZABLE],
        appCreate = createResources,
        appRender = renderFrameGPU,
        appHandleEvent = \_ _ _ -> return False,
        appRelease = releaseResources
      }

-- | Creates all GPU resources (pipeline, vertex buffer, upload data)
createResources :: Context -> IO (Maybe AppResources)
createResources Context {contextDevice = dev, contextWindow = win} = do
  -- Load Shaders
  sdlLog "Loading shaders..."
  maybeVertShader <- loadShader dev "PositionColor.vert" SDL_GPU_SHADERSTAGE_VERTEX defaultShaderCreateInfo
  maybeFragShader <- loadShader dev "SolidColor.frag" SDL_GPU_SHADERSTAGE_FRAGMENT defaultShaderCreateInfo

  -- Create Pipeline (conditional on shaders loading)
  maybePipeline <- case (maybeVertShader, maybeFragShader) of
    (Just vertShader, Just fragShader) -> do
      sdlLog "Shaders loaded successfully. Creating pipeline..."
      pipeline <- createPipeline dev win vertShader fragShader
      -- Release shaders now that pipeline is created (or creation failed)
      sdlReleaseGPUShader dev vertShader
      sdlReleaseGPUShader dev fragShader
      sdlLog "Shaders released."
      return pipeline -- Maybe SDLGPUGraphicsPipeline
    _ -> do
      sdlLog "Failed to load one or both shaders."
      -- Clean up potentially loaded shader if one succeeded
      maybe (return ()) (sdlReleaseGPUShader dev) maybeVertShader
      maybe (return ()) (sdlReleaseGPUShader dev) maybeFragShader
      return Nothing

  -- Create Vertex Buffer and Upload Data (conditional on pipeline creation)
  case maybePipeline of
    Nothing -> do
      sdlLog "Pipeline creation failed. Cannot proceed."
      return Nothing
    Just pipeline -> do
      sdlLog "Pipeline created successfully. Creating vertex buffer..."
      maybeVertexBuffer <- createAndUploadVertexBuffer dev vertexData
      case maybeVertexBuffer of
        Nothing -> do
          sdlLog "Vertex buffer creation or upload failed."
          sdlReleaseGPUGraphicsPipeline dev pipeline -- Clean up created pipeline
          return Nothing
        Just vertexBuffer -> do
          sdlLog "Vertex buffer created and uploaded."
          return $ Just (AppResources pipeline vertexBuffer)

-- | Helper to create the graphics pipeline
createPipeline :: SDLGPUDevice -> SDLWindow -> SDLGPUShader -> SDLGPUShader -> IO (Maybe SDLGPUGraphicsPipeline)
createPipeline dev win vertShader fragShader = do
  swapchainFormat <- sdlGetGPUSwapchainTextureFormat dev win

  -- Define Vertex Input State (matches PositionColorVertex)
  let vertexSize = sizeOf (undefined :: PositionColorVertex)
  let colorOffset = sizeOf (undefined :: CFloat) * 3
  sdlLog $ "Pipeline Vertex Input - Stride: " ++ show vertexSize ++ ", Color Offset: " ++ show colorOffset

  let vertexAttributes =
        [ SDLGPUVertexAttribute -- Position (float3)
            { attribLocation = 0, -- Corresponds to layout(location=0) in shader
              attribSlot = 0, -- Uses vertex buffer bound to slot 0
              attribFormat = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3,
              attribOffset = 0 -- Starts at the beginning of the struct
            },
          SDLGPUVertexAttribute -- Color (ubyte4 normalized)
            { attribLocation = 1, -- Corresponds to layout(location=1) in shader
              attribSlot = 0, -- Uses vertex buffer bound to slot 0
              attribFormat = SDL_GPU_VERTEXELEMENTFORMAT_UBYTE4_NORM,
              attribOffset = fromIntegral colorOffset -- Offset after the 3 floats
            }
        ]
      vertexBufferDesc =
        [ SDLGPUVertexBufferDescription
            { descSlot = 0, -- Binding slot 0
              descPitch = fromIntegral vertexSize, -- Stride
              descInputRate = SDL_GPU_VERTEXINPUTRATE_VERTEX,
              descInstanceStepRate = 0
            }
        ]
      vertexInputState =
        SDLGPUVertexInputState
          { inputVertexBuffers = vertexBufferDesc,
            inputVertexAttribs = vertexAttributes
          }

  -- Define remaining pipeline state using defaults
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
      pipelineCI =
        (defaultGraphicsPipelineCreateInfo vertShader fragShader swapchainFormat)
          { vertexInputState = vertexInputState, -- Use specific layout
            targetInfo = targetInfo
          }

  -- Create the pipeline
  maybePipeline <- sdlCreateGPUGraphicsPipeline dev pipelineCI
  when (isNothing maybePipeline) $ do
    err <- sdlGetError
    sdlLog $ "!!! Failed to create graphics pipeline: " ++ err
  return maybePipeline

-- | Releases the pipeline and the vertex buffer
releaseResources :: Context -> AppResources -> IO ()
releaseResources Context {..} AppResources {..} = do
  sdlLog "--> Releasing AppResources..."
  sdlLog $ "  --> Releasing Pipeline: " ++ show resPipeline
  sdlReleaseGPUGraphicsPipeline contextDevice resPipeline
  sdlLog $ "  <-- Pipeline Released."
  sdlLog $ "  --> Releasing Vertex Buffer: " ++ show resVertexBuffer
  sdlReleaseGPUBuffer contextDevice resVertexBuffer
  sdlLog $ "  <-- Vertex Buffer Released."
  sdlLog "<-- AppResources Released."

-- | Helper to calculate sizes and log them
calculateVertexDataSize :: [PositionColorVertex] -> IO (Int, CSize, Word32)
calculateVertexDataSize dataList = do
  let vertexSize = sizeOf (undefined :: PositionColorVertex) -- Size of one vertex
  let numVertices = length dataList
  let totalBytes = numVertices * vertexSize
  let totalCSize = fromIntegral totalBytes :: CSize
  let totalSizeWord32 = fromIntegral totalBytes :: Word32
  sdlLog $
    "Vertex Info - SizeOf: "
      ++ show vertexSize
      ++ ", Count: "
      ++ show numVertices
      ++ ", Total Bytes (CSize): "
      ++ show totalCSize
      ++ ", Total Bytes (Word32): "
      ++ show totalSizeWord32
  -- Verify assumption: CFloat is 4 bytes, Word8 is 1 byte. 3*4 + 4*1 = 16.
  when (vertexSize /= 16) $
    sdlLog "!!! WARNING: Calculated vertex size is not 16 bytes!"
  when (totalBytes == 0) $
    sdlLog "!!! WARNING: Vertex data is empty!"
  return (vertexSize, totalCSize, totalSizeWord32)

-- | Vertex buffer creation and upload function
createAndUploadVertexBuffer :: SDLGPUDevice -> [PositionColorVertex] -> IO (Maybe SDLGPUBuffer)
createAndUploadVertexBuffer dev vData = do
  sdlLog "--- Beginning Vertex Buffer Creation and Upload ---"
  if null vData
    then do
      sdlLog "Error: Vertex data list is empty. Cannot create buffer."
      return Nothing
    else do
      (_, totalCSize, totalSizeWord32) <- calculateVertexDataSize vData

      -- Use bracketOnError for the entire process involving the vertex buffer
      bracketOnError
        -- Resource acquisition: Create Vertex Buffer
        ( do
            sdlLog $ "Creating Vertex Buffer (Size: " ++ show totalCSize ++ " bytes)..."
            let vbCreateInfo =
                  SDLGPUBufferCreateInfo
                    { bufferUsage = SDL_GPU_BUFFERUSAGE_VERTEX,
                      bufferSize = fromIntegral totalCSize, -- Use CSize
                      bufferProps = 0
                    }
            maybeVB <- sdlCreateGPUBuffer dev vbCreateInfo
            case maybeVB of
              Nothing -> do
                err <- sdlGetError
                sdlLog $ "!!! Failed to create vertex buffer: " ++ err
                return Nothing -- Signal failure
              Just vb -> do
                sdlLog $ "Vertex Buffer created successfully: " ++ show vb
                return (Just vb) -- Signal success with resource
        )
        -- Cleanup action (only if acquisition succeeded but subsequent steps failed)
        ( \maybeVertexBuffer ->
            when (isJust maybeVertexBuffer) $ do
              let vb = fromJust maybeVertexBuffer
              sdlLog $ "Error occurred during upload, releasing vertex buffer: " ++ show vb
              sdlReleaseGPUBuffer dev vb
        )
        -- Main action (runs only if vertex buffer acquisition succeeded)
        ( \maybeVertexBuffer -> do
            case maybeVertexBuffer of
              Nothing -> return Nothing -- Should not happen if bracketOnError works correctly
              Just vertexBuffer -> do
                -- Proceed with transfer buffer, mapping, copy, upload
                uploadSuccess <- uploadViaTransferBuffer vertexBuffer totalCSize totalSizeWord32
                if uploadSuccess
                  then do
                    sdlLog "--- Vertex Buffer Creation and Upload Successful ---"
                    return (Just vertexBuffer) -- Final success
                  else do
                    sdlLog "!!! Vertex Buffer Creation or Upload Failed Overall."
                    -- Cleanup of vertexBuffer is handled by bracketOnError
                    return Nothing -- Final failure
        )
  where
    -- Inner helper grouping transfer buffer logic
    uploadViaTransferBuffer :: SDLGPUBuffer -> CSize -> Word32 -> IO Bool
    uploadViaTransferBuffer vb transferSizeCSize uploadSizeWord32 = do
      bracket
        (createTransferBuffer dev (fromIntegral transferSizeCSize) SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD "buffer")
        (cleanupTransferBuffer dev)
        $ \maybeTransferBuffer -> do
          case maybeTransferBuffer of
            Nothing -> return False -- Transfer buffer creation failed
            Just transferBuffer -> do
              -- Map, Copy, Unmap
              mapCopySuccess <- mapAndCopyData transferBuffer vertexData transferSizeCSize
              unless mapCopySuccess $
                sdlLog "Mapping or copying data to transfer buffer failed."

              -- Upload via Command Buffer (only if map/copy succeeded)
              if mapCopySuccess
                then uploadDataCommandBuffer vb transferBuffer uploadSizeWord32
                else return False

    -- Helper for Map, Copy, Unmap
    mapAndCopyData tb dat _ = do
      sdlLog $ "Mapping Transfer Buffer: " ++ show tb
      -- Use bracket for map/unmap ensures unmap even on exception during poke
      bracket
        (sdlMapGPUTransferBuffer dev tb False)
        ( \maybePtr -> when (isJust maybePtr) $ do
            -- Only unmap if map succeeded
            sdlLog $ "Unmapping Transfer Buffer: " ++ show tb
            sdlUnmapGPUTransferBuffer dev tb
        )
        $ \maybeMappedPtr -> do
          case maybeMappedPtr of
            Nothing -> do
              err <- sdlGetError
              sdlLog $ "!!! Failed to map transfer buffer: " ++ err
              return False -- Bracket cleanup (unmap) won't run, return failure
            Just mappedPtr -> do
              sdlLog $ "Transfer Buffer mapped to " ++ show mappedPtr ++ ". Copying data..."
              pokeArray (castPtr mappedPtr) dat -- Copy the data
              sdlLog "Data copied."
              return True -- Success

    -- Helper for Command Buffer Upload Logic
    uploadDataCommandBuffer :: SDLGPUBuffer -> SDLGPUTransferBuffer -> Word32 -> IO Bool
    uploadDataCommandBuffer vb tb sizeW32 = do
      bracket
        (sdlAcquireGPUCommandBuffer dev)
        cleanupCommandBuffer
        $ \maybeCmdBuf -> do
          case maybeCmdBuf of
            Nothing -> do
              err <- sdlGetError
              sdlLog $ "!!! Failed to acquire upload command buffer: " ++ err
              return False -- Indicate failure
            Just cmdBuf ->
              do
                -- Use bracket for copy pass begin/end
                bracket
                  (sdlBeginGPUCopyPass cmdBuf)
                  cleanupCopyPass
                  $ \maybeCopyPass -> do
                    case maybeCopyPass of
                      Nothing -> do
                        err <- sdlGetError
                        sdlLog $ "!!! Failed to begin copy pass: " ++ err
                        return False -- Indicate copy pass failure
                      Just copyPass -> do
                        let srcLocation =
                              SDLGPUTransferBufferLocation
                                { gpuTransferBufferLocBuffer = tb,
                                  gpuTransferBufferLocOffset = 0 -- Word32
                                }
                        let dstRegion =
                              SDLGPUBufferRegion
                                { gpuBufRegBuffer = vb,
                                  gpuBufRegOffset = 0, -- Word32
                                  gpuBufRegSize = sizeW32 -- Use Word32
                                }
                        sdlLog $ "Recording upload from " ++ show tb ++ " offset 0 to " ++ show vb ++ " offset 0 size " ++ show sizeW32
                        sdlUploadToGPUBuffer copyPass srcLocation dstRegion False
                        sdlLog "Upload recorded."
                        return True -- Indicate copy pass section succeeded
                >>= \copyPassOk ->
                  -- Check result of copy pass bracket

                  if copyPassOk
                    then do
                      sdlLog $ "Submitting Upload Command Buffer: " ++ show cmdBuf
                      submitted <- sdlSubmitGPUCommandBuffer cmdBuf
                      unless submitted $ do
                        err <- sdlGetError
                        sdlLog $ "!!! Failed to submit upload command buffer: " ++ err
                      return submitted
                    else do
                      sdlLog $ "Copy Pass failed, cancelling command buffer: " ++ show cmdBuf
                      void $ sdlCancelGPUCommandBuffer cmdBuf -- Cancel if copy pass failed
                      return False -- Upload ultimately failed

-- | Render a frame using the vertex buffer
renderFrameGPU :: Context -> Frame -> AppResources -> IO ()
renderFrameGPU context@Context {} _ AppResources {..} =
  withCommandBuffer context $ \cmdbuf ->
    withSwapchainTexture context cmdbuf $ \swapchainTexture _ _ ->
      withRenderPass cmdbuf [clearColorTarget swapchainTexture (SDLFColor 0.0 0.0 0.0 1.0)] Nothing $ \renderPass -> do
        -- Bind the graphics pipeline
        sdlBindGPUGraphicsPipeline renderPass resPipeline

        -- Bind the vertex buffer
        let vertexBufferBinding = SDLGPUBufferBinding resVertexBuffer 0
        sdlBindGPUVertexBuffers renderPass 0 [vertexBufferBinding] -- Slot 0, list

        -- Draw the triangle (3 vertices, 1 instance)
        sdlDrawGPUPrimitives renderPass 3 1 0 0
