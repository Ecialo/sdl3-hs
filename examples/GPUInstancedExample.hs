-- For defining lists directly in records
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- |
-- Example     : GPUIndexOffsetDraw
-- Description : SDL Example: Indexed and offset drawing
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- Based on the SDL_gpu_examples/IndexOffsetDraw C example.
-- Demonstrates:
-- - Creating and populating vertex and index buffers.
-- - Uploading data for both buffers using a single transfer buffer.
-- - Using SDL_DrawGPUIndexedPrimitives with vertex and index offsets.
-- - Using SDL_DrawGPUPrimitives with a vertex offset.
-- - Toggling between indexed and non-indexed drawing.
-- - Toggling the use of vertex/index offsets via keyboard input.
-- |
module Main where

-- Import common init/quit and shader loading

import Control.Exception (bracket, bracketOnError)
import Control.Monad (unless, when)
import Data.Foldable (for_)
import Data.IORef
import Data.Maybe (isJust, isNothing)
import Data.Word (Word16, Word32)
import Data.Int (Int32)
import Foreign.C.Types (CFloat, CSize)
import Foreign.Marshal.Array (pokeArray)
import Foreign.Ptr (castPtr, plusPtr)
import Foreign.Storable (Storable (..), sizeOf)
import GPUCommon
import SDL3
import Text.Printf (printf)

-- Define vertex data for three triangles
vertexData :: [PositionColorVertex]
vertexData =
  [ -- Triangle 1 (RGB)
    PositionColorVertex (-1) (-1) 0 255 0 0 255, -- Red
    PositionColorVertex 1 (-1) 0 0 255 0 255, -- Green
    PositionColorVertex 0 1 0 0 0 255 255, -- Blue
    -- Triangle 2 (Orange/Green/Cyan)
    PositionColorVertex (-1) (-1) 0 255 165 0 255, -- Orange
    PositionColorVertex 1 (-1) 0 0 128 0 255, -- Dark Green
    PositionColorVertex 0 1 0 0 255 255 255, -- Cyan
    -- Triangle 3 (White)
    PositionColorVertex (-1) (-1) 0 255 255 255 255, -- White
    PositionColorVertex 1 (-1) 0 255 255 255 255, -- White
    PositionColorVertex 0 1 0 255 255 255 255 -- White
  ]

-- Define index data (enough for two triangles)
indexData :: [Word16]
indexData = [0, 1, 2, 3, 4, 5]

-- Managed resources: the pipeline, the two buffers, and the toggles the keys switch.
data AppResources = AppResources
  { resPipeline :: SDLGPUGraphicsPipeline,
    resVertexBuffer :: SDLGPUBuffer,
    resIndexBuffer :: SDLGPUBuffer,
    appUseVertexOffset :: IORef Bool,
    appUseIndexOffset :: IORef Bool,
    appUseIndexBuffer :: IORef Bool
  }

main :: IO ()
main =
  runGPUApp
    GPUApp
      { appTitle = "SDL3 Haskell GPU Index/Offset Draw",
        appWindowFlags = [],
        appCreate = createResources,
        appRender = renderFrameGPU,
        appHandleEvent = handleEventGPU,
        appRelease = releaseResources
      }

-- Action to create all GPU resources
createResources :: Context -> IO (Maybe AppResources)
createResources Context {contextDevice = dev, contextWindow = win} = do
  sdlLog "--- Creating App Resources ---"
  -- Bracket ensures shaders are released even if subsequent steps fail
  bracketOnError (loadShaders dev) (releaseShaders dev) $ \case
    Nothing -> return Nothing -- Shader loading failed
    Just (vertShader, fragShader) -> do
      sdlLog "Shaders loaded successfully."

      -- Bracket ensures pipeline released if buffer creation fails
      bracketOnError
        (createPipeline dev win vertShader fragShader)
        (maybe (return ()) (sdlReleaseGPUGraphicsPipeline dev))
        $ \case
          Nothing -> return Nothing -- Pipeline creation failed
          Just pipeline -> do
            sdlLog "Pipeline created successfully."

            -- Bracket ensures buffers released if upload fails
            bracketOnError (createBuffers dev) (releaseBuffers dev) $ \case
              Nothing -> return Nothing -- Buffer creation failed
              Just (vertexBuffer, indexBuffer) -> do
                sdlLog "Vertex and Index Buffers created."

                -- Upload data to buffers
                uploadOk <- uploadBufferData dev vertexBuffer indexBuffer vertexData indexData
                if uploadOk
                  then do
                    sdlLog "Buffer data uploaded successfully."
                    sdlLog "--- App Resources Creation Successful ---"
                    sdlLog "Press Left Arrow to toggle vertex offset (0 or 3)"
                    sdlLog "Press Right Arrow to toggle index offset (0 or 3)"
                    sdlLog "Press Up Arrow to toggle index buffer usage"
                    -- The toggles start at the C example's defaults.
                    useVertexOffset <- newIORef False
                    useIndexOffset <- newIORef False
                    useIndexBuffer <- newIORef True
                    return $
                      Just $
                        AppResources
                          { resPipeline = pipeline,
                            resVertexBuffer = vertexBuffer,
                            resIndexBuffer = indexBuffer,
                            appUseVertexOffset = useVertexOffset,
                            appUseIndexOffset = useIndexOffset,
                            appUseIndexBuffer = useIndexBuffer
                          }
                  else do
                    sdlLog "!!! Buffer data upload failed."
                    -- Buffers released by bracketOnError
                    return Nothing

-- Helper: Load both shaders
loadShaders :: SDLGPUDevice -> IO (Maybe (SDLGPUShader, SDLGPUShader))
loadShaders dev = do
  -- NOTE: Using "PositionColorInstanced.vert" like the C code,
  -- assuming it's compatible with our PositionColorVertex structure
  -- and the non-instanced pipeline setup.
  mVert <- loadShader dev "PositionColorInstanced.vert" SDL_GPU_SHADERSTAGE_VERTEX defaultShaderCreateInfo
  mFrag <- loadShader dev "SolidColor.frag" SDL_GPU_SHADERSTAGE_FRAGMENT defaultShaderCreateInfo
  case (mVert, mFrag) of
    (Just vs, Just fs) -> return $ Just (vs, fs)
    _ -> sdlLog "!!! Failed to load shaders." >> return Nothing

-- Helper: Release shaders
releaseShaders :: SDLGPUDevice -> Maybe (SDLGPUShader, SDLGPUShader) -> IO ()
releaseShaders dev maybePair = for_ maybePair $ \(vs, fs) -> do
  sdlLog "Releasing shaders..."
  sdlReleaseGPUShader dev vs
  sdlReleaseGPUShader dev fs

-- Helper: Create the graphics pipeline
createPipeline :: SDLGPUDevice -> SDLWindow -> SDLGPUShader -> SDLGPUShader -> IO (Maybe SDLGPUGraphicsPipeline)
createPipeline dev win vertShader fragShader = do
  swapchainFormat <- sdlGetGPUSwapchainTextureFormat dev win

  -- Vertex Input State (Matches PositionColorVertex)
  let vertexSize = fromIntegral $ sizeOf (undefined :: PositionColorVertex)
  let colorOffset = fromIntegral $ sizeOf (undefined :: CFloat) * 3
  let vertexAttributes =
        [ SDLGPUVertexAttribute -- Position
            { attribLocation = 0,
              attribSlot = 0,
              attribFormat = SDL_GPU_VERTEXELEMENTFORMAT_FLOAT3,
              attribOffset = 0
            },
          SDLGPUVertexAttribute -- Color
            { attribLocation = 1,
              attribSlot = 0,
              attribFormat = SDL_GPU_VERTEXELEMENTFORMAT_UBYTE4_NORM,
              attribOffset = colorOffset
            }
        ]
      vertexBufferDesc =
        [ SDLGPUVertexBufferDescription -- Single buffer binding
            { descSlot = 0,
              descPitch = vertexSize,
              descInputRate = SDL_GPU_VERTEXINPUTRATE_VERTEX,
              descInstanceStepRate = 0 -- IMPORTANT: Not instanced
            }
        ]
      vertexInputState = SDLGPUVertexInputState vertexBufferDesc vertexAttributes

  let colorTargetDesc = SDLGPUColorTargetDescription swapchainFormat defaultColorTargetBlendState
      targetInfo =
        SDLGPUGraphicsPipelineTargetInfo
          { colorTargets = [colorTargetDesc],
            hasDepthStencil = False,
            depthStencilFormat = SDL_GPU_TEXTUREFORMAT_INVALID
          }

      pipelineCI =
        (defaultGraphicsPipelineCreateInfo vertShader fragShader swapchainFormat)
          { vertexInputState = vertexInputState,
            targetInfo = targetInfo
          }

  mPipeline <- sdlCreateGPUGraphicsPipeline dev pipelineCI
  when (isNothing mPipeline) $ sdlGetError >>= \e -> sdlLog $ "!!! Failed Pipeline creation: " ++ e
  return mPipeline

-- Helper: Create Vertex and Index Buffers
createBuffers :: SDLGPUDevice -> IO (Maybe (SDLGPUBuffer, SDLGPUBuffer))
createBuffers dev = do
  -- Vertex Buffer
  let vertexBufferSize = fromIntegral $ length vertexData * sizeOf (undefined :: PositionColorVertex)
  let vbCI = SDLGPUBufferCreateInfo SDL_GPU_BUFFERUSAGE_VERTEX vertexBufferSize 0
  mVB <- sdlCreateGPUBuffer dev vbCI
  when (isNothing mVB) $ sdlGetError >>= \e -> sdlLog $ "!!! Failed Vertex Buffer creation: " ++ e

  -- Index Buffer
  let indexBufferSize = fromIntegral $ length indexData * sizeOf (undefined :: Word16)
  let ibCI = SDLGPUBufferCreateInfo SDL_GPU_BUFFERUSAGE_INDEX indexBufferSize 0
  mIB <- sdlCreateGPUBuffer dev ibCI
  when (isNothing mIB) $ sdlGetError >>= \e -> sdlLog $ "!!! Failed Index Buffer creation: " ++ e

  case (mVB, mIB) of
    (Just vb, Just ib) -> return $ Just (vb, ib)
    (mvb, mib) -> do
      -- Cleanup partially created buffers
      sdlLog "Buffer creation failed, cleaning up..."
      for_ mvb (sdlReleaseGPUBuffer dev)
      for_ mib (sdlReleaseGPUBuffer dev)
      return Nothing

-- Helper: Release Buffers
releaseBuffers :: SDLGPUDevice -> Maybe (SDLGPUBuffer, SDLGPUBuffer) -> IO ()
releaseBuffers dev maybePair = for_ maybePair $ \(vb, ib) -> do
  sdlLog "Releasing vertex and index buffers..."
  sdlReleaseGPUBuffer dev vb
  sdlReleaseGPUBuffer dev ib

-- Helper: Upload data to both buffers using one transfer buffer
uploadBufferData :: SDLGPUDevice -> SDLGPUBuffer -> SDLGPUBuffer -> [PositionColorVertex] -> [Word16] -> IO Bool
uploadBufferData dev vertexBuffer indexBuffer vertices indices = do
  sdlLog "--- Beginning Buffer Data Upload ---"
  let vertexSize = sizeOf (undefined :: PositionColorVertex)
      numVertices = length vertices
      vertexDataBytes = numVertices * vertexSize
      vertexDataCSize = fromIntegral vertexDataBytes :: CSize
      vertexDataSizeW32 = fromIntegral vertexDataBytes :: Word32

  let indexSize = sizeOf (undefined :: Word16)
      numIndices = length indices
      indexDataBytes = numIndices * indexSize
      indexDataSizeW32 = fromIntegral indexDataBytes :: Word32

  let totalTransferSize = vertexDataSizeW32 + indexDataSizeW32
  sdlLog $ printf "Vertex Data: %d bytes (%d verts * %d bytes/vert)" vertexDataBytes numVertices vertexSize
  sdlLog $ printf "Index Data: %d bytes (%d indices * %d bytes/index)" indexDataBytes numIndices indexSize
  sdlLog $ printf "Total Transfer Size: %d bytes" (fromIntegral totalTransferSize :: Int)

  bracket
    (createTransferBuffer dev totalTransferSize SDL_GPU_TRANSFERBUFFERUSAGE_UPLOAD "transfer")
    (cleanupTransferBuffer dev)
    $ \case
      Nothing -> return False -- Transfer buffer creation failed
      Just transferBuffer -> do
        -- Map, Poke, Unmap
        mapCopySuccess <- bracket
          (sdlMapGPUTransferBuffer dev transferBuffer False)
          (\mPtr -> when (isJust mPtr) $ sdlUnmapGPUTransferBuffer dev transferBuffer)
          $ \case
            Nothing -> sdlLog "!!! Map Transfer Buffer failed" >> return False
            Just mappedPtr -> do
              sdlLog $ "Mapping successful. Ptr: " ++ show mappedPtr ++ ". Copying data..."
              -- Poke vertex data at offset 0
              pokeArray (castPtr mappedPtr) vertices
              sdlLog "Vertex data poked."
              -- Poke index data *after* vertex data
              let indexOffsetPtr = mappedPtr `plusPtr` vertexDataBytes
              pokeArray (castPtr indexOffsetPtr) indices
              sdlLog "Index data poked."
              return True

        -- If mapping/poking succeeded, proceed with upload command buffer
        if mapCopySuccess
          then uploadDataCommandBuffer dev vertexBuffer indexBuffer transferBuffer vertexDataSizeW32 indexDataSizeW32 vertexDataCSize
          else return False

-- Helper: Submit copy commands
uploadDataCommandBuffer :: SDLGPUDevice -> SDLGPUBuffer -> SDLGPUBuffer -> SDLGPUTransferBuffer -> Word32 -> Word32 -> CSize -> IO Bool
uploadDataCommandBuffer dev vb ib tb vbSizeW32 ibSizeW32 vbOffsetCSize = do
  bracket (sdlAcquireGPUCommandBuffer dev) cleanupCommandBuffer $ \case
    Nothing -> sdlLog "!!! Acquire upload CB failed" >> return False
    Just cmdBuf -> do
      copyCommandsOk <- bracket (sdlBeginGPUCopyPass cmdBuf) cleanupCopyPass $ \case
        Nothing -> sdlLog "!!! Begin copy pass failed" >> return False
        Just copyPass -> do
          -- Upload Vertex Data
          let srcVertLoc = SDLGPUTransferBufferLocation tb 0
              dstVertReg = SDLGPUBufferRegion vb 0 vbSizeW32
          sdlLog $ "Recording vertex upload (Size: " ++ show vbSizeW32 ++ ")"
          sdlUploadToGPUBuffer copyPass srcVertLoc dstVertReg False

          -- Upload Index Data
          let srcIndexLoc = SDLGPUTransferBufferLocation tb (fromIntegral vbOffsetCSize) -- Start after vertex data
              dstIndexReg = SDLGPUBufferRegion ib 0 ibSizeW32
          sdlLog $ "Recording index upload (Size: " ++ show ibSizeW32 ++ ")"
          sdlUploadToGPUBuffer copyPass srcIndexLoc dstIndexReg False

          sdlLog "Uploads recorded."
          return True -- Recording success
      if copyCommandsOk
        then do
          sdlLog "Submitting upload command buffer..."
          submitted <- sdlSubmitGPUCommandBuffer cmdBuf
          unless submitted $ sdlGetError >>= \e -> sdlLog $ "!!! Upload submission failed: " ++ e
          return submitted
        else do
          sdlLog "Copy pass failed, skipping submission."
          return False

-- Action to release resources
releaseResources :: Context -> AppResources -> IO ()
releaseResources Context {..} AppResources {..} = do
  sdlLog "--- Releasing App Resources ---"
  sdlLog $ "Releasing Pipeline: " ++ show resPipeline
  sdlReleaseGPUGraphicsPipeline contextDevice resPipeline
  sdlLog $ "Releasing Vertex Buffer: " ++ show resVertexBuffer
  sdlReleaseGPUBuffer contextDevice resVertexBuffer
  sdlLog $ "Releasing Index Buffer: " ++ show resIndexBuffer
  sdlReleaseGPUBuffer contextDevice resIndexBuffer
  sdlLog "--- App Resources Released ---"


-- | Handle a single SDL event, modifying the toggles
handleEventGPU :: Context -> SDLEvent -> AppResources -> IO Bool
handleEventGPU _ event AppResources {..} = case event of
  SDLEventKeyboard (SDLKeyboardEvent _ _ _ _ scancode _ _ _ down _) | down ->
    case scancode of
      SDL_SCANCODE_LEFT -> do
        modifyIORef' appUseVertexOffset not
        readIORef appUseVertexOffset >>= \v -> sdlLog $ "Using vertex offset: " ++ show v
        return False
      SDL_SCANCODE_RIGHT -> do
        modifyIORef' appUseIndexOffset not
        readIORef appUseIndexOffset >>= \v -> sdlLog $ "Using index offset: " ++ show v
        return False
      SDL_SCANCODE_UP -> do
        modifyIORef' appUseIndexBuffer not
        readIORef appUseIndexBuffer >>= \v -> sdlLog $ "Using index buffer: " ++ show v
        return False
      _ -> return False -- Other key press, don't quit
  _ -> return False -- Other event, don't quit

-- | Render a frame: sixteen copies of the first or the second triangle, indexed or not, with or
-- without a vertex and index offset. The swapchain is acquired without waiting.
renderFrameGPU :: Context -> Frame -> AppResources -> IO ()
renderFrameGPU context@Context {} _ AppResources {..} = do
  useVertexOffset <- readIORef appUseVertexOffset
  useIndexOffset <- readIORef appUseIndexOffset
  useIndexBuffer <- readIORef appUseIndexBuffer

  -- Calculate offsets (0 or 3 vertices/indices)
  let vertexOffsetW32 :: Word32 = if useVertexOffset then 3 else 0
  let vertexOffsetI32 :: Int32 = if useVertexOffset then 3 else 0
  let indexOffsetW32 :: Word32 = if useIndexOffset then 3 else 0

  withCommandBuffer context $ \cmdbuf ->
    withSwapchainTextureIfReady context cmdbuf $ \swapchainTexture _ _ ->
      withRenderPass cmdbuf [clearColorTarget swapchainTexture (SDLFColor 0.0 0.0 0.0 1.0)] Nothing $ \renderPass -> do
        -- Bind Pipeline
        sdlBindGPUGraphicsPipeline renderPass resPipeline

        -- Bind Vertex Buffer (offset is always 0 here, draw call uses offset)
        sdlBindGPUVertexBuffers renderPass 0 [SDLGPUBufferBinding resVertexBuffer 0]

        -- Choose Draw Call based on state
        if useIndexBuffer
          then do
            -- Bind Index Buffer (offset is always 0 here)
            sdlBindGPUIndexBuffer renderPass (SDLGPUBufferBinding resIndexBuffer 0) SDL_GPU_INDEXELEMENTSIZE_16BIT

            -- Draw Indexed Primitives
            -- Args: indexCount, instanceCount, firstIndex, vertexOffset, firstInstance
            -- Draw 16 triangles (3 indices)
            sdlDrawGPUIndexedPrimitives renderPass 3 16 indexOffsetW32 vertexOffsetI32 0
          else do
            -- Draw Non-Indexed Primitives
            -- Args: vertexCount, instanceCount, firstVertex, firstInstance
            -- Draw 16 triangles (3 vertices)
            sdlDrawGPUPrimitives renderPass 3 16 vertexOffsetW32 0
