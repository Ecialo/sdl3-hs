{-# LANGUAGE ForeignFunctionInterface #-}
-- | The checks behind the struct-marshalling test suite: the structs the library writes out by
-- hand say what the Haskell value said, field by field, and the bytes no field covers are zero,
-- even when the memory the RTS hands out is not.
module StructMarshallingChecks
  ( Check (..)
  , Outcome (..)
  , checks
  ) where

#include <SDL3/SDL.h>

import Control.Monad (forM_)
import Data.List (intercalate, sort)
import Data.Word (Word8)
import Foreign (Ptr, allocaBytes, fillBytes, withForeignPtr)
import Foreign.C.Types (CInt, CSize, CUInt)
import Foreign.ForeignPtr (mallocForeignPtrBytes)
import Foreign.Marshal.Array (peekArray, withArrayLen)
import Foreign.Ptr (castPtr, nullPtr, plusPtr)
import Foreign.Storable (Storable (peek), peekByteOff)
import System.Directory (getTemporaryDirectory, removeFile)
import System.FilePath ((</>))
import System.IO (IOMode (WriteMode), hPutBuf, withBinaryFile)
import System.Mem (performGC)

import SDL3

data Outcome = Pass | Skip String | Fail String

data Check = Check String (IO Outcome)

checks :: [Check]
checks =
  [ Check "shader create info: code_size and padding over dirty memory" shaderCreateInfo
  , Check "compute pipeline create info: code_size and padding over dirty memory" computeCreateInfo
  , Check "graphics pipeline create info: the nested structs are written in full" graphicsCreateInfo
  , Check "graphics pipeline target info: padding is zero" targetInfoCheck
  , Check "vertex input state: arrays and counts" vertexInputStateCheck
  , Check "sdlLoadFile: the size is a size_t" loadFile
  ]

------------------------------------------------------------------------
-- Dirty memory

-- | Makes the pinned allocator hand out used memory: 20000 blocks that held 0xAB go back to it,
-- and the next allocaBytes comes from there. Returns False when the memory still comes back
-- clean, as an RTS with a different allocator may do. The checks then cannot tell zeroing from
-- luck, and say so instead of passing.
dirtyMemory :: Int -> IO Bool
dirtyMemory bytes = go (3 :: Int)
  where
    go 0 = return False
    go n = do
      forM_ [1 .. 20000 :: Int] $ \_ -> do
        block <- mallocForeignPtrBytes 128
        withForeignPtr block $ \p -> fillBytes p 0xAB 128
      performGC
      dirty <- allocaBytes bytes $ \p -> do
        b <- peekByteOff p (bytes - 1 :: Int) :: IO Word8
        return (b == 0xAB)
      if dirty then return True else go (n - 1)

-- | A check that ran over dirty memory passes when it found nothing; over clean memory it has
-- shown nothing, and says so.
judge :: Bool -> [String] -> Outcome
judge _ (_ : problems) = Fail (intercalate "; " problems)
judge True [] = Pass
judge False [] = Skip "the allocator handed out clean memory, so nothing would have shown"

------------------------------------------------------------------------
-- Layout

-- | A struct as far as this test needs it: where each field starts, how long the last one is,
-- and how long the whole struct is.
data Layout = Layout [Int] Int Int

-- | Offsets of the bytes no field covers.
padding :: Layout -> [Int]
padding (Layout offsets lastSize total) =
  [b | b <- [0 .. total - 1], not (any (\(a, z) -> a <= b && b < z) spans)]
  where
    starts = sort offsets
    spans = zip starts (drop 1 starts ++ [last starts + lastSize])

-- | The padding bytes that are not zero, with their offsets.
garbageIn :: Ptr () -> Layout -> IO [(Int, Word8)]
garbageIn p layout = concat <$> mapM at (padding layout)
  where
    at o = do
      b <- peekByteOff p o
      return [(o, b) | b /= 0]

shaderLayout :: Layout
shaderLayout = Layout
  [ #{offset SDL_GPUShaderCreateInfo, code}
  , #{offset SDL_GPUShaderCreateInfo, code_size}
  , #{offset SDL_GPUShaderCreateInfo, entrypoint}
  , #{offset SDL_GPUShaderCreateInfo, format}
  , #{offset SDL_GPUShaderCreateInfo, stage}
  , #{offset SDL_GPUShaderCreateInfo, num_samplers}
  , #{offset SDL_GPUShaderCreateInfo, num_storage_textures}
  , #{offset SDL_GPUShaderCreateInfo, num_storage_buffers}
  , #{offset SDL_GPUShaderCreateInfo, num_uniform_buffers}
  , #{offset SDL_GPUShaderCreateInfo, props}
  ] #{size SDL_PropertiesID} #{size SDL_GPUShaderCreateInfo}

computeLayout :: Layout
computeLayout = Layout
  [ #{offset SDL_GPUComputePipelineCreateInfo, code}
  , #{offset SDL_GPUComputePipelineCreateInfo, code_size}
  , #{offset SDL_GPUComputePipelineCreateInfo, entrypoint}
  , #{offset SDL_GPUComputePipelineCreateInfo, format}
  , #{offset SDL_GPUComputePipelineCreateInfo, num_samplers}
  , #{offset SDL_GPUComputePipelineCreateInfo, num_readonly_storage_textures}
  , #{offset SDL_GPUComputePipelineCreateInfo, num_readonly_storage_buffers}
  , #{offset SDL_GPUComputePipelineCreateInfo, num_readwrite_storage_textures}
  , #{offset SDL_GPUComputePipelineCreateInfo, num_readwrite_storage_buffers}
  , #{offset SDL_GPUComputePipelineCreateInfo, num_uniform_buffers}
  , #{offset SDL_GPUComputePipelineCreateInfo, threadcount_x}
  , #{offset SDL_GPUComputePipelineCreateInfo, threadcount_y}
  , #{offset SDL_GPUComputePipelineCreateInfo, threadcount_z}
  , #{offset SDL_GPUComputePipelineCreateInfo, props}
  ] #{size SDL_PropertiesID} #{size SDL_GPUComputePipelineCreateInfo}

------------------------------------------------------------------------
-- GPU create infos

-- | code_size is a size_t; the binding used to write its low 4 bytes over whatever was there.
codeSizeProblems :: CSize -> [(Int, Word8)] -> [String]
codeSizeProblems readSize garbage =
  [ "code_size is " ++ show readSize ++ ", wrote 4096" | readSize /= 4096 ]
  ++ [ "padding bytes hold " ++ show (take 8 garbage) | not (null garbage) ]

shaderCreateInfo :: IO Outcome
shaderCreateInfo = do
  dirty <- dirtyMemory #{size SDL_GPUShaderCreateInfo}
  let createInfo = SDLGPUShaderCreateInfo nullPtr 4096 "main" (SDLGPUShaderFormat 0) 0 0 0 0 0 0
  problems <- withGPUShaderCreateInfo createInfo $ \p -> do
    readSize <- #{peek SDL_GPUShaderCreateInfo, code_size} p
    garbage <- garbageIn p shaderLayout
    return (codeSizeProblems readSize garbage)
  return (judge dirty problems)

computeCreateInfo :: IO Outcome
computeCreateInfo = do
  dirty <- dirtyMemory #{size SDL_GPUComputePipelineCreateInfo}
  let createInfo = SDLGPUComputePipelineCreateInfo nullPtr 4096 "main" (SDLGPUShaderFormat 0) 1 2 3 4 5 6 8 4 2 0
  problems <- withGPUComputePipelineCreateInfo createInfo $ \p -> do
    readSize <- #{peek SDL_GPUComputePipelineCreateInfo, code_size} p
    garbage <- garbageIn p computeLayout
    x <- #{peek SDL_GPUComputePipelineCreateInfo, threadcount_x} p :: IO CUInt
    y <- #{peek SDL_GPUComputePipelineCreateInfo, threadcount_y} p :: IO CUInt
    z <- #{peek SDL_GPUComputePipelineCreateInfo, threadcount_z} p :: IO CUInt
    return (codeSizeProblems readSize garbage ++ [ "thread counts are " ++ show [x, y, z] | [x, y, z] /= [8, 4, 2] ])
  return (judge dirty problems)

graphicsCreateInfo :: IO Outcome
graphicsCreateInfo = do
  dirty <- dirtyMemory #{size SDL_GPUGraphicsPipelineCreateInfo}
  let vertexBuffer = SDLGPUVertexBufferDescription 1 256 0 4
      vertexAttrib = SDLGPUVertexAttribute 2 1 0 16
      stencil = SDLGPUStencilOpState 1 2 3 4
      createInfo = SDLGPUGraphicsPipelineCreateInfo
        { vertexShader = SDLGPUShader nullPtr
        , fragmentShader = SDLGPUShader nullPtr
        , vertexInputState = SDLGPUVertexInputState [vertexBuffer] [vertexAttrib]
        , primitiveType = 3
        , rasterizerState = SDLGPURasterizerState 0 1 0 0.5 0.25 1 True True
        , multisampleState = SDLGPUMultisampleState 1 0 False False
        , depthStencilState = SDLGPUDepthStencilState 2 stencil stencil 0xFF 0x0F True False False
        , targetInfo = SDLGPUGraphicsPipelineTargetInfo [SDLGPUColorTargetDescription 0 blendState] 0 True
        , pipelineProps = 0
        }
  problems <- withGPUGraphicsPipelineCreateInfo createInfo $ \p -> do
    let vertexPtr = #{ptr SDL_GPUGraphicsPipelineCreateInfo, vertex_input_state} p
        targetPtr = #{ptr SDL_GPUGraphicsPipelineCreateInfo, target_info} p
    vertexProblems <- vertexInputProblems vertexPtr ([vertexBuffer], [vertexAttrib])
    targetProblems <- targetProblemsAt targetPtr (1, True)
    rasterizer <- peek (#{ptr SDL_GPUGraphicsPipelineCreateInfo, rasterizer_state} p) :: IO SDLGPURasterizerState
    return (vertexProblems ++ targetProblems ++ [ "rasterizer_state reads back as " ++ show rasterizer | rasterizer /= rasterizerState createInfo ])
  return (judge dirty problems)

blendState :: SDLGPUColorTargetBlendState
blendState = SDLGPUColorTargetBlendState 0 1 0 0 1 0 (SDLGPUColorComponentFlags 0xF) False True

targetPadding :: [Int]
targetPadding =
  [ #{offset SDL_GPUGraphicsPipelineTargetInfo, padding1}
  , #{offset SDL_GPUGraphicsPipelineTargetInfo, padding2}
  , #{offset SDL_GPUGraphicsPipelineTargetInfo, padding3}
  ]

-- | Reads a SDL_GPUGraphicsPipelineTargetInfo at the address: its padding, and what it says
-- about its targets.
targetProblemsAt :: Ptr a -> (Int, Bool) -> IO [String]
targetProblemsAt p (numTargets, hasDepth) = do
  paddingBytes <- mapM (\o -> peekByteOff p o :: IO Word8) targetPadding
  targets <- #{peek SDL_GPUGraphicsPipelineTargetInfo, num_color_targets} p :: IO CUInt
  depth <- #{peek SDL_GPUGraphicsPipelineTargetInfo, has_depth_stencil_target} p :: IO Word8
  return ([ "target_info padding bytes are " ++ show paddingBytes | paddingBytes /= [0, 0, 0] ]
          ++ [ "num_color_targets is " ++ show targets | targets /= fromIntegral numTargets ]
          ++ [ "has_depth_stencil_target is " ++ show depth | (depth /= 0) /= hasDepth ])

-- | Reads a SDL_GPUVertexInputState-- | Reads a SDL_GPUVertexInputState at the address and compares it with what was written.
vertexInputProblems :: Ptr a -> ([SDLGPUVertexBufferDescription], [SDLGPUVertexAttribute]) -> IO [String]
vertexInputProblems p want = do
  bufs <- #{peek SDL_GPUVertexInputState, vertex_buffer_descriptions} p :: IO (Ptr SDLGPUVertexBufferDescription)
  numBufs <- #{peek SDL_GPUVertexInputState, num_vertex_buffers} p :: IO CUInt
  attrs <- #{peek SDL_GPUVertexInputState, vertex_attributes} p :: IO (Ptr SDLGPUVertexAttribute)
  numAttrs <- #{peek SDL_GPUVertexInputState, num_vertex_attributes} p :: IO CUInt
  readBufs <- peekArray (fromIntegral numBufs) bufs
  readAttrs <- peekArray (fromIntegral numAttrs) attrs
  return ([ "vertex_buffer_descriptions is NULL" | bufs == nullPtr ]
          ++ [ "vertex_attributes is NULL" | attrs == nullPtr ]
          ++ [ "reads back as " ++ show (SDLGPUVertexInputState readBufs readAttrs) | (readBufs, readAttrs) /= want ])

vertexInputValue :: ([SDLGPUVertexBufferDescription], [SDLGPUVertexAttribute])
vertexInputValue =
  ( [SDLGPUVertexBufferDescription 0 32 0 0, SDLGPUVertexBufferDescription 1 64 1 2]
  , map (\i -> SDLGPUVertexAttribute i i 0 (fromIntegral i * 8)) [0 .. 2] )

targetInfoCheck :: IO Outcome
targetInfoCheck = do
  dirty <- dirtyMemory #{size SDL_GPUGraphicsPipelineTargetInfo}
  let targets = [SDLGPUColorTargetDescription 0 blendState, SDLGPUColorTargetDescription 1 blendState]
  problems <- withGPUGraphicsPipelineTargetInfo (SDLGPUGraphicsPipelineTargetInfo targets 1 False) $ \p -> do
    problems' <- targetProblemsAt p (2, False)
    format <- #{peek SDL_GPUGraphicsPipelineTargetInfo, depth_stencil_format} p :: IO CInt
    return (problems' ++ [ "depth_stencil_format is " ++ show format | format /= 1 ])
  return (judge dirty problems)

vertexInputStateCheck :: IO Outcome
vertexInputStateCheck = do
  dirty <- dirtyMemory #{size SDL_GPUVertexInputState}
  problems <- withGPUVertexInputState (uncurry SDLGPUVertexInputState vertexInputValue) $ \p -> do
    problems' <- vertexInputProblems p vertexInputValue
    numBufs <- #{peek SDL_GPUVertexInputState, num_vertex_buffers} p :: IO CUInt
    numAttrs <- #{peek SDL_GPUVertexInputState, num_vertex_attributes} p :: IO CUInt
    return (problems' ++ [ "counts are " ++ show [numBufs, numAttrs] | [numBufs, numAttrs] /= [2, 3] ])
  return (judge dirty problems)

------------------------------------------------------------------------
-- IO

fileContent :: [Word8]
fileContent = map (fromIntegral . (`mod` 251)) [0 .. 99999 :: Int]

-- | The size SDL reports is a size_t; the binding used to cut it to 32 bits.
loadFile :: IO Outcome
loadFile = do
  dir <- getTemporaryDirectory
  let path = dir </> "sdl3-hs-struct-marshalling.bin"
      n = length fileContent
  withArrayLen fileContent $ \len p -> withBinaryFile path WriteMode $ \h -> hPutBuf h p len
  loaded <- sdlLoadFile path
  outcome <- case loaded of
    Nothing -> return (Fail "sdlLoadFile returned Nothing")
    Just (p, readSize) -> do
      bytes <- peekArray n (castPtr p) :: IO [Word8]
      free p
      return $ if readSize /= fromIntegral n || bytes /= fileContent
                 then Fail ("read " ++ show readSize ++ " bytes, the file has " ++ show n)
                 else Pass
  removeFile path
  return outcome
