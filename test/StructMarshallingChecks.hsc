{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | The checks behind the struct-marshalling test suite. The structs the library writes out by
-- hand say what the Haskell value said, field by field, and the bytes no field covers are zero,
-- even when the memory the RTS hands out is not. The values SDL passes by value come through
-- the C helpers intact.
module StructMarshallingChecks
  ( Check (..)
  , Outcome (..)
  , checks
  ) where

#include <SDL3/SDL.h>

import Control.Exception (SomeException, try)
import Data.Bits ((.&.))
import Control.Monad (forM_)
import Data.List (intercalate, sort)
import Data.Word (Word16, Word32, Word8)
import Foreign (Ptr, allocaBytes, fillBytes, nullFunPtr, with, withForeignPtr)
import Foreign.C.Types (CFloat, CInt (..), CSize, CUInt)
import Foreign.ForeignPtr (mallocForeignPtrBytes)
import Foreign.Marshal.Alloc (alloca)
import qualified Foreign.Marshal.Alloc as Alloc
import Foreign.Marshal.Array (peekArray, withArrayLen)
import Foreign.Marshal.Utils (new)
import Foreign.Ptr (castPtr, nullPtr, plusPtr)
import Foreign.Storable (Storable (..), peekByteOff)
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
  , Check "GUID: a virtual gamepad's GUID carries its vendor and product" gamepadGuid
  , Check "GUID: sdlGetJoystickGUIDInfo reads vendor and product back" guidInfo
  , Check "GUID: the Xbox controller mapping comes back as a non-empty string" gamepadMapping
  , Check "blend constants: a call without a render pass is refused, not crashed" blendConstants
  , Check "haptic: a constant effect keeps its type and direction" $
      hapticEffectCheck constantType constantDirection (HapticConstant constantEffect) constantEffect
        #{offset SDL_HapticConstant, type} #{offset SDL_HapticConstant, direction}
  , Check "haptic: a periodic effect keeps its type and direction" $
      hapticEffectCheck periodicType periodicDirection (HapticPeriodic periodicEffect) periodicEffect
        #{offset SDL_HapticPeriodic, type} #{offset SDL_HapticPeriodic, direction}
  , Check "haptic: a condition effect keeps its type and direction" $
      hapticEffectCheck conditionType conditionDirection (HapticCondition conditionEffect) conditionEffect
        #{offset SDL_HapticCondition, type} #{offset SDL_HapticCondition, direction}
  , Check "haptic: a ramp effect keeps its type and direction" $
      hapticEffectCheck rampType rampDirection (HapticRamp rampEffect) rampEffect
        #{offset SDL_HapticRamp, type} #{offset SDL_HapticRamp, direction}
  , Check "haptic: a custom effect keeps its type and direction" $
      hapticEffectCheck customType customDirection (HapticCustom customEffect) customEffect
        #{offset SDL_HapticCustom, type} #{offset SDL_HapticCustom, direction}
  , Check "gamepad bindings: a binding is 32 bytes and stays inside them" bindingLayout
  , Check "gamepad bindings: the virtual gamepad's axes span -32768 to 32767" gamepadBindings
  , Check "surface: a created surface reads back whole" surfaceFields
  , Check "display mode: nine fields round-trip, and a real mode reads back" displayModeFields
  , Check "rects: equal within FLT_EPSILON, the value C defines" rectsEpsilon
  , Check "atomics: 4 bytes wide, and a write stays inside" atomicLayout
  , Check "atomics: SDL's functions work on a with-allocated value" atomicOperations
  , Check "TLS: two IDs hold two independent values" tlsIndependent
  , Check "window: flags, opacity and progress read back from a hidden window" windowQueries
  , Check "events: an event C fills by field name reads back field by field" eventDecoding
  , Check "events: poke writes the bytes C would write, over dirty memory" eventPoking
  , Check "events: pushed events come back, and sdlPeepEvents fetches into a list" eventQueue
  , Check "events: the window of an event, of a text input event too" eventWindow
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

------------------------------------------------------------------------
-- Values SDL passes by value

-- | The gamepad subsystem, for the duration of an action. Needs no hardware.
withJoysticks :: IO Outcome -> IO Outcome
withJoysticks action = do
  ok <- sdlInitSubSystem [SDL_INIT_GAMEPAD]
  if not ok
    then Fail . ("SDL_InitSubSystem(SDL_INIT_GAMEPAD) failed: " ++) <$> sdlGetError
    else do
      outcome <- action
      sdlQuitSubSystem [SDL_INIT_GAMEPAD]
      return outcome

-- | Attaches a virtual gamepad: a joystick with known vendor and product IDs, no hardware.
withVirtualGamepad :: (SDLJoystickID -> IO Outcome) -> IO Outcome
withVirtualGamepad action = withJoysticks $
  with virtualGamepad $ \desc -> do
    joystickID <- sdlAttachVirtualJoystick desc
    if joystickID == SDLJoystickID 0
      then Fail . ("SDL_AttachVirtualJoystick failed: " ++) <$> sdlGetError
      else do
        outcome <- action joystickID
        _ <- sdlDetachVirtualJoystick joystickID
        return outcome

virtualGamepad :: SDLVirtualJoystickDesc
virtualGamepad = SDLVirtualJoystickDesc
  { virtualVersion = #{size SDL_VirtualJoystickDesc}
  , virtualType = SDL_JOYSTICK_TYPE_GAMEPAD
  , virtualVendorID = vendorID
  , virtualProductID = productID
  , virtualNAxes = 6
  , virtualNButtons = 17
  , virtualNBalls = 0
  , virtualNHats = 0
  , virtualNTouchpads = 0
  , virtualNSensors = 0
  , virtualButtonMask = 0x1FFFF
  , virtualAxisMask = 0x3F
  , virtualName = "sdl3-hs virtual gamepad"
  , virtualTouchpads = []
  , virtualSensors = []
  , virtualUserdata = nullPtr
  , virtualUpdate = nullFunPtr
  , virtualSetPlayerIdx = nullFunPtr
  , virtualRumble = nullFunPtr
  , virtualRumbleTrig = nullFunPtr
  , virtualSetLED = nullFunPtr
  , virtualSendEffect = nullFunPtr
  , virtualSetSensors = nullFunPtr
  , virtualCleanup = nullFunPtr
  }

vendorID, productID :: Word16
vendorID = 0x1234
productID = 0x5678

-- | A GUID is 16 bytes; the vendor ID sits in bytes 4 and 5, the product ID in 8 and 9, both
-- little-endian.
guidProblems :: SDLGUID -> [String]
guidProblems (SDLGUID bytes)
  | length bytes /= 16 = ["the GUID has " ++ show (length bytes) ++ " bytes"]
  | otherwise =
      [ "vendor ID bytes are " ++ show (take 2 (drop 4 bytes)) | take 2 (drop 4 bytes) /= le16 vendorID ]
      ++ [ "product ID bytes are " ++ show (take 2 (drop 8 bytes)) | take 2 (drop 8 bytes) /= le16 productID ]

le16 :: Word16 -> [Word8]
le16 w = [fromIntegral w, fromIntegral (w `div` 256)]

gamepadGuid :: IO Outcome
gamepadGuid = withVirtualGamepad $ \joystickID -> do
  fromJoystick <- sdlGetJoystickGUIDForID joystickID
  fromGamepad <- sdlGetGamepadGUIDForID joystickID
  text <- sdlGUIDToString fromJoystick
  return $ judge'
    (guidProblems fromJoystick
     ++ [ "the gamepad GUID differs from the joystick GUID: " ++ show fromGamepad | fromGamepad /= fromJoystick ]
     ++ [ "as text: " ++ show text ++ ", expected 32 hex digits" | length text /= 32 || not (all (`elem` "0123456789abcdef") text) ])

-- | Found problems are failures; none is a pass. These checks do not depend on dirty memory.
judge' :: [String] -> Outcome
judge' [] = Pass
judge' problems = Fail (intercalate "; " problems)

guidInfo :: IO Outcome
guidInfo = withVirtualGamepad $ \joystickID -> do
  guid <- sdlGetJoystickGUIDForID joystickID
  (vendor', product', _, _) <- alloca $ \v -> alloca $ \p -> alloca $ \ver -> alloca $ \crc -> do
    mapM_ (\q -> poke q (0xFFFF :: Word16)) [v, p, ver, crc]
    sdlGetJoystickGUIDInfo guid v p ver crc
    (,,,) <$> peek v <*> peek p <*> peek ver <*> peek crc
  return $ judge'
    ([ "vendor is " ++ show vendor' | vendor' /= vendorID ]
     ++ [ "product is " ++ show product' | product' /= productID ])

gamepadMapping :: IO Outcome
gamepadMapping = withJoysticks $ do
  guid <- sdlStringToGUID "030000005e0400008e02000010010000"
  mapping <- sdlGetGamepadMappingForGUID guid
  return $ case mapping of
    Just m | not (null m) -> Pass
    other -> Fail ("got " ++ show other)

-- | SDL_FColor goes through a C helper. Without a render pass SDL refuses the call before it
-- reads the color; the check is that the call comes back at all and says why.
blendConstants :: IO Outcome
blendConstants = do
  _ <- sdlGetError
  sdlSetGPUBlendConstants (SDLGPURenderPass nullPtr) (SDLFColor 1 0 0 1)
  err <- sdlGetError
  return $ if null err then Fail "no error was reported for a missing render pass" else Pass

------------------------------------------------------------------------
-- Haptic effects

-- | The direction every effect type accepts.
polar :: SDLHapticDirection
polar = SDLHapticDirection sdlHapticPolar [9000, 0, 0]

constantEffect :: SDLHapticConstant
constantEffect = SDLHapticConstant sdlHapticConstant polar 1000 0 1 0 32767 100 32767 100 0

periodicEffect :: SDLHapticPeriodic
periodicEffect = SDLHapticPeriodic sdlHapticSine polar 2000 10 2 50 20 10000 (-5000) 90 100 32767 200 32767

conditionEffect :: SDLHapticCondition
conditionEffect = SDLHapticCondition sdlHapticSpring polar 3000 0 0 10 [1, 2, 3] [4, 5, 6] [7, 8, 9] [10, 11, 12] [13, 14, 15] [-16, -17, -18]

rampEffect :: SDLHapticRamp
rampEffect = SDLHapticRamp sdlHapticRamp polar 1500 5 3 20 (-32768) 32767 50 32767 50 32767

customEffect :: SDLHapticCustom
customEffect = SDLHapticCustom sdlHapticCustom polar 2500 0 0 30 2 40 3 nullPtr 20 1000 20 1000

-- | Writes an effect over used memory and reads it back two ways: through the C layout of its
-- struct, the type is the one written and the direction is whole; through the Storable
-- instances, both the struct and the union carrying it give the value back.
-- typeOffset and directionOffset are where C finds the two in the struct.
hapticEffectCheck :: forall a. (Eq a, Show a, Storable a) => (a -> Word16) -> (a -> SDLHapticDirection)
                                                            -> SDLHapticEffect -> a -> Int -> Int -> IO Outcome
hapticEffectCheck typ dir union eff typeOffset directionOffset = do
  layout <- allocaBytes #{size SDL_HapticEffect} $ \p -> do
    fillBytes p 0xEE #{size SDL_HapticEffect}
    poke (castPtr p :: Ptr a) eff
    cType <- peekByteOff p typeOffset :: IO Word16
    cDirection <- peek (p `plusPtr` directionOffset) :: IO SDLHapticDirection
    back <- peek (castPtr p :: Ptr a)
    return ([ "C reads type " ++ show cType ++ ", wrote " ++ show (typ eff) | cType /= typ eff ]
            ++ [ "C reads direction " ++ show cDirection | cDirection /= dir eff ]
            ++ [ "reads back as " ++ show back | back /= eff ])
  unionBack <- try (with union peek)
  return $ judge'
    (layout ++ case unionBack of
       Right u | u /= union -> ["the union reads back as " ++ show u]
       Left (e :: SomeException) -> ["the union does not read back: " ++ show e]
       _ -> [])

------------------------------------------------------------------------
-- Field widths

-- | The size of the struct C declares, against what the Storable instance says.
sizeProblems :: Int -> Int -> Int -> Int -> [String]
sizeProblems cSize cAlignment hsSize hsAlignment =
  [ "sizeOf is " ++ show hsSize ++ ", C says " ++ show cSize | hsSize /= cSize ]
  ++ [ "alignment is " ++ show hsAlignment ++ ", C says " ++ show cAlignment | hsAlignment /= cAlignment ]

-- | SDL_GamepadBinding holds its numbers in C ints. The fields used to be Ints, written 8 bytes
-- wide: each one ran into the next, the last ran past the struct, and the type fields were
-- overwritten. The 0xCA bytes around the struct catch a write that does not stay inside.
bindingLayout :: IO Outcome
bindingLayout = do
  let binding = SDLGamepadBinding SDL_GAMEPAD_BINDTYPE_AXIS (BindingInputAxis 1 (-32768) 32767)
                  SDL_GAMEPAD_BINDTYPE_AXIS (BindingOutputAxis (SDLGamepadAxis 2) (-1) 1)
      structSize = #{size SDL_GamepadBinding}
  (problems, canaries) <- allocaBytes (structSize + 16) $ \p -> do
    fillBytes p 0xCA (structSize + 16)
    let q = p `plusPtr` 8 :: Ptr SDLGamepadBinding
    poke q binding
    back <- peek q
    inputType <- #{peek SDL_GamepadBinding, input_type} q :: IO CInt
    axis <- #{peek SDL_GamepadBinding, input.axis.axis} q :: IO CInt
    axisMin <- #{peek SDL_GamepadBinding, input.axis.axis_min} q :: IO CInt
    axisMax <- #{peek SDL_GamepadBinding, input.axis.axis_max} q :: IO CInt
    outputType <- #{peek SDL_GamepadBinding, output_type} q :: IO CInt
    outputAxis <- #{peek SDL_GamepadBinding, output.axis.axis} q :: IO CInt
    outputMin <- #{peek SDL_GamepadBinding, output.axis.axis_min} q :: IO CInt
    outputMax <- #{peek SDL_GamepadBinding, output.axis.axis_max} q :: IO CInt
    before <- peekArray 8 (castPtr p) :: IO [Word8]
    after <- peekArray 8 (castPtr (q `plusPtr` structSize)) :: IO [Word8]
    let fields = [inputType, axis, axisMin, axisMax, outputType, outputAxis, outputMin, outputMax]
    return ( sizeProblems structSize #{alignment SDL_GamepadBinding}
               (sizeOf (undefined :: SDLGamepadBinding)) (alignment (undefined :: SDLGamepadBinding))
           ++ [ "the C fields read " ++ show fields ++ ", wrote [2,1,-32768,32767,2,2,-1,1]"
              | fields /= [2, 1, -32768, 32767, 2, 2, -1, 1] ]
           ++ [ "reads back as " ++ show back | back /= binding ]
           , before ++ after )
  return $ judge'
    (problems ++ [ "a write left the struct: the bytes around it are " ++ show canaries | canaries /= replicate 16 0xCA ])

-- | The bindings SDL builds for a gamepad: every axis binding is one axis with the full range.
gamepadBindings :: IO Outcome
gamepadBindings = withVirtualGamepad $ \joystickID -> do
  opened <- sdlOpenGamepad joystickID
  case opened of
    Nothing -> Fail . ("SDL_OpenGamepad failed: " ++) <$> sdlGetError
    Just gamepad -> do
      bindings <- sdlGetGamepadBindings gamepad
      sdlCloseGamepad gamepad
      let axes = [b | b@(SDLGamepadBinding _ BindingInputAxis {} _ _) <- bindings]
          buttons = [b | b@(SDLGamepadBinding _ (BindingInputButton _) _ _) <- bindings]
          axisOk (SDLGamepadBinding _ (BindingInputAxis axis lo hi) _ _) = lo == -32768 && hi == 32767 && 0 <= axis && axis < 6
          axisOk _ = False
          buttonOk (SDLGamepadBinding _ (BindingInputButton btn) _ _) = 0 <= btn && btn < 17
          buttonOk _ = False
      return $ judge'
        ([ "SDL reports no bindings" | null bindings ]
         ++ [ "no axis bindings among " ++ show (length bindings) | null axes ]
         ++ [ "axis binding out of range: " ++ show b | b <- axes, not (axisOk b) ]
         ++ [ "button binding out of range: " ++ show b | b <- buttons, not (buttonOk b) ])

-- | SDL_Surface: the Int fields are C ints and the struct ends with a reserved pointer. A
-- surface made by SDL is read back through the instance, and a value written by the instance
-- reads back as itself.
surfaceFields :: IO Outcome
surfaceFields = do
  created <- sdlCreateSurface 16 9 SDL_PIXELFORMAT_RGBA8888
  case created of
    Nothing -> Fail . ("SDL_CreateSurface failed: " ++) <$> sdlGetError
    Just surface -> do
      back <- peek surface
      sdlDestroySurface surface
      let value = SDLSurface (SDLSurfaceFlags 0) SDL_PIXELFORMAT_RGBA8888 16 9 64 nullPtr 1 nullPtr
      roundtrip <- with value peek
      return $ judge'
        ( sizeProblems #{size SDL_Surface} #{alignment SDL_Surface}
            (sizeOf (undefined :: SDLSurface)) (alignment (undefined :: SDLSurface))
        ++ [ "reads back as " ++ show back
           | surfaceW back /= 16 || surfaceH back /= 9 || surfacePitch back /= 64
             || surfaceFormat back /= SDL_PIXELFORMAT_RGBA8888 || surfacePixels back == nullPtr
             || surfaceRefcount back /= 1 ]
        ++ [ "a written value reads back as " ++ show roundtrip | roundtrip /= value ] )

-- | The video subsystem on the dummy driver, for the duration of an action.
withDummyVideo :: IO [String] -> IO [String]
withDummyVideo action = do
  _ <- sdlSetHint sdlHintVideoDriver "dummy"
  video <- sdlInitSubSystem [SDL_INIT_VIDEO]
  if not video
    then (: []) . ("SDL_InitSubSystem(SDL_INIT_VIDEO) failed: " ++) <$> sdlGetError
    else do
      problems <- action
      sdlQuitSubSystem [SDL_INIT_VIDEO]
      return problems

-- | SDL_DisplayMode gained a precise refresh rate and an internal pointer; the instance used to
-- write six of its nine fields. A value with all nine written reads back as itself, and so does
-- the mode of a real display.
displayModeFields :: IO Outcome
displayModeFields = do
  let internal = nullPtr `plusPtr` 8
      mode = SDLDisplayMode 7 SDL_PIXELFORMAT_RGBA8888 1920 1080 2.0 59.94 60000 1001 internal
  roundtrip <- with mode peek
  realProblems <- withDummyVideo $ do
    displays <- sdlGetDisplays
    case displays of
      [] -> return ["the dummy driver reports no display"]
      (display : _) -> do
        desktop <- sdlGetDesktopDisplayMode display
        case desktop of
          Nothing -> return ["SDL_GetDesktopDisplayMode returned Nothing"]
          Just m -> do
            r <- with m peek
            return ( [ "the desktop mode reads back as " ++ show m | sdlDmWidth m <= 0 || sdlDmHeight m <= 0 ]
                     ++ [ "the desktop mode does not round-trip: " ++ show (m, r) | r /= m ] )
  return $ judge'
    ( sizeProblems #{size SDL_DisplayMode} #{alignment SDL_DisplayMode}
        (sizeOf (undefined :: SDLDisplayMode)) (alignment (undefined :: SDLDisplayMode))
    ++ [ "reads back as " ++ show roundtrip | roundtrip /= mode ]
    ++ realProblems )

-- | SDL_FLT_EPSILON went through #const, which keeps the integer part: the epsilon was 0, and
-- sdlRectsEqualFloat compared exactly. Scaled by 2^32 it is a whole number, which #const can
-- carry: 512, since FLT_EPSILON is 2^-23.
rectsEpsilon :: IO Outcome
rectsEpsilon = do
  let a = SDLFRect 0 0 1 1
      scaled = #{const (SDL_FLT_EPSILON * 4294967296.0)} :: Int
      epsilon = fromIntegral scaled / 4294967296.0 :: CFloat
  return $ judge'
    ([ "sdlFltEpsilon is " ++ show sdlFltEpsilon ++ ", the header says " ++ show epsilon
      | scaled /= 512 || sdlFltEpsilon /= epsilon ]
     ++ [ "a shift of FLT_EPSILON / 2 counts as different" | not (sdlRectsEqualFloat a (SDLFRect (epsilon / 2) 0 1 1)) ]
     ++ [ "a shift of 2 FLT_EPSILON counts as equal" | sdlRectsEqualFloat a (SDLFRect (epsilon * 2) 0 1 1) ])

------------------------------------------------------------------------
-- Atomics and TLS

-- | SDL_AtomicInt and SDL_AtomicU32 are 4 bytes. The types used to hold a pointer: sizeOf said
-- 4 while peek and poke went through a Ptr, 8 bytes wide, so a write ran over what followed
-- and a read pulled half of the next object in.
atomicLayout :: IO Outcome
atomicLayout = allocaBytes 24 $ \p -> do
  fillBytes p 0xCA 24
  let q = p `plusPtr` 4 :: Ptr SDLAtomicInt
      r = p `plusPtr` 16 :: Ptr SDLAtomicU32
  poke q (SDLAtomicInt 0x11223344)
  poke r (SDLAtomicU32 0x55667788)
  back <- peek q
  backU <- peek r
  bytes <- peekArray 24 (castPtr p) :: IO [Word8]
  cInt <- #{peek SDL_AtomicInt, value} (castPtr q) :: IO CInt
  cU32 <- #{peek SDL_AtomicU32, value} (castPtr r) :: IO Word32
  let wanted = replicate 4 0xCA ++ [0x44, 0x33, 0x22, 0x11] ++ replicate 8 0xCA
               ++ [0x88, 0x77, 0x66, 0x55] ++ replicate 4 0xCA
  return $ judge'
    ( sizeProblems #{size SDL_AtomicInt} #{alignment SDL_AtomicInt}
        (sizeOf (undefined :: SDLAtomicInt)) (alignment (undefined :: SDLAtomicInt))
    ++ sizeProblems #{size SDL_AtomicU32} #{alignment SDL_AtomicU32}
        (sizeOf (undefined :: SDLAtomicU32)) (alignment (undefined :: SDLAtomicU32))
    ++ [ "the int reads back as " ++ show back | back /= SDLAtomicInt 0x11223344 ]
    ++ [ "the U32 reads back as " ++ show backU | backU /= SDLAtomicU32 0x55667788 ]
    ++ [ "C reads " ++ show (cInt, cU32) | cInt /= 0x11223344 || cU32 /= 0x55667788 ]
    ++ [ "the bytes around and between are " ++ show bytes | bytes /= wanted ] )

-- | The atomic functions take a pointer to the storage; with hands them one.
atomicOperations :: IO Outcome
atomicOperations = with (SDLAtomicInt 5) $ \p -> with (SDLAtomicU32 7) $ \u -> do
  added <- sdlAddAtomicInt p 10
  swapped <- sdlCompareAndSwapAtomicInt p 15 20
  stale <- sdlCompareAndSwapAtomicInt p 15 30
  final <- sdlGetAtomicInt p
  _ <- sdlSetAtomicU32 u 9
  u' <- sdlCompareAndSwapAtomicU32 u 9 11
  finalU <- sdlGetAtomicU32 u
  return $ judge'
    -- sdlAddAtomicInt returns the value before the add
    ([ "sdlAddAtomicInt returned " ++ show added | added /= 5 ]
     ++ [ "the swap against 15 did not happen" | swapped == 0 ]
     ++ [ "a swap against a stale value went through" | stale /= 0 ]
     ++ [ "the value ends as " ++ show final | final /= 20 ]
     ++ [ "the U32 swap against 9 did not happen" | u' == 0 ]
     ++ [ "the U32 ends as " ++ show finalU | finalU /= 11 ])

-- | An ID is an SDLAtomicInt cell that SDL fills in; two cells are two slots.
tlsIndependent :: IO Outcome
tlsIndependent = do
  first <- new (SDLAtomicInt 0)
  second <- new (SDLAtomicInt 0)
  x <- new (0 :: CInt)
  y <- new (1 :: CInt)
  setFirst <- sdlSetTLS first (castPtr x) Nothing
  secondBefore <- sdlGetTLS second
  setSecond <- sdlSetTLS second (castPtr y) Nothing
  getFirst <- sdlGetTLS first
  getSecond <- sdlGetTLS second
  sdlCleanupTLS
  mapM_ Alloc.free [first, second]
  Alloc.free x
  Alloc.free y
  return $ judge'
    ([ "SDL_SetTLS refused the first ID" | not setFirst ]
     ++ [ "the second ID already held the first value" | secondBefore /= nullPtr ]
     ++ [ "SDL_SetTLS refused the second ID" | not setSecond ]
     ++ [ "the IDs do not keep their own values: " ++ show [getFirst, getSecond]
        | getFirst /= castPtr x || getSecond /= castPtr y ])

------------------------------------------------------------------------
-- SDL 3.4 window queries

-- | SDL 3.4 changed three window queries from writing through a pointer to returning the
-- value, and widened the flags to 64 bits. The window functions bound to the C helpers that
-- were never written are called here too: before they were linked straight to SDL, nothing
-- that used them could be built.
windowQueries :: IO Outcome
windowQueries = judge' <$> withDummyVideo (do
  created <- sdlCreateWindow "sdl3-hs" 8 8 [SDL_WINDOW_HIDDEN, SDL_WINDOW_RESIZABLE]
  case created of
    Nothing -> (: []) . ("SDL_CreateWindow failed: " ++) <$> sdlGetError
    Just window -> do
      flags <- sdlGetWindowFlagsEx window
      opacity <- sdlGetWindowOpacity window
      opacitySet <- sdlSetWindowOpacity window 0.5
      opacityAfter <- sdlGetWindowOpacity window
      stateBefore <- sdlGetWindowProgressState window
      valueBefore <- sdlGetWindowProgressValue window
      _ <- sdlSetWindowProgressState window 3
      stateAfter <- sdlGetWindowProgressState window
      _ <- sdlSetWindowProgressValue window 0.25
      valueAfter <- sdlGetWindowProgressValue window
      grabbed <- sdlGetGrabbedWindow
      currentGL <- sdlGLGetCurrentWindow
      mouseRect <- sdlGetWindowMouseRect window
      sdlDestroyWindow window
      return $
        [ "flags are " ++ show flags ++ ", without HIDDEN and RESIZABLE"
          | flags .&. SDL_WINDOW_HIDDEN == 0 || flags .&. SDL_WINDOW_RESIZABLE == 0 ]
        ++ [ "sizeOf SDLWindowFlags is " ++ show (sizeOf (undefined :: SDLWindowFlags)) ++ ", C says " ++ show ((#size SDL_WindowFlags) :: Int)
           | sizeOf (undefined :: SDLWindowFlags) /= #size SDL_WindowFlags ]
        ++ [ "opacity is " ++ show opacity | opacity /= 1.0 ]
        ++ [ "SDL_SetWindowOpacity succeeded but the window reads " ++ show opacityAfter
           | opacitySet && Prelude.abs (opacityAfter - 0.5) > 1e-6 ]
        ++ [ "progress state is " ++ show stateBefore | stateBefore /= 0 ]
        ++ [ "progress value is " ++ show valueBefore | valueBefore < 0 || valueBefore > 1 ]
        ++ [ "progress state reads " ++ show stateAfter ++ ", set 3" | stateAfter /= 3 ]
        ++ [ "progress value reads " ++ show valueAfter ++ ", set 0.25" | Prelude.abs (valueAfter - 0.25) > 1e-6 ]
        ++ [ "a window is grabbed: " ++ show grabbed | grabbed /= Nothing ]
        ++ [ "a window has a GL context: " ++ show currentGL | currentGL /= Nothing ]
        ++ [ "a window has a mouse rect: " ++ show mouseRect | mouseRect /= Nothing ])

------------------------------------------------------------------------
-- Events

-- An event as SDL fills it, by field name. One sample per record the binding decodes, plus
-- the ones that tell neighbours apart: a key up, a mouse button up, a gamepad button up, a
-- flipped wheel, and the window event that lies beyond SDL_EVENT_WINDOW_DESTROYED. The last
-- seven are text input: four bytes of UTF-8, a byte that starts nothing, a sequence cut
-- short, a sequence broken off, a continuation byte on its own, and no text at all.
#def void hsc_fillEvent(int kind, SDL_Event *ev) { \
    SDL_zero(*ev); \
    switch (kind) { \
    case 0: ev->quit.type = SDL_EVENT_QUIT; ev->quit.timestamp = 1001; break; \
    case 1: ev->display.type = SDL_EVENT_DISPLAY_ORIENTATION; ev->display.timestamp = 1002; ev->display.displayID = 3; ev->display.data1 = 90; ev->display.data2 = -1; break; \
    case 2: ev->window.type = SDL_EVENT_WINDOW_RESIZED; ev->window.timestamp = 1003; ev->window.windowID = 5; ev->window.data1 = 1280; ev->window.data2 = 720; break; \
    case 3: ev->window.type = SDL_EVENT_WINDOW_HDR_STATE_CHANGED; ev->window.timestamp = 1004; ev->window.windowID = 5; ev->window.data1 = 1; break; \
    case 4: ev->key.type = SDL_EVENT_KEY_DOWN; ev->key.timestamp = 1005; ev->key.windowID = 5; ev->key.which = 7; ev->key.scancode = 41; ev->key.key = 97; ev->key.mod = 4096; ev->key.raw = 30; ev->key.down = true; ev->key.repeat = false; break; \
    case 5: ev->key.type = SDL_EVENT_KEY_UP; ev->key.timestamp = 1006; ev->key.windowID = 5; ev->key.which = 7; ev->key.scancode = 41; ev->key.key = 97; ev->key.mod = 4096; ev->key.raw = 30; ev->key.down = false; ev->key.repeat = true; break; \
    case 6: ev->text.type = SDL_EVENT_TEXT_INPUT; ev->text.timestamp = 1007; ev->text.windowID = 5; ev->text.text = "gr\xC3\xBC\xC3\x9F" "e"; break; \
    case 7: ev->motion.type = SDL_EVENT_MOUSE_MOTION; ev->motion.timestamp = 1008; ev->motion.windowID = 5; ev->motion.which = 3; ev->motion.state = 1; ev->motion.x = 1.5f; ev->motion.y = 2.5f; ev->motion.xrel = 0.25f; ev->motion.yrel = -0.5f; break; \
    case 8: ev->button.type = SDL_EVENT_MOUSE_BUTTON_DOWN; ev->button.timestamp = 1009; ev->button.windowID = 5; ev->button.which = 3; ev->button.button = 1; ev->button.down = true; ev->button.clicks = 2; ev->button.x = 10.0f; ev->button.y = 20.0f; break; \
    case 9: ev->button.type = SDL_EVENT_MOUSE_BUTTON_UP; ev->button.timestamp = 1010; ev->button.windowID = 5; ev->button.which = 3; ev->button.button = 3; ev->button.down = false; ev->button.clicks = 1; ev->button.x = -1.5f; ev->button.y = 0.0f; break; \
    case 10: ev->wheel.type = SDL_EVENT_MOUSE_WHEEL; ev->wheel.timestamp = 1011; ev->wheel.windowID = 5; ev->wheel.which = 3; ev->wheel.x = 1.5f; ev->wheel.y = -2.5f; ev->wheel.direction = SDL_MOUSEWHEEL_FLIPPED; ev->wheel.mouse_x = 10.0f; ev->wheel.mouse_y = 20.0f; ev->wheel.integer_x = 1; ev->wheel.integer_y = -2; break; \
    case 11: ev->gdevice.type = SDL_EVENT_GAMEPAD_ADDED; ev->gdevice.timestamp = 1012; ev->gdevice.which = 9; break; \
    case 12: ev->gbutton.type = SDL_EVENT_GAMEPAD_BUTTON_DOWN; ev->gbutton.timestamp = 1013; ev->gbutton.which = 9; ev->gbutton.button = SDL_GAMEPAD_BUTTON_SOUTH; ev->gbutton.down = true; break; \
    case 13: ev->gbutton.type = SDL_EVENT_GAMEPAD_BUTTON_UP; ev->gbutton.timestamp = 1014; ev->gbutton.which = 9; ev->gbutton.button = SDL_GAMEPAD_BUTTON_EAST; ev->gbutton.down = false; break; \
    case 14: ev->pinch.type = SDL_EVENT_PINCH_UPDATE; ev->pinch.timestamp = 1015; ev->pinch.scale = 0.5f; ev->pinch.windowID = 5; break; \
    case 15: ev->user.type = SDL_EVENT_USER; ev->user.timestamp = 1016; ev->user.windowID = 5; ev->user.code = 42; ev->user.data1 = (void *)8; ev->user.data2 = (void *)0; break; \
    case 16: ev->common.type = SDL_EVENT_LOCALE_CHANGED; ev->common.timestamp = 1017; break; \
    case 17: ev->text.type = SDL_EVENT_TEXT_INPUT; ev->text.timestamp = 1018; ev->text.windowID = 5; ev->text.text = "a\xF0\x9F\x98\x80"; break; \
    case 18: ev->text.type = SDL_EVENT_TEXT_INPUT; ev->text.timestamp = 1019; ev->text.windowID = 5; ev->text.text = "\xFF" "b"; break; \
    case 19: ev->text.type = SDL_EVENT_TEXT_INPUT; ev->text.timestamp = 1020; ev->text.windowID = 5; ev->text.text = "x\xC3"; break; \
    case 20: ev->common.type = SDL_EVENT_TEXT_INPUT; ev->common.timestamp = 1021; break; \
    case 21: ev->text.type = SDL_EVENT_TEXT_INPUT; ev->text.timestamp = 1022; ev->text.windowID = 5; ev->text.text = "\xC3" "b"; break; \
    case 22: ev->text.type = SDL_EVENT_TEXT_INPUT; ev->text.timestamp = 1023; ev->text.windowID = 5; ev->text.text = "\x80"; break; \
    } \
}

-- hsc2hs cannot tell the type of the SDL_Event pointer, so the import is written out.
foreign import ccall unsafe "hsc_fillEvent" hsc_fillEvent :: CInt -> Ptr SDLEvent -> IO ()

-- The samples, in the order of the cases above.
eventSamples :: [(Int, SDLEvent)]
eventSamples =
  zip [0 ..]
    [ SDLEventQuit (SDLQuitEvent SDL_EVENT_QUIT 1001)
    , SDLEventDisplay (SDLDisplayEvent SDL_EVENT_DISPLAY_ORIENTATION 1002 3 90 (-1))
    , SDLEventWindow (SDLWindowEvent SDL_EVENT_WINDOW_RESIZED 1003 5 1280 720)
    , SDLEventWindow (SDLWindowEvent SDL_EVENT_WINDOW_HDR_STATE_CHANGED 1004 5 1 0)
    , SDLEventKeyboard (SDLKeyboardEvent SDL_EVENT_KEY_DOWN 1005 5 7 41 97 4096 30 True False)
    , SDLEventKeyboard (SDLKeyboardEvent SDL_EVENT_KEY_UP 1006 5 7 41 97 4096 30 False True)
    , SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 1007 5 "grüße")
    , SDLEventMouseMotion (SDLMouseMotionEvent SDL_EVENT_MOUSE_MOTION 1008 5 3 1 1.5 2.5 0.25 (-0.5))
    , SDLEventMouseButton (SDLMouseButtonEvent SDL_EVENT_MOUSE_BUTTON_DOWN 1009 5 3 1 True 2 10 20)
    , SDLEventMouseButton (SDLMouseButtonEvent SDL_EVENT_MOUSE_BUTTON_UP 1010 5 3 3 False 1 (-1.5) 0)
    , SDLEventMouseWheel (SDLMouseWheelEvent SDL_EVENT_MOUSE_WHEEL 1011 5 3 1.5 (-2.5) SDL_MOUSEWHEEL_FLIPPED 10 20 1 (-2))
    , SDLEventGamepadDevice (SDLGamepadDeviceEvent SDL_EVENT_GAMEPAD_ADDED 1012 (SDLJoystickID 9))
    , SDLEventGamepadButton (SDLGamepadButtonEvent SDL_EVENT_GAMEPAD_BUTTON_DOWN 1013 (SDLJoystickID 9) SDL_GAMEPAD_BUTTON_SOUTH True)
    , SDLEventGamepadButton (SDLGamepadButtonEvent SDL_EVENT_GAMEPAD_BUTTON_UP 1014 (SDLJoystickID 9) SDL_GAMEPAD_BUTTON_EAST False)
    , SDLEventPinch (SDLPinchFingerEvent SDL_EVENT_PINCH_UPDATE 1015 0.5 5)
    , SDLEventUser (SDLUserEvent SDL_EVENT_USER 1016 5 42 (nullPtr `plusPtr` 8) nullPtr)
    , SDLEventCommon (SDLCommonEvent SDL_EVENT_LOCALE_CHANGED 1017)
    , SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 1018 5 "a\128512")
    , SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 1019 5 ("\xFFFD" ++ "b"))
    , SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 1020 5 "x\xFFFD")
    , SDLEventCommon (SDLCommonEvent SDL_EVENT_TEXT_INPUT 1021)
    , SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 1022 5 ("\xFFFD" ++ "b"))
    , SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 1023 5 "\xFFFD")
    ]

eventType :: SDLEvent -> SDLEventType
eventType event = case event of
  SDLEventCommon e -> sdlCommonType e
  SDLEventDisplay e -> sdlDisplayType e
  SDLEventWindow e -> sdlWindowType e
  SDLEventKeyboard e -> sdlKeyboardType e
  SDLEventTextInput e -> sdlTextInputType e
  SDLEventMouseMotion e -> sdlMouseMotionType e
  SDLEventMouseButton e -> sdlMouseButtonType e
  SDLEventMouseWheel e -> sdlMouseWheelType e
  SDLEventGamepadDevice e -> sdlGamepadDeviceType e
  SDLEventGamepadButton e -> sdlGamepadButtonType e
  SDLEventQuit e -> sdlQuitType e
  SDLEventUser e -> sdlUserType e
  SDLEventPinch e -> sdlPinchType e

-- | The events subsystem, for the duration of an action.
withEvents :: IO Outcome -> IO Outcome
withEvents action = do
  ok <- sdlInitSubSystem [SDL_INIT_EVENTS]
  if not ok
    then Fail . ("SDL_InitSubSystem(SDL_INIT_EVENTS) failed: " ++) <$> sdlGetError
    else do
      outcome <- action
      sdlQuitSubSystem [SDL_INIT_EVENTS]
      return outcome

queued :: IO Int
queued = fromIntegral <$> sdlPeepEventsRaw nullPtr 0 SDL_PEEKEVENT 0 maxBound

-- | Polls until an event of the given type comes out. The sentinel of an earlier poll cycle
-- sits in front of it and answers Nothing once.
pollEventType :: SDLEventType -> IO (Maybe SDLEvent)
pollEventType wanted = go (200 :: Int)
  where
    go n
      | n <= 0 = return Nothing
      | otherwise = do
          polled <- sdlPollEvent
          case polled of
            Nothing -> go (n - 1)
            Just event | eventType event == wanted -> return (Just event)
                       | otherwise -> go (n - 1)

-- | Every field offset was a number typed by hand, and display events fell through to
-- SDLEventCommon. Now C writes the event, and peek has to see the same values.
eventDecoding :: IO Outcome
eventDecoding = judge' . concat <$> mapM readsBack eventSamples
  where
    readsBack (kind, event) = allocaBytes #{size SDL_Event} $ \(p :: Ptr SDLEvent) -> do
      hsc_fillEvent (fromIntegral kind) p
      readBack <- peek p
      return [ "sample " ++ show kind ++ " reads back as " ++ show readBack | readBack /= event ]

-- | The Storable instance had no poke, so sdlPushEvent threw for every event. Poke now zeroes
-- the event and writes what C writes: over memory that held 0xAB, the bytes have to be the same.
-- The text of a text input event is memory SDL owns, so that one is refused.
eventPoking :: IO Outcome
eventPoking = do
  written <- mapM sameBytes eventSamples
  refused <- try (with (SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 1 2 "x")) (\_ -> return ()))
  return $ judge'
    (concat written ++ either (const []) (const ["poking SDLEventTextInput did not fail"]) (refused :: Either SomeException ()))
  where
    sameBytes (kind, event) = case event of
      SDLEventTextInput _ -> return []
      _ -> allocaBytes #{size SDL_Event} $ \(p :: Ptr SDLEvent) -> do
             fillBytes p 0xAB #{size SDL_Event}
             poke p event
             haskell <- peekArray #{size SDL_Event} (castPtr p)
             fillBytes p 0xAB #{size SDL_Event}
             hsc_fillEvent (fromIntegral kind) p
             fromC <- peekArray #{size SDL_Event} (castPtr p)
             return [ "sample " ++ show kind ++ ": Haskell wrote " ++ show (haskell :: [Word8]) ++ ", C writes " ++ show fromC
                    | haskell /= fromC ]

-- | sdlPeepEvents took the events to add and returned how many it fetched: fetching meant
-- handing SDL an empty buffer to fill. The text of a text input event belongs to SDL, so no
-- text input event goes onto the queue through the binding.
eventQueue :: IO Outcome
eventQueue = withEvents $ do
  userType <- sdlRegisterEvents 1
  let a = SDLEventUser (SDLUserEvent userType 2001 0 1 nullPtr nullPtr)
      b = SDLEventQuit (SDLQuitEvent SDL_EVENT_QUIT 2002)
      c = SDLEventMouseWheel (SDLMouseWheelEvent SDL_EVENT_MOUSE_WHEEL 2003 5 0 0 3 SDL_MOUSEWHEEL_NORMAL 0 0 0 3)
      text = SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 2004 5 "x")
      noText = SDLEventCommon (SDLCommonEvent SDL_EVENT_TEXT_INPUT 2005)
  before <- queued
  pushed <- sdlPushEvent a
  polled <- pollEventType userType
  added <- sdlAddEvents [a, b, c]
  n1 <- queued
  none <- sdlPeepEvents 0 0 maxBound
  n1' <- queued
  peeked <- sdlPeepEvents 2 0 maxBound
  n2 <- queued
  fetched <- sdlGetEvents 4096 0 maxBound
  n3 <- queued
  _ <- sdlAddEvents [a, b]
  users <- sdlGetEvents 64 userType SDL_EVENT_LAST
  rest <- sdlGetEvents 64 0 maxBound
  refusedAdd <- try (sdlAddEvents [text, a]) :: IO (Either SomeException Int)
  n4 <- queued
  addedEmpty <- sdlAddEvents []
  pushedNoText <- sdlPushEvent noText
  polledNoText <- pollEventType SDL_EVENT_TEXT_INPUT
  -- More events than one fetch buffer holds: the events come out in order, whole.
  let many = [ SDLEventUser (SDLUserEvent userType (fromIntegral i) 0 (fromIntegral i) nullPtr nullPtr)
             | i <- [1 .. 600 :: Int] ]
  addedMany <- sdlAddEvents many
  peekedMany <- sdlPeepEvents 600 0 maxBound
  n5 <- queued
  takenMany <- sdlGetEvents maxBound 0 maxBound
  n6 <- queued
  _ <- sdlAddEvents many
  first <- sdlGetEvents 300 0 maxBound
  second <- sdlGetEvents 300 0 maxBound
  n7 <- queued
  return $ judge'
    ([ "sdlRegisterEvents gave no event type" | userType == 0 ]
     ++ [ "events wait in the queue before the check: " ++ show before | before /= 0 ]
     ++ [ "sdlPushEvent returned " ++ show pushed | not pushed ]
     ++ [ "the pushed event polls as " ++ show polled | polled /= Just a ]
     ++ [ "sdlAddEvents of three returned " ++ show added | added /= 3 ]
     ++ [ "the queue holds " ++ show n1 ++ " after adding three" | n1 /= 3 ]
     ++ [ "sdlPeepEvents 0 gives " ++ show none | none /= ([] :: [SDLEvent]) ]
     ++ [ "the queue holds " ++ show n1' ++ " after sdlPeepEvents 0" | n1' /= 3 ]
     ++ [ "sdlPeepEvents 2 gives " ++ show peeked | peeked /= [a, b] ]
     ++ [ "the queue holds " ++ show n2 ++ " after sdlPeepEvents, which removes nothing" | n2 /= 3 ]
     ++ [ "sdlGetEvents 4096 gives " ++ show fetched | fetched /= [a, b, c] ]
     ++ [ "the queue holds " ++ show n3 ++ " after sdlGetEvents" | n3 /= 0 ]
     ++ [ "sdlGetEvents of the user events only gives " ++ show users | users /= [a] ]
     ++ [ "what is left of the queue is " ++ show rest | rest /= [b] ]
     ++ [ "sdlAddEvents with a text input event did not fail" | isRight refusedAdd ]
     ++ [ "the queue holds " ++ show n4 ++ " after the refused sdlAddEvents" | n4 /= 0 ]
     ++ [ "sdlAddEvents [] returned " ++ show addedEmpty | addedEmpty /= 0 ]
     ++ [ "sdlPushEvent of a text input event without text returned " ++ show pushedNoText | not pushedNoText ]
     ++ [ "a text input event without text polls as " ++ show polledNoText
        | polledNoText /= Just noText ]
     ++ [ "sdlAddEvents of 600 returned " ++ show addedMany | addedMany /= 600 ]
     ++ [ "sdlPeekEvents 600 returned " ++ show (length peekedMany) ++ " events"
        | peekedMany /= many ]
     ++ [ "the queue holds " ++ show n5 ++ " after peeking at 600" | n5 /= 600 ]
     ++ [ "sdlGetEvents maxBound returned " ++ show (length takenMany) ++ " of 600 events, in order"
        | takenMany /= many ]
     ++ [ "the queue holds " ++ show n6 ++ " after taking all of them" | n6 /= 0 ]
     ++ [ "sdlGetEvents 300 returned " ++ show (length first) ++ " events" | first /= take 300 many ]
     ++ [ "the second sdlGetEvents 300 returned " ++ show (length second) ++ " events" | second /= drop 300 many ]
     ++ [ "the queue holds " ++ show n7 ++ " after two takes of 300" | n7 /= 0 ])
  where
    isRight = either (const False) (const True)

-- | SDL_GetWindowFromEvent had the event written out again to ask for its window. It now reads
-- the window ID off the event, which works for an event that cannot be poked.
eventWindow :: IO Outcome
eventWindow = judge' <$> withDummyVideo (do
  created <- sdlCreateWindow "sdl3-hs" 8 8 [SDL_WINDOW_HIDDEN]
  case created of
    Nothing -> (: []) . ("SDL_CreateWindow failed: " ++) <$> sdlGetError
    Just window -> do
      windowID <- sdlGetWindowID window
      let keyboard = SDLEventKeyboard (SDLKeyboardEvent SDL_EVENT_KEY_DOWN 0 windowID 0 0 0 0 0 False False)
          text = SDLEventTextInput (SDLTextInputEvent SDL_EVENT_TEXT_INPUT 0 windowID "x")
          wheel = SDLEventMouseWheel (SDLMouseWheelEvent SDL_EVENT_MOUSE_WHEEL 0 windowID 0 0 0 SDL_MOUSEWHEEL_NORMAL 0 0 0 0)
          user = SDLEventUser (SDLUserEvent SDL_EVENT_USER 0 windowID 0 nullPtr nullPtr)
          quit = SDLEventQuit (SDLQuitEvent SDL_EVENT_QUIT 0)
          gamepad = SDLEventGamepadButton (SDLGamepadButtonEvent SDL_EVENT_GAMEPAD_BUTTON_DOWN 0 (SDLJoystickID 9) SDL_GAMEPAD_BUTTON_SOUTH True)
          asks expected event = (\found -> (found, expected)) <$> sdlGetWindowFromEvent event
      found <- sequence [asks (Just window) keyboard, asks (Just window) text, asks (Just window) wheel, asks (Just window) user,
                         asks Nothing quit, asks Nothing gamepad]
      raw <- with (SDLEventWindow (SDLWindowEvent SDL_EVENT_WINDOW_RESIZED 0 windowID 0 0)) $ \p ->
              SDLWindow <$> sdlGetWindowFromEventRaw p
      sdlDestroyWindow window
      return $
        [ "an event reads as " ++ show got ++ ", expected " ++ show wanted | (got, wanted) <- found, got /= wanted ]
        ++ [ "sdlGetWindowFromEventRaw gives " ++ show raw | raw /= window ]
        ++ [ "sdlEventWindowID gives " ++ show wid | wid <- [sdlEventWindowID keyboard], wid /= Just windowID ]
        ++ [ "sdlEventWindowID gives " ++ show wid | wid <- map sdlEventWindowID [quit, gamepad], wid /= Nothing ])

