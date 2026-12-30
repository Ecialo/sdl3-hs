# Revision history for sdl3

## Unreleased

* The GPU examples share one app skeleton. `GPUCommon` has `GPUApp`, a record with the four
  hooks an example fills in (`appCreate`, `appRender`, `appHandleEvent`, `appRelease`), and
  `runGPUApp`, which opens the window, pumps the events, keeps the frame clock and brackets the
  resources. `withCommandBuffer`, `withSwapchainTexture`, `withRenderPass`, `withComputePass` and
  `withCopyPass` bracket the objects one frame is made of, and `clearColorTarget` is the usual
  swapchain target. Each of the 32 examples used to carry its own copy of all that, and the copies
  had drifted: the time step was seconds in one copy and milliseconds in the next, two examples
  logged every frame, two ignored a failed submit, one never submitted a command buffer it could
  not get a swapchain texture for, and a resource failure ended the process with the exit code 0
  and the message "Application finished successfully". Now a failed example exits with 1.
* `loadShader` no longer prints the working directory to stdout; it did once per shader.
* `printSubsystem` is in the new module `ExampleCommon` instead of fourteen copies, two of which
  were never called.
* The compute uniforms example advances its uniform by the frame's elapsed time; it added a fixed
  amount per frame and so animated faster on a faster display.
* Callbacks handed to SDL are released again. The functions that register one
  return an `SDLCallback` handle (`sdlAddTimer`, `sdlAddTimerNS`,
  `sdlAddEventWatch`, `sdlAddHintCallback`, `sdlSetEventFilter`), the removal
  functions take it (`sdlRemoveTimer`, `sdlRemoveEventWatch`,
  `sdlRemoveHintCallback`), and every setter that replaces a callback releases
  the previous one. Before, each registration leaked the adapter and the two
  removal functions did nothing, because SDL compares function pointers.
* An exception escaping from a callback is logged and swallowed instead of
  aborting the process.
* `sdlAddHintCallback` passes unset hint values as `Nothing`.
* File dialogs take the callback and the filter list as Haskell values and keep
  the filters alive until the callback has run; `newDialogFilters` and
  `freeDialogFilters` serve `sdlShowFileDialogWithProperties`.
* `sdlSetiOSAnimationCallback` takes `Maybe (callback, param)` and releases the
  callback it replaces. `sdlClearClipboardData` returns a `Bool` and releases the
  callbacks set by `sdlSetClipboardData`.
* `SDL_PutAudioStreamDataNoCopy` is a `safe` import: SDL calls the completion
  callback itself for a zero-length buffer, which deadlocked on one capability.
* `SDL_Quit` and `SDL_QuitSubSystem` are `safe` imports, and `sdlQuit` first waits
  for the callbacks of removed timers to be freed: SDL joins its timer thread on
  quit, and that thread cannot enter Haskell while the quitting thread holds the
  capability.
* `sdlFlushRetiredTimers` waits for the callbacks of removed timers to be freed.
* `sdlSetAudioStreamGetCallback`, `sdlSetAudioStreamPutCallback` and
  `sdlPutAudioStreamDataNoCopy` are exported.
* New module `SDL3.Callback` and test suite `callback-lifecycle`.
* New test suite `ffi-signatures`. It casts every `foreign import ccall` in `src/` to
  its Haskell signature in front of the C compiler, reads the real prototype back from
  clang and compares the two position by position: pointer, integer width, float, bool,
  arity, structs passed by value. It needs clang and the SDL headers, not the library.
  The mismatches it finds are listed in `test/ffi-signatures-known.txt` with their
  reasons; an unlisted one fails the test.
* The five `withGPU*` helpers zero the struct before writing it. `allocaBytes` hands out
  the memory of an earlier call, and `code_size` went in as 4 bytes of an 8-byte `size_t`,
  so SDL received the shader size with whatever was in the upper half.
  `withGPUShaderCreateInfo`, `withGPUGraphicsPipelineCreateInfo` and
  `withGPUComputePipelineCreateInfo` are exported, together with the two helpers they
  build on.
* `shaderCodeSize`, `codeSize` and the size `sdlLoadFile` returns are `CSize`, the width of
  `size_t`.
* New test suite `struct-marshalling`.
* `Storable SDLEvent` has a `poke`. `sdlPushEvent`, `sdlGetWindowFromEvent` and
  `sdlPeepEvents` threw for every event. The field offsets come from the header through
  hsc2hs instead of being typed numbers, display events decode, and the window events run to
  `SDL_EVENT_WINDOW_HDR_STATE_CHANGED`. `SDLEventTextInput` is read only: its text is memory
  SDL owns, so `poke` refuses it.
* `sdlPeepEvents` looks at the events in the queue and `sdlGetEvents` takes them out:
  `Int -> Word32 -> Word32 -> IO [SDLEvent]` each. `sdlPeepEvents` took the events to add and
  returned how many it fetched, so fetching meant handing SDL the zero-byte buffer of an empty
  list to fill. `sdlAddEvents` adds a list of events.
* The text of a text input event is decoded as UTF-8, the way SDL writes it, whatever the
  locale is; it went by the locale. A text input event without text, which a pushed
  `SDLEventCommon` can produce, reads as the common event instead of crashing.
* `SDLMouseWheelEvent` has `sdlMouseWheelDirection`, `sdlMouseWheelIntegerX` and
  `sdlMouseWheelIntegerY`.
* `sdlGetWindowFromEvent` reads the window ID off the event instead of writing the event out
  again; `sdlEventWindowID` and `sdlGetWindowFromEventRaw` are exported.
* 26 more event types have pattern synonyms, `SDL_EVENT_JOYSTICK_HAT_MOTION`,
  `SDL_EVENT_AUDIO_DEVICE_ADDED` and `SDL_EVENT_RENDER_DEVICE_LOST` among them, and so do
  `SDL_EVENT_DISPLAY_FIRST`, `SDL_EVENT_DISPLAY_LAST`, `SDL_EVENT_WINDOW_FIRST` and
  `SDL_EVENT_WINDOW_LAST`.
* The `struct-marshalling` suite checks events: C fills an event by field name and `peek` has
  to see the same values, `poke` has to write the same bytes over dirty memory, and events go
  through the queue and back. A check that throws is reported as its failure instead of ending
  the run.
* SDL passes `SDL_GUID` and `SDL_FColor` by value, which the FFI cannot do, and the bindings
  passed a pointer in their place. Six C helpers in `cbits/helpers.c` take the 16 bytes or
  the color through a pointer, and the bindings use them:
  `sdlGetJoystickGUID` and `sdlGetJoystickGUIDForID` return an `SDLGUID` instead of the
  pointer SDL never returned, `sdlGetGamepadGUIDForID` takes an `SDLJoystickID` and returns
  an `SDLGUID`, `sdlGetJoystickGUIDInfo` takes an `SDLGUID`, and
  `sdlGetGamepadMappingForGUID` frees the mapping it returns with `SDL_free`.
  `sdlSetGPUBlendConstants` keeps its signature.
* The `Storable` instances of the five haptic effects that carry a direction (`SDLHapticConstant`,
  `SDLHapticPeriodic`, `SDLHapticCondition`, `SDLHapticRamp`, `SDLHapticCustom`) read and write
  the `direction` field at its own offset. They used it as offset 0, so writing an effect
  replaced its type with the direction's type, and reading one returned garbage.
* The numbers in `SDLGamepadBindingInput` and `SDLGamepadBindingOutput` are `CInt`, the width
  of the C fields. They were `Int`, so every one of them was written 8 bytes wide over its
  neighbour and past the end of the 32-byte struct, and reading one gave two fields glued
  together. `SDLGamepadBindingInput(..)` and `SDLGamepadBindingOutput(..)` are exported, so
  a binding can be matched.
* `SDLSurface` has a `surfaceReserved :: Ptr ()` field, the last field of the C struct, and
  its `Int` fields are written 4 bytes wide, as C ints.
* `SDLDisplayMode` has the three fields the instance used to leave unwritten:
  `sdlDmRefreshRateNumerator`, `sdlDmRefreshRateDenominator :: Int` and `sdlDmInternal ::
  Ptr ()`.
* `sdlRectsEqualFloat` compares within `SDL_FLT_EPSILON`. The constant came through as 0, so
  the rectangles were compared exactly.
* `sdlDrawGPUIndexedPrimitives` takes the vertex offset as `Int32`: it is added to each index
  and may be negative.
* `SDLAtomicInt` and `SDLAtomicU32` are 4-byte values, `SDLAtomicInt { sdlAtomicIntValue ::
  CInt }` and `SDLAtomicU32 { sdlAtomicU32Value :: Word32 }`, with `Storable` instances that
  read and write those 4 bytes. They used to hold a pointer while `sizeOf` said 4, so every
  `peek` and `poke` reached 4 bytes past the value. Allocate one with
  `new (SDLAtomicInt 0)` or `with`.
* `sdlGetTLS` and `sdlSetTLS` take a `Ptr SDLTLSID`, the cell that SDL fills in; it has to
  outlive the threads that use it. `SDLTLSID` is `SDLAtomicInt`.
* Follows the SDL 3.4 prototypes, and requires SDL 3.4 (`sdl3 >=3.4.0`; the README already
  targeted the 3.4.0 headers). `sdlGetWindowOpacity` and `sdlGetWindowProgressValue` return
  a `Float` and `sdlGetWindowProgressState` a `CInt`: the three used the 3.2 form of writing
  through a pointer. They and the matching setters are exported. `SDLWindowFlags` wraps a
  `Word64`, the width `SDL_CreateWindow` reads; it was a `CUInt`.
* `sdlGetWindowSurface`, `sdlUpdateWindowSurfaceRects`, `sdlGetGrabbedWindow`,
  `sdlSetWindowMouseRect`, `sdlGetWindowMouseRect`, `sdlSetWindowHitTest` and
  `sdlGLGetCurrentWindow` call the SDL functions and are exported. They were bound to C
  helpers that were never written, and were not exported, so nothing could use them.
* `sdlSetErrorV` is removed: it takes a `va_list`, which the FFI cannot pass.
* `sdlSetAudioIterationCallbacks` is removed: `SDL_SetAudioIterationCallbacks` is in neither
  the SDL 3.4 headers nor the library.
* `include/helpers.h` declares the barrier wrappers and `hs_stbi_loadf_wrapper`, so the
  signature test covers them too. Every import matches its prototype now;
  `test/ffi-signatures-known.txt` is empty.

## 0.1.0.0 -- YYYY-mm-dd

* First version. Released on an unsuspecting world.
