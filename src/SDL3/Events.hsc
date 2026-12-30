{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -fno-warn-missing-pattern-synonym-signatures #-}

{-|
Module      : SDL.Events
Description : SDL event queue management
Copyright   : (c) Kyle Lukaszek 2025
License     : BSD3

SDL event queue management functions. This module provides functionality for
handling the SDL event queue, including polling events, pushing custom events,
and managing event filters.

For more details, refer to the official SDL3 documentation:
https://wiki.libsdl.org/SDL3/CategoryEvents

Basic usage:
- Poll events with 'sdlPollEvent'
- Wait for events with 'sdlWaitEvent' or 'sdlWaitEventTimeout'
- Push custom events with 'sdlPushEvent'
- Manage event filters with 'sdlSetEventFilter' and 'sdlAddEventWatch'
-}

module SDL3.Events
  ( -- * Types
    SDLEventType
  , SDLEventAction
  , pattern SDL_ADDEVENT
  , pattern SDL_PEEKEVENT
  , pattern SDL_GETEVENT
  , pattern SDL_EVENT_FIRST
  , pattern SDL_EVENT_QUIT
  , pattern SDL_EVENT_TERMINATING
  , pattern SDL_EVENT_LOW_MEMORY
  , pattern SDL_EVENT_WILL_ENTER_BACKGROUND
  , pattern SDL_EVENT_DID_ENTER_BACKGROUND
  , pattern SDL_EVENT_WILL_ENTER_FOREGROUND
  , pattern SDL_EVENT_DID_ENTER_FOREGROUND
  , pattern SDL_EVENT_LOCALE_CHANGED
  , pattern SDL_EVENT_SYSTEM_THEME_CHANGED
  , pattern SDL_EVENT_DISPLAY_ORIENTATION
  , pattern SDL_EVENT_DISPLAY_ADDED
  , pattern SDL_EVENT_DISPLAY_REMOVED
  , pattern SDL_EVENT_DISPLAY_MOVED
  , pattern SDL_EVENT_DISPLAY_DESKTOP_MODE_CHANGED
  , pattern SDL_EVENT_DISPLAY_CURRENT_MODE_CHANGED
  , pattern SDL_EVENT_DISPLAY_CONTENT_SCALE_CHANGED
  , pattern SDL_EVENT_DISPLAY_USABLE_BOUNDS_CHANGED
  , pattern SDL_EVENT_DISPLAY_FIRST
  , pattern SDL_EVENT_DISPLAY_LAST
  , pattern SDL_EVENT_WINDOW_SHOWN
  , pattern SDL_EVENT_WINDOW_HIDDEN
  , pattern SDL_EVENT_WINDOW_EXPOSED
  , pattern SDL_EVENT_WINDOW_MOVED
  , pattern SDL_EVENT_WINDOW_RESIZED
  , pattern SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED
  , pattern SDL_EVENT_WINDOW_METAL_VIEW_RESIZED
  , pattern SDL_EVENT_WINDOW_MINIMIZED
  , pattern SDL_EVENT_WINDOW_MAXIMIZED
  , pattern SDL_EVENT_WINDOW_RESTORED
  , pattern SDL_EVENT_WINDOW_MOUSE_ENTER
  , pattern SDL_EVENT_WINDOW_MOUSE_LEAVE
  , pattern SDL_EVENT_WINDOW_FOCUS_GAINED
  , pattern SDL_EVENT_WINDOW_FOCUS_LOST
  , pattern SDL_EVENT_WINDOW_CLOSE_REQUESTED
  , pattern SDL_EVENT_WINDOW_HIT_TEST
  , pattern SDL_EVENT_WINDOW_ICCPROF_CHANGED
  , pattern SDL_EVENT_WINDOW_DISPLAY_CHANGED
  , pattern SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED
  , pattern SDL_EVENT_WINDOW_SAFE_AREA_CHANGED
  , pattern SDL_EVENT_WINDOW_OCCLUDED
  , pattern SDL_EVENT_WINDOW_ENTER_FULLSCREEN
  , pattern SDL_EVENT_WINDOW_LEAVE_FULLSCREEN
  , pattern SDL_EVENT_WINDOW_DESTROYED
  , pattern SDL_EVENT_WINDOW_HDR_STATE_CHANGED
  , pattern SDL_EVENT_WINDOW_FIRST
  , pattern SDL_EVENT_WINDOW_LAST
  , pattern SDL_EVENT_KEY_DOWN
  , pattern SDL_EVENT_KEY_UP
  , pattern SDL_EVENT_TEXT_EDITING
  , pattern SDL_EVENT_TEXT_INPUT
  , pattern SDL_EVENT_SCREEN_KEYBOARD_SHOWN
  , pattern SDL_EVENT_SCREEN_KEYBOARD_HIDDEN
  , pattern SDL_EVENT_KEYMAP_CHANGED
  , pattern SDL_EVENT_KEYBOARD_ADDED
  , pattern SDL_EVENT_KEYBOARD_REMOVED
  , pattern SDL_EVENT_TEXT_EDITING_CANDIDATES
  , pattern SDL_EVENT_MOUSE_MOTION
  , pattern SDL_EVENT_MOUSE_BUTTON_DOWN
  , pattern SDL_EVENT_MOUSE_BUTTON_UP
  , pattern SDL_EVENT_MOUSE_WHEEL
  , pattern SDL_EVENT_MOUSE_ADDED
  , pattern SDL_EVENT_MOUSE_REMOVED
  , pattern SDL_EVENT_JOYSTICK_AXIS_MOTION
  , pattern SDL_EVENT_JOYSTICK_BALL_MOTION
  , pattern SDL_EVENT_JOYSTICK_HAT_MOTION
  , pattern SDL_EVENT_JOYSTICK_BUTTON_DOWN
  , pattern SDL_EVENT_JOYSTICK_BUTTON_UP
  , pattern SDL_EVENT_JOYSTICK_ADDED
  , pattern SDL_EVENT_JOYSTICK_REMOVED
  , pattern SDL_EVENT_JOYSTICK_BATTERY_UPDATED
  , pattern SDL_EVENT_JOYSTICK_UPDATE_COMPLETE
  , pattern SDL_EVENT_GAMEPAD_AXIS_MOTION
  , pattern SDL_EVENT_GAMEPAD_BUTTON_DOWN
  , pattern SDL_EVENT_GAMEPAD_BUTTON_UP
  , pattern SDL_EVENT_GAMEPAD_ADDED
  , pattern SDL_EVENT_GAMEPAD_REMOVED
  , pattern SDL_EVENT_GAMEPAD_REMAPPED
  , pattern SDL_EVENT_GAMEPAD_TOUCHPAD_DOWN
  , pattern SDL_EVENT_GAMEPAD_TOUCHPAD_MOTION
  , pattern SDL_EVENT_GAMEPAD_TOUCHPAD_UP
  , pattern SDL_EVENT_FINGER_DOWN
  , pattern SDL_EVENT_FINGER_UP
  , pattern SDL_EVENT_FINGER_MOTION
  , pattern SDL_EVENT_FINGER_CANCELED
  , pattern SDL_EVENT_PINCH_BEGIN
  , pattern SDL_EVENT_PINCH_UPDATE
  , pattern SDL_EVENT_PINCH_END
  , pattern SDL_EVENT_PEN_PROXIMITY_IN
  , pattern SDL_EVENT_PEN_PROXIMITY_OUT
  , pattern SDL_EVENT_PEN_DOWN
  , pattern SDL_EVENT_PEN_UP
  , pattern SDL_EVENT_PEN_BUTTON_DOWN
  , pattern SDL_EVENT_PEN_BUTTON_UP
  , pattern SDL_EVENT_PEN_MOTION
  , pattern SDL_EVENT_PEN_AXIS
  , pattern SDL_EVENT_GAMEPAD_SENSOR_UPDATE
  , pattern SDL_EVENT_GAMEPAD_UPDATE_COMPLETE
  , pattern SDL_EVENT_GAMEPAD_STEAM_HANDLE_UPDATED
  , pattern SDL_EVENT_CLIPBOARD_UPDATE
  , pattern SDL_EVENT_DROP_FILE
  , pattern SDL_EVENT_DROP_TEXT
  , pattern SDL_EVENT_DROP_BEGIN
  , pattern SDL_EVENT_DROP_COMPLETE
  , pattern SDL_EVENT_DROP_POSITION
  , pattern SDL_EVENT_AUDIO_DEVICE_ADDED
  , pattern SDL_EVENT_AUDIO_DEVICE_REMOVED
  , pattern SDL_EVENT_AUDIO_DEVICE_FORMAT_CHANGED
  , pattern SDL_EVENT_SENSOR_UPDATE
  , pattern SDL_EVENT_CAMERA_DEVICE_ADDED
  , pattern SDL_EVENT_CAMERA_DEVICE_REMOVED
  , pattern SDL_EVENT_CAMERA_DEVICE_APPROVED
  , pattern SDL_EVENT_CAMERA_DEVICE_DENIED
  , pattern SDL_EVENT_RENDER_TARGETS_RESET
  , pattern SDL_EVENT_RENDER_DEVICE_RESET
  , pattern SDL_EVENT_RENDER_DEVICE_LOST
  , pattern SDL_EVENT_USER
  , pattern SDL_EVENT_LAST
  , SDLEvent(..)
  , SDLCommonEvent(..)
  , SDLDisplayEvent(..)
  , SDLWindowEvent(..)
  , SDLKeyboardEvent(..)
  , SDLTextInputEvent(..)
  , SDLMouseMotionEvent(..)
  , SDLMouseButtonEvent(..)
  , SDLMouseWheelEvent(..)
  , SDLGamepadDeviceEvent(..)
  , SDLGamepadButtonEvent(..)
  , SDLQuitEvent(..)
  , SDLUserEvent(..)
  , SDLPinchFingerEvent(..)
  , SDLEventFilter

    -- * Event Functions
  , sdlPumpEvents
  , sdlPeepEvents
  , sdlGetEvents
  , sdlPeepEventsRaw
  , sdlAddEvents
  , sdlHasEvent
  , sdlHasEvents
  , sdlFlushEvent
  , sdlFlushEvents
  , sdlPollEvent
  , sdlWaitEvent
  , sdlWaitEventTimeout
  , sdlPushEvent
  , sdlSetEventFilter
  , sdlClearEventFilter
  , sdlGetEventFilter
  , sdlAddEventWatch
  , sdlRemoveEventWatch
  , sdlFilterEvents
  , sdlSetEventEnabled
  , sdlEventEnabled
  , sdlRegisterEvents
  , sdlGetWindowFromEvent
  , sdlGetWindowFromEventRaw
  , sdlEventWindowID
  ) where

#include <SDL3/SDL_events.h>

import Foreign (fillBytes, fromBool, toBool, FunPtr, with)
import Foreign.C.Types (CInt(..), CBool(..))
import Foreign.C.String (CString, peekCString)
import Foreign.Ptr (Ptr, nullPtr, nullFunPtr)
import Foreign.Marshal.Alloc (alloca, allocaBytes)
import Foreign.Marshal.Array (allocaArray, peekArray, withArrayLen)
import Foreign.Storable (Storable(..), peek)
import Data.Bits ((.&.), (.|.), shiftL)
import qualified Data.ByteString as BS
import Data.Word
import Data.Int (Int32)
import SDL3.Video (SDLWindow(..), SDLWindowID, sdlGetWindowFromID)
import SDL3.Mouse (SDLMouseButtonFlags, SDLMouseID, SDLMouseWheelDirection (..))
import SDL3.Joystick (SDLJoystickID)
import SDL3.Gamepad (SDLGamepadButton)
import SDL3.Keyboard (SDLKeyboardID)
import SDL3.Scancode (SDLScancode)
import SDL3.Keycode (SDLKeycode, SDLKeymod)
import Control.Exception (bracket)
import System.IO.Unsafe (unsafePerformIO)
import SDL3.Callback (SDLCallback)
import SDL3.Callback.Internal

-- | Event types as defined in SDL_EventType, represented as Word32 values
type SDLEventType = Word32

type SDLEventAction = CInt

-- Pattern synonyms for SDLEventAction
pattern SDL_ADDEVENT = (#const SDL_ADDEVENT) :: SDLEventAction  
pattern SDL_PEEKEVENT = (#const SDL_PEEKEVENT) :: SDLEventAction
pattern SDL_GETEVENT = (#const SDL_GETEVENT) :: SDLEventAction

-- Pattern synonyms for SDLEventType, mapping to C constants
pattern SDL_EVENT_FIRST                   = (#const SDL_EVENT_FIRST) :: SDLEventType
pattern SDL_EVENT_QUIT                    = (#const SDL_EVENT_QUIT) :: SDLEventType
pattern SDL_EVENT_TERMINATING             = (#const SDL_EVENT_TERMINATING) :: SDLEventType
pattern SDL_EVENT_LOW_MEMORY              = (#const SDL_EVENT_LOW_MEMORY) :: SDLEventType
pattern SDL_EVENT_WILL_ENTER_BACKGROUND   = (#const SDL_EVENT_WILL_ENTER_BACKGROUND) :: SDLEventType
pattern SDL_EVENT_DID_ENTER_BACKGROUND    = (#const SDL_EVENT_DID_ENTER_BACKGROUND) :: SDLEventType
pattern SDL_EVENT_WILL_ENTER_FOREGROUND   = (#const SDL_EVENT_WILL_ENTER_FOREGROUND) :: SDLEventType
pattern SDL_EVENT_DID_ENTER_FOREGROUND    = (#const SDL_EVENT_DID_ENTER_FOREGROUND) :: SDLEventType
pattern SDL_EVENT_LOCALE_CHANGED          = (#const SDL_EVENT_LOCALE_CHANGED) :: SDLEventType
pattern SDL_EVENT_SYSTEM_THEME_CHANGED    = (#const SDL_EVENT_SYSTEM_THEME_CHANGED) :: SDLEventType
pattern SDL_EVENT_DISPLAY_ORIENTATION     = (#const SDL_EVENT_DISPLAY_ORIENTATION) :: SDLEventType
pattern SDL_EVENT_DISPLAY_ADDED           = (#const SDL_EVENT_DISPLAY_ADDED) :: SDLEventType
pattern SDL_EVENT_DISPLAY_REMOVED         = (#const SDL_EVENT_DISPLAY_REMOVED) :: SDLEventType
pattern SDL_EVENT_DISPLAY_MOVED           = (#const SDL_EVENT_DISPLAY_MOVED) :: SDLEventType
pattern SDL_EVENT_DISPLAY_DESKTOP_MODE_CHANGED = (#const SDL_EVENT_DISPLAY_DESKTOP_MODE_CHANGED) :: SDLEventType
pattern SDL_EVENT_DISPLAY_CURRENT_MODE_CHANGED = (#const SDL_EVENT_DISPLAY_CURRENT_MODE_CHANGED) :: SDLEventType
pattern SDL_EVENT_DISPLAY_CONTENT_SCALE_CHANGED = (#const SDL_EVENT_DISPLAY_CONTENT_SCALE_CHANGED) :: SDLEventType
pattern SDL_EVENT_DISPLAY_USABLE_BOUNDS_CHANGED = (#const SDL_EVENT_DISPLAY_USABLE_BOUNDS_CHANGED) :: SDLEventType
pattern SDL_EVENT_DISPLAY_FIRST                = (#const SDL_EVENT_DISPLAY_FIRST) :: SDLEventType
pattern SDL_EVENT_DISPLAY_LAST                 = (#const SDL_EVENT_DISPLAY_LAST) :: SDLEventType
pattern SDL_EVENT_WINDOW_SHOWN            = (#const SDL_EVENT_WINDOW_SHOWN) :: SDLEventType
pattern SDL_EVENT_WINDOW_HIDDEN           = (#const SDL_EVENT_WINDOW_HIDDEN) :: SDLEventType
pattern SDL_EVENT_WINDOW_EXPOSED          = (#const SDL_EVENT_WINDOW_EXPOSED) :: SDLEventType
pattern SDL_EVENT_WINDOW_MOVED            = (#const SDL_EVENT_WINDOW_MOVED) :: SDLEventType
pattern SDL_EVENT_WINDOW_RESIZED          = (#const SDL_EVENT_WINDOW_RESIZED) :: SDLEventType
pattern SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED = (#const SDL_EVENT_WINDOW_PIXEL_SIZE_CHANGED) :: SDLEventType
pattern SDL_EVENT_WINDOW_METAL_VIEW_RESIZED = (#const SDL_EVENT_WINDOW_METAL_VIEW_RESIZED) :: SDLEventType
pattern SDL_EVENT_WINDOW_MINIMIZED        = (#const SDL_EVENT_WINDOW_MINIMIZED) :: SDLEventType
pattern SDL_EVENT_WINDOW_MAXIMIZED        = (#const SDL_EVENT_WINDOW_MAXIMIZED) :: SDLEventType
pattern SDL_EVENT_WINDOW_RESTORED         = (#const SDL_EVENT_WINDOW_RESTORED) :: SDLEventType
pattern SDL_EVENT_WINDOW_MOUSE_ENTER      = (#const SDL_EVENT_WINDOW_MOUSE_ENTER) :: SDLEventType
pattern SDL_EVENT_WINDOW_MOUSE_LEAVE      = (#const SDL_EVENT_WINDOW_MOUSE_LEAVE) :: SDLEventType
pattern SDL_EVENT_WINDOW_FOCUS_GAINED     = (#const SDL_EVENT_WINDOW_FOCUS_GAINED) :: SDLEventType
pattern SDL_EVENT_WINDOW_FOCUS_LOST       = (#const SDL_EVENT_WINDOW_FOCUS_LOST) :: SDLEventType
pattern SDL_EVENT_WINDOW_CLOSE_REQUESTED  = (#const SDL_EVENT_WINDOW_CLOSE_REQUESTED) :: SDLEventType
pattern SDL_EVENT_WINDOW_HIT_TEST         = (#const SDL_EVENT_WINDOW_HIT_TEST) :: SDLEventType
pattern SDL_EVENT_WINDOW_ICCPROF_CHANGED  = (#const SDL_EVENT_WINDOW_ICCPROF_CHANGED) :: SDLEventType
pattern SDL_EVENT_WINDOW_DISPLAY_CHANGED  = (#const SDL_EVENT_WINDOW_DISPLAY_CHANGED) :: SDLEventType
pattern SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED = (#const SDL_EVENT_WINDOW_DISPLAY_SCALE_CHANGED) :: SDLEventType
pattern SDL_EVENT_WINDOW_SAFE_AREA_CHANGED  = (#const SDL_EVENT_WINDOW_SAFE_AREA_CHANGED) :: SDLEventType
pattern SDL_EVENT_WINDOW_OCCLUDED          = (#const SDL_EVENT_WINDOW_OCCLUDED) :: SDLEventType
pattern SDL_EVENT_WINDOW_ENTER_FULLSCREEN = (#const SDL_EVENT_WINDOW_ENTER_FULLSCREEN) :: SDLEventType
pattern SDL_EVENT_WINDOW_LEAVE_FULLSCREEN = (#const SDL_EVENT_WINDOW_LEAVE_FULLSCREEN) :: SDLEventType
pattern SDL_EVENT_WINDOW_DESTROYED        = (#const SDL_EVENT_WINDOW_DESTROYED) :: SDLEventType
pattern SDL_EVENT_WINDOW_HDR_STATE_CHANGED = (#const SDL_EVENT_WINDOW_HDR_STATE_CHANGED) :: SDLEventType
pattern SDL_EVENT_WINDOW_FIRST             = (#const SDL_EVENT_WINDOW_FIRST) :: SDLEventType
pattern SDL_EVENT_WINDOW_LAST              = (#const SDL_EVENT_WINDOW_LAST) :: SDLEventType
pattern SDL_EVENT_KEY_DOWN                = (#const SDL_EVENT_KEY_DOWN) :: SDLEventType
pattern SDL_EVENT_KEY_UP                  = (#const SDL_EVENT_KEY_UP) :: SDLEventType
pattern SDL_EVENT_TEXT_EDITING            = (#const SDL_EVENT_TEXT_EDITING) :: SDLEventType
pattern SDL_EVENT_TEXT_INPUT              = (#const SDL_EVENT_TEXT_INPUT) :: SDLEventType
pattern SDL_EVENT_SCREEN_KEYBOARD_SHOWN    = (#const SDL_EVENT_SCREEN_KEYBOARD_SHOWN) :: SDLEventType
pattern SDL_EVENT_SCREEN_KEYBOARD_HIDDEN   = (#const SDL_EVENT_SCREEN_KEYBOARD_HIDDEN) :: SDLEventType
pattern SDL_EVENT_KEYMAP_CHANGED          = (#const SDL_EVENT_KEYMAP_CHANGED) :: SDLEventType
pattern SDL_EVENT_KEYBOARD_ADDED          = (#const SDL_EVENT_KEYBOARD_ADDED) :: SDLEventType
pattern SDL_EVENT_KEYBOARD_REMOVED        = (#const SDL_EVENT_KEYBOARD_REMOVED) :: SDLEventType
pattern SDL_EVENT_TEXT_EDITING_CANDIDATES  = (#const SDL_EVENT_TEXT_EDITING_CANDIDATES) :: SDLEventType
pattern SDL_EVENT_MOUSE_MOTION            = (#const SDL_EVENT_MOUSE_MOTION) :: SDLEventType
pattern SDL_EVENT_MOUSE_BUTTON_DOWN       = (#const SDL_EVENT_MOUSE_BUTTON_DOWN) :: SDLEventType
pattern SDL_EVENT_MOUSE_BUTTON_UP         = (#const SDL_EVENT_MOUSE_BUTTON_UP) :: SDLEventType
pattern SDL_EVENT_MOUSE_WHEEL             = (#const SDL_EVENT_MOUSE_WHEEL) :: SDLEventType
pattern SDL_EVENT_MOUSE_ADDED             = (#const SDL_EVENT_MOUSE_ADDED) :: SDLEventType
pattern SDL_EVENT_MOUSE_REMOVED           = (#const SDL_EVENT_MOUSE_REMOVED) :: SDLEventType
pattern SDL_EVENT_FINGER_DOWN             = (#const SDL_EVENT_FINGER_DOWN) :: SDLEventType
pattern SDL_EVENT_FINGER_UP               = (#const SDL_EVENT_FINGER_UP) :: SDLEventType
pattern SDL_EVENT_FINGER_MOTION           = (#const SDL_EVENT_FINGER_MOTION) :: SDLEventType
pattern SDL_EVENT_FINGER_CANCELED         = (#const SDL_EVENT_FINGER_CANCELED) :: SDLEventType
pattern SDL_EVENT_PINCH_BEGIN             = (#const SDL_EVENT_PINCH_BEGIN) :: SDLEventType
pattern SDL_EVENT_PINCH_UPDATE            = (#const SDL_EVENT_PINCH_UPDATE) :: SDLEventType
pattern SDL_EVENT_PINCH_END               = (#const SDL_EVENT_PINCH_END) :: SDLEventType
pattern SDL_EVENT_PEN_PROXIMITY_IN        = (#const SDL_EVENT_PEN_PROXIMITY_IN) :: SDLEventType
pattern SDL_EVENT_PEN_PROXIMITY_OUT       = (#const SDL_EVENT_PEN_PROXIMITY_OUT) :: SDLEventType
pattern SDL_EVENT_PEN_DOWN                = (#const SDL_EVENT_PEN_DOWN) :: SDLEventType
pattern SDL_EVENT_PEN_UP                  = (#const SDL_EVENT_PEN_UP) :: SDLEventType
pattern SDL_EVENT_PEN_BUTTON_DOWN         = (#const SDL_EVENT_PEN_BUTTON_DOWN) :: SDLEventType
pattern SDL_EVENT_PEN_BUTTON_UP           = (#const SDL_EVENT_PEN_BUTTON_UP) :: SDLEventType
pattern SDL_EVENT_PEN_MOTION              = (#const SDL_EVENT_PEN_MOTION) :: SDLEventType
pattern SDL_EVENT_PEN_AXIS                = (#const SDL_EVENT_PEN_AXIS) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_AXIS_MOTION    = (#const SDL_EVENT_JOYSTICK_AXIS_MOTION) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_BALL_MOTION    = (#const SDL_EVENT_JOYSTICK_BALL_MOTION) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_HAT_MOTION     = (#const SDL_EVENT_JOYSTICK_HAT_MOTION) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_BUTTON_DOWN    = (#const SDL_EVENT_JOYSTICK_BUTTON_DOWN) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_BUTTON_UP      = (#const SDL_EVENT_JOYSTICK_BUTTON_UP) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_ADDED          = (#const SDL_EVENT_JOYSTICK_ADDED) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_REMOVED        = (#const SDL_EVENT_JOYSTICK_REMOVED) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_BATTERY_UPDATED = (#const SDL_EVENT_JOYSTICK_BATTERY_UPDATED) :: SDLEventType
pattern SDL_EVENT_JOYSTICK_UPDATE_COMPLETE = (#const SDL_EVENT_JOYSTICK_UPDATE_COMPLETE) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_AXIS_MOTION     = (#const SDL_EVENT_GAMEPAD_AXIS_MOTION) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_BUTTON_DOWN     = (#const SDL_EVENT_GAMEPAD_BUTTON_DOWN) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_BUTTON_UP       = (#const SDL_EVENT_GAMEPAD_BUTTON_UP) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_ADDED           = (#const SDL_EVENT_GAMEPAD_ADDED) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_REMOVED         = (#const SDL_EVENT_GAMEPAD_REMOVED) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_REMAPPED        = (#const SDL_EVENT_GAMEPAD_REMAPPED) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_TOUCHPAD_DOWN   = (#const SDL_EVENT_GAMEPAD_TOUCHPAD_DOWN) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_TOUCHPAD_MOTION = (#const SDL_EVENT_GAMEPAD_TOUCHPAD_MOTION) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_TOUCHPAD_UP     = (#const SDL_EVENT_GAMEPAD_TOUCHPAD_UP) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_SENSOR_UPDATE   = (#const SDL_EVENT_GAMEPAD_SENSOR_UPDATE) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_UPDATE_COMPLETE = (#const SDL_EVENT_GAMEPAD_UPDATE_COMPLETE) :: SDLEventType
pattern SDL_EVENT_GAMEPAD_STEAM_HANDLE_UPDATED = (#const SDL_EVENT_GAMEPAD_STEAM_HANDLE_UPDATED) :: SDLEventType
pattern SDL_EVENT_CLIPBOARD_UPDATE        = (#const SDL_EVENT_CLIPBOARD_UPDATE) :: SDLEventType
pattern SDL_EVENT_DROP_FILE               = (#const SDL_EVENT_DROP_FILE) :: SDLEventType
pattern SDL_EVENT_DROP_TEXT               = (#const SDL_EVENT_DROP_TEXT) :: SDLEventType
pattern SDL_EVENT_DROP_BEGIN              = (#const SDL_EVENT_DROP_BEGIN) :: SDLEventType
pattern SDL_EVENT_DROP_COMPLETE           = (#const SDL_EVENT_DROP_COMPLETE) :: SDLEventType
pattern SDL_EVENT_DROP_POSITION           = (#const SDL_EVENT_DROP_POSITION) :: SDLEventType
pattern SDL_EVENT_AUDIO_DEVICE_ADDED      = (#const SDL_EVENT_AUDIO_DEVICE_ADDED) :: SDLEventType
pattern SDL_EVENT_AUDIO_DEVICE_REMOVED    = (#const SDL_EVENT_AUDIO_DEVICE_REMOVED) :: SDLEventType
pattern SDL_EVENT_AUDIO_DEVICE_FORMAT_CHANGED = (#const SDL_EVENT_AUDIO_DEVICE_FORMAT_CHANGED) :: SDLEventType
pattern SDL_EVENT_SENSOR_UPDATE           = (#const SDL_EVENT_SENSOR_UPDATE) :: SDLEventType
pattern SDL_EVENT_CAMERA_DEVICE_ADDED     = (#const SDL_EVENT_CAMERA_DEVICE_ADDED) :: SDLEventType
pattern SDL_EVENT_CAMERA_DEVICE_REMOVED   = (#const SDL_EVENT_CAMERA_DEVICE_REMOVED) :: SDLEventType
pattern SDL_EVENT_CAMERA_DEVICE_APPROVED  = (#const SDL_EVENT_CAMERA_DEVICE_APPROVED) :: SDLEventType
pattern SDL_EVENT_CAMERA_DEVICE_DENIED    = (#const SDL_EVENT_CAMERA_DEVICE_DENIED) :: SDLEventType
pattern SDL_EVENT_RENDER_TARGETS_RESET    = (#const SDL_EVENT_RENDER_TARGETS_RESET) :: SDLEventType
pattern SDL_EVENT_RENDER_DEVICE_RESET     = (#const SDL_EVENT_RENDER_DEVICE_RESET) :: SDLEventType
pattern SDL_EVENT_RENDER_DEVICE_LOST      = (#const SDL_EVENT_RENDER_DEVICE_LOST) :: SDLEventType
pattern SDL_EVENT_USER                    = (#const SDL_EVENT_USER) :: SDLEventType
pattern SDL_EVENT_LAST                    = (#const SDL_EVENT_LAST) :: SDLEventType

-- | Common event data structure
data SDLCommonEvent = SDLCommonEvent
  { sdlCommonType      :: Word32
  , sdlCommonTimestamp :: Word64
  } deriving (Eq, Show)

-- | Display event data structure
data SDLDisplayEvent = SDLDisplayEvent
  { sdlDisplayType      :: SDLEventType
  , sdlDisplayTimestamp :: Word64
  , sdlDisplayID        :: Word32
  , sdlDisplayData1     :: Int32
  , sdlDisplayData2     :: Int32
  } deriving (Eq, Show)

-- | Window event data structure
data SDLWindowEvent = SDLWindowEvent
  { sdlWindowType      :: SDLEventType
  , sdlWindowTimestamp :: Word64
  , sdlWindowID        :: SDLWindowID
  , sdlWindowData1     :: Int32
  , sdlWindowData2     :: Int32
  } deriving (Eq, Show)

-- | Keyboard event data structure
data SDLKeyboardEvent = SDLKeyboardEvent
  { sdlKeyboardType      :: SDLEventType  -- ^ SDL_EVENT_KEY_DOWN or SDL_EVENT_KEY_UP
  , sdlKeyboardTimestamp :: Word64        -- ^ In nanoseconds, populated using SDL_GetTicksNS()
  , sdlKeyboardWindowID  :: SDLWindowID   -- ^ The window with keyboard focus, if any
  , sdlKeyboardWhich     :: SDLKeyboardID -- ^ The keyboard instance id, or 0 if unknown or virtual
  , sdlKeyboardScancode  :: SDLScancode   -- ^ SDL physical key code
  , sdlKeyboardKey       :: SDLKeycode    -- ^ SDL virtual key code
  , sdlKeyboardMod       :: SDLKeymod     -- ^ Current key modifiers
  , sdlKeyboardRaw       :: Word16        -- ^ The platform dependent scancode for this event
  , sdlKeyboardDown      :: Bool          -- ^ True if the key is pressed
  , sdlKeyboardRepeat    :: Bool          -- ^ True if this is a key repeat
  } deriving (Eq, Show)

-- | Text input event data structure
data SDLTextInputEvent = SDLTextInputEvent
  { sdlTextInputType      :: SDLEventType
  , sdlTextInputTimestamp :: Word64
  , sdlTextInputWindowID  :: SDLWindowID
  , sdlTextInputText      :: String
  } deriving (Eq, Show)

-- | Mouse motion event data structure
data SDLMouseMotionEvent = SDLMouseMotionEvent
  { sdlMouseMotionType      :: SDLEventType
  , sdlMouseMotionTimestamp :: Word64
  , sdlMouseMotionWindowID  :: SDLWindowID
  , sdlMouseMotionWhich     :: SDLMouseID
  , sdlMouseMotionState     :: SDLMouseButtonFlags
  , sdlMouseMotionX         :: Float
  , sdlMouseMotionY         :: Float
  , sdlMouseMotionXrel      :: Float
  , sdlMouseMotionYrel      :: Float
  } deriving (Eq, Show)

-- | Mouse button event data structure
data SDLMouseButtonEvent = SDLMouseButtonEvent
  { sdlMouseButtonType      :: SDLEventType
  , sdlMouseButtonTimestamp :: Word64
  , sdlMouseButtonWindowID  :: SDLWindowID
  , sdlMouseButtonWhich     :: SDLMouseID
  , sdlMouseButtonButton    :: Word8
  , sdlMouseButtonDown      :: Bool
  , sdlMouseButtonClicks    :: Word8
  , sdlMouseButtonX         :: Float
  , sdlMouseButtonY         :: Float
  } deriving (Eq, Show)

-- | Mouse wheel event data structure
data SDLMouseWheelEvent = SDLMouseWheelEvent
  { sdlMouseWheelType      :: SDLEventType
  , sdlMouseWheelTimestamp :: Word64
  , sdlMouseWheelWindowID  :: SDLWindowID
  , sdlMouseWheelWhich     :: SDLMouseID
  , sdlMouseWheelX         :: Float
  , sdlMouseWheelY         :: Float
  , sdlMouseWheelDirection :: SDLMouseWheelDirection
    -- ^ 'SDL_MOUSEWHEEL_FLIPPED' when SDL has turned x and y around, so that they follow the
    --   scrolling direction the platform is set to.
  , sdlMouseWheelMouseX    :: Float
  , sdlMouseWheelMouseY    :: Float
  , sdlMouseWheelIntegerX  :: Int32 -- ^ The horizontal scroll, accumulated to whole ticks
  , sdlMouseWheelIntegerY  :: Int32 -- ^ The vertical scroll, accumulated to whole ticks
  } deriving (Eq, Show)

-- | Gamepad device event data structure
data SDLGamepadDeviceEvent = SDLGamepadDeviceEvent
  { sdlGamepadDeviceType      :: SDLEventType
  , sdlGamepadDeviceTimestamp :: Word64
  , sdlGamepadDeviceWhich     :: SDLJoystickID
  } deriving (Eq, Show)

-- | Gamepad button event data structure
data SDLGamepadButtonEvent = SDLGamepadButtonEvent
  { sdlGamepadButtonType      :: SDLEventType
  , sdlGamepadButtonTimestamp :: Word64
  , sdlGamepadButtonWhich     :: SDLJoystickID
  , sdlGamepadButtonButton    :: SDLGamepadButton
  , sdlGamepadButtonDown      :: Bool
  } deriving (Eq, Show)

-- | Quit event data structure
data SDLQuitEvent = SDLQuitEvent
  { sdlQuitType      :: SDLEventType
  , sdlQuitTimestamp :: Word64
  } deriving (Eq, Show)

-- | User-defined event data structure
data SDLUserEvent = SDLUserEvent
  { sdlUserType      :: Word32
  , sdlUserTimestamp :: Word64
  , sdlUserWindowID  :: SDLWindowID
  , sdlUserCode      :: Int32
  , sdlUserData1     :: Ptr ()
  , sdlUserData2     :: Ptr ()
  } deriving (Eq, Show)

data SDLPinchFingerEvent = SDLPinchFingerEvent
  { sdlPinchType      :: SDLEventType
  , sdlPinchTimestamp :: Word64
  , sdlPinchScale     :: Float
  , sdlPinchWindowID  :: SDLWindowID
  } deriving (Eq, Show)

-- | Union of all SDL event types
--
-- An event of a kind this binding does not decode comes back as 'SDLEventCommon', which keeps
-- its type and timestamp. 'SDLEventTextInput' is read only: its text belongs to SDL, so it
-- cannot be poked or pushed.
data SDLEvent
  = SDLEventCommon SDLCommonEvent
  | SDLEventDisplay SDLDisplayEvent
  | SDLEventWindow SDLWindowEvent
  | SDLEventKeyboard SDLKeyboardEvent
  | SDLEventTextInput SDLTextInputEvent
  | SDLEventMouseMotion SDLMouseMotionEvent
  | SDLEventMouseButton SDLMouseButtonEvent
  | SDLEventMouseWheel SDLMouseWheelEvent
  | SDLEventGamepadDevice SDLGamepadDeviceEvent
  | SDLEventGamepadButton SDLGamepadButtonEvent
  | SDLEventQuit SDLQuitEvent
  | SDLEventUser SDLUserEvent
  | SDLEventPinch SDLPinchFingerEvent
  deriving (Eq, Show)

-- Storable SDLEvent. hsc2hs takes every offset from the SDL_Event union, so the layout is the
-- header's. An event of a kind peek does not decode comes back as SDLEventCommon; poking one
-- writes the type and the timestamp alone.
instance Storable SDLEvent where
  sizeOf _ = #size SDL_Event
  alignment _ = #alignment SDL_Event
  peek ptr = do
    eventType <- #{peek SDL_Event, common.type} ptr
    -- The kinds a game sees most come first: each branch is a test that every branch behind it
    -- pays for. A text input event whose text pointer is NULL, which a pushed SDLEventCommon can
    -- produce, reads as the common event it then is.
    case eventType of
      t | t == SDL_EVENT_MOUSE_MOTION -> SDLEventMouseMotion <$> peekMouseMotionEvent ptr
      t | t == SDL_EVENT_KEY_DOWN || t == SDL_EVENT_KEY_UP -> SDLEventKeyboard <$> peekKeyboardEvent ptr
      t | t == SDL_EVENT_MOUSE_BUTTON_DOWN || t == SDL_EVENT_MOUSE_BUTTON_UP -> SDLEventMouseButton <$> peekMouseButtonEvent ptr
      t | t == SDL_EVENT_MOUSE_WHEEL -> SDLEventMouseWheel <$> peekMouseWheelEvent ptr
      t | t >= SDL_EVENT_WINDOW_FIRST && t <= SDL_EVENT_WINDOW_LAST -> SDLEventWindow <$> peekWindowEvent ptr
      t | t == SDL_EVENT_TEXT_INPUT -> do
            text <- #{peek SDL_Event, text.text} ptr :: IO CString
            if text == nullPtr
              then SDLEventCommon <$> peekCommonEvent ptr
              else SDLEventTextInput <$> peekTextInputEvent ptr
      t | t == SDL_EVENT_GAMEPAD_BUTTON_DOWN || t == SDL_EVENT_GAMEPAD_BUTTON_UP
        -> SDLEventGamepadButton <$> peekGamepadButtonEvent ptr
      t | t == SDL_EVENT_GAMEPAD_ADDED
       || t == SDL_EVENT_GAMEPAD_REMOVED
       || t == SDL_EVENT_GAMEPAD_REMAPPED
       || t == SDL_EVENT_GAMEPAD_UPDATE_COMPLETE
       || t == SDL_EVENT_GAMEPAD_STEAM_HANDLE_UPDATED
        -> SDLEventGamepadDevice <$> peekGamepadDeviceEvent ptr
      t | t == SDL_EVENT_PINCH_BEGIN || t == SDL_EVENT_PINCH_UPDATE || t == SDL_EVENT_PINCH_END
        -> SDLEventPinch <$> peekPinchEvent ptr
      t | t >= SDL_EVENT_DISPLAY_FIRST && t <= SDL_EVENT_DISPLAY_LAST -> SDLEventDisplay <$> peekDisplayEvent ptr
      t | t == SDL_EVENT_QUIT -> SDLEventQuit <$> peekQuitEvent ptr
      t | t >= SDL_EVENT_USER -> SDLEventUser <$> peekUserEvent ptr
      _ -> SDLEventCommon <$> peekCommonEvent ptr
  -- The event is zeroed first, so the reserved word and the padding carry nothing from here
  -- into SDL's queue.
  poke ptr event = do
    fillBytes ptr 0 #size SDL_Event
    case event of
      SDLEventCommon e -> pokeCommonEvent ptr e
      SDLEventDisplay e -> pokeDisplayEvent ptr e
      SDLEventWindow e -> pokeWindowEvent ptr e
      SDLEventKeyboard e -> pokeKeyboardEvent ptr e
      -- SDL owns the text of a text input event and frees it once the event has been dealt
      -- with. A string written here would not live until the event is read back out of the
      -- queue, so poke does not pretend to write one.
      SDLEventTextInput _ -> error "poke: the text of SDLEventTextInput has to come from SDL"
      SDLEventMouseMotion e -> pokeMouseMotionEvent ptr e
      SDLEventMouseButton e -> pokeMouseButtonEvent ptr e
      SDLEventMouseWheel e -> pokeMouseWheelEvent ptr e
      SDLEventGamepadDevice e -> pokeGamepadDeviceEvent ptr e
      SDLEventGamepadButton e -> pokeGamepadButtonEvent ptr e
      SDLEventQuit e -> pokeQuitEvent ptr e
      SDLEventUser e -> pokeUserEvent ptr e
      SDLEventPinch e -> pokePinchEvent ptr e

-- hsc2hs leaves the type of a field open, and each one here takes it from the record it feeds.
-- A bool has to be named: on its own it would default to Double, eight bytes wide.
peekCommonEvent :: Ptr SDLEvent -> IO SDLCommonEvent
peekCommonEvent ptr = do
  t <- #{peek SDL_Event, common.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  return $ SDLCommonEvent t ts

pokeCommonEvent :: Ptr SDLEvent -> SDLCommonEvent -> IO ()
pokeCommonEvent ptr SDLCommonEvent{sdlCommonType = t, sdlCommonTimestamp = ts} = do
  #{poke SDL_Event, common.type} ptr t
  #{poke SDL_Event, common.timestamp} ptr ts

peekDisplayEvent :: Ptr SDLEvent -> IO SDLDisplayEvent
peekDisplayEvent ptr = do
  t <- #{peek SDL_Event, display.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  displayID <- #{peek SDL_Event, display.displayID} ptr
  d1 <- #{peek SDL_Event, display.data1} ptr
  d2 <- #{peek SDL_Event, display.data2} ptr
  return $ SDLDisplayEvent t ts displayID d1 d2

pokeDisplayEvent :: Ptr SDLEvent -> SDLDisplayEvent -> IO ()
pokeDisplayEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlDisplayType e) (sdlDisplayTimestamp e))
  #{poke SDL_Event, display.displayID} ptr (sdlDisplayID e)
  #{poke SDL_Event, display.data1} ptr (sdlDisplayData1 e)
  #{poke SDL_Event, display.data2} ptr (sdlDisplayData2 e)

peekWindowEvent :: Ptr SDLEvent -> IO SDLWindowEvent
peekWindowEvent ptr = do
  t <- #{peek SDL_Event, window.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  wid <- #{peek SDL_Event, window.windowID} ptr
  d1 <- #{peek SDL_Event, window.data1} ptr
  d2 <- #{peek SDL_Event, window.data2} ptr
  return $ SDLWindowEvent t ts wid d1 d2

pokeWindowEvent :: Ptr SDLEvent -> SDLWindowEvent -> IO ()
pokeWindowEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlWindowType e) (sdlWindowTimestamp e))
  #{poke SDL_Event, window.windowID} ptr (sdlWindowID e)
  #{poke SDL_Event, window.data1} ptr (sdlWindowData1 e)
  #{poke SDL_Event, window.data2} ptr (sdlWindowData2 e)

peekKeyboardEvent :: Ptr SDLEvent -> IO SDLKeyboardEvent
peekKeyboardEvent ptr = do
  t <- #{peek SDL_Event, key.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  wid <- #{peek SDL_Event, key.windowID} ptr
  which <- #{peek SDL_Event, key.which} ptr
  scancode <- #{peek SDL_Event, key.scancode} ptr
  key <- #{peek SDL_Event, key.key} ptr
  mod' <- #{peek SDL_Event, key.mod} ptr
  raw <- #{peek SDL_Event, key.raw} ptr
  down <- #{peek SDL_Event, key.down} ptr :: IO CBool
  repeat' <- #{peek SDL_Event, key.repeat} ptr :: IO CBool
  return $ SDLKeyboardEvent t ts wid which scancode key mod' raw (toBool down) (toBool repeat')

pokeKeyboardEvent :: Ptr SDLEvent -> SDLKeyboardEvent -> IO ()
pokeKeyboardEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlKeyboardType e) (sdlKeyboardTimestamp e))
  #{poke SDL_Event, key.windowID} ptr (sdlKeyboardWindowID e)
  #{poke SDL_Event, key.which} ptr (sdlKeyboardWhich e)
  #{poke SDL_Event, key.scancode} ptr (sdlKeyboardScancode e)
  #{poke SDL_Event, key.key} ptr (sdlKeyboardKey e)
  #{poke SDL_Event, key.mod} ptr (sdlKeyboardMod e)
  #{poke SDL_Event, key.raw} ptr (sdlKeyboardRaw e)
  #{poke SDL_Event, key.down} ptr (fromBool (sdlKeyboardDown e) :: CBool)
  #{poke SDL_Event, key.repeat} ptr (fromBool (sdlKeyboardRepeat e) :: CBool)

peekTextInputEvent :: Ptr SDLEvent -> IO SDLTextInputEvent
peekTextInputEvent ptr = do
  t <- #{peek SDL_Event, text.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  wid <- #{peek SDL_Event, text.windowID} ptr
  textPtr <- #{peek SDL_Event, text.text} ptr :: IO CString
  text <- decodeUtf8 <$> BS.packCString textPtr
  return $ SDLTextInputEvent t ts wid text

-- SDL's text is UTF-8 whatever the locale says. peekCString goes by the locale, and on a
-- locale that cannot read a byte it throws. A byte that does not start or continue a sequence
-- becomes U+FFFD.
decodeUtf8 :: BS.ByteString -> String
decodeUtf8 bs = case BS.uncons bs of
  Nothing -> []
  Just (b, rest)
    | b < 0x80 -> toEnum (fromIntegral b) : decodeUtf8 rest
    | b .&. 0xE0 == 0xC0 -> continuation 1 (fromIntegral b .&. 0x1F) rest
    | b .&. 0xF0 == 0xE0 -> continuation 2 (fromIntegral b .&. 0x0F) rest
    | b .&. 0xF8 == 0xF0 -> continuation 3 (fromIntegral b .&. 0x07) rest
    | otherwise -> '\xFFFD' : decodeUtf8 rest
  where
    -- Reads the remaining continuation bytes of a code point; a byte that is not one ends it.
    continuation 0 cp bs' = codePoint cp : decodeUtf8 bs'
    continuation n cp bs' = case BS.uncons bs' of
      Just (b, rest) | b .&. 0xC0 == 0x80 ->
        continuation (n - 1) (cp `shiftL` 6 .|. fromIntegral (b .&. 0x3F)) rest
      _ -> '\xFFFD' : decodeUtf8 bs'
    codePoint cp
      | cp <= 0x10FFFF && not (0xD800 <= cp && cp <= 0xDFFF) = toEnum cp
      | otherwise = '\xFFFD'

peekMouseMotionEvent :: Ptr SDLEvent -> IO SDLMouseMotionEvent
peekMouseMotionEvent ptr = do
  t <- #{peek SDL_Event, motion.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  wid <- #{peek SDL_Event, motion.windowID} ptr
  which <- #{peek SDL_Event, motion.which} ptr
  state <- #{peek SDL_Event, motion.state} ptr
  x <- #{peek SDL_Event, motion.x} ptr
  y <- #{peek SDL_Event, motion.y} ptr
  xrel <- #{peek SDL_Event, motion.xrel} ptr
  yrel <- #{peek SDL_Event, motion.yrel} ptr
  return $ SDLMouseMotionEvent t ts wid which state x y xrel yrel

pokeMouseMotionEvent :: Ptr SDLEvent -> SDLMouseMotionEvent -> IO ()
pokeMouseMotionEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlMouseMotionType e) (sdlMouseMotionTimestamp e))
  #{poke SDL_Event, motion.windowID} ptr (sdlMouseMotionWindowID e)
  #{poke SDL_Event, motion.which} ptr (sdlMouseMotionWhich e)
  #{poke SDL_Event, motion.state} ptr (sdlMouseMotionState e)
  #{poke SDL_Event, motion.x} ptr (sdlMouseMotionX e)
  #{poke SDL_Event, motion.y} ptr (sdlMouseMotionY e)
  #{poke SDL_Event, motion.xrel} ptr (sdlMouseMotionXrel e)
  #{poke SDL_Event, motion.yrel} ptr (sdlMouseMotionYrel e)

peekMouseButtonEvent :: Ptr SDLEvent -> IO SDLMouseButtonEvent
peekMouseButtonEvent ptr = do
  t <- #{peek SDL_Event, button.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  wid <- #{peek SDL_Event, button.windowID} ptr
  which <- #{peek SDL_Event, button.which} ptr
  button <- #{peek SDL_Event, button.button} ptr
  down <- #{peek SDL_Event, button.down} ptr :: IO CBool
  clicks <- #{peek SDL_Event, button.clicks} ptr
  x <- #{peek SDL_Event, button.x} ptr
  y <- #{peek SDL_Event, button.y} ptr
  return $ SDLMouseButtonEvent t ts wid which button (toBool down) clicks x y

pokeMouseButtonEvent :: Ptr SDLEvent -> SDLMouseButtonEvent -> IO ()
pokeMouseButtonEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlMouseButtonType e) (sdlMouseButtonTimestamp e))
  #{poke SDL_Event, button.windowID} ptr (sdlMouseButtonWindowID e)
  #{poke SDL_Event, button.which} ptr (sdlMouseButtonWhich e)
  #{poke SDL_Event, button.button} ptr (sdlMouseButtonButton e)
  #{poke SDL_Event, button.down} ptr (fromBool (sdlMouseButtonDown e) :: CBool)
  #{poke SDL_Event, button.clicks} ptr (sdlMouseButtonClicks e)
  #{poke SDL_Event, button.x} ptr (sdlMouseButtonX e)
  #{poke SDL_Event, button.y} ptr (sdlMouseButtonY e)

peekMouseWheelEvent :: Ptr SDLEvent -> IO SDLMouseWheelEvent
peekMouseWheelEvent ptr = do
  t <- #{peek SDL_Event, wheel.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  wid <- #{peek SDL_Event, wheel.windowID} ptr
  which <- #{peek SDL_Event, wheel.which} ptr
  x <- #{peek SDL_Event, wheel.x} ptr
  y <- #{peek SDL_Event, wheel.y} ptr
  direction <- #{peek SDL_Event, wheel.direction} ptr
  mouseX <- #{peek SDL_Event, wheel.mouse_x} ptr
  mouseY <- #{peek SDL_Event, wheel.mouse_y} ptr
  integerX <- #{peek SDL_Event, wheel.integer_x} ptr
  integerY <- #{peek SDL_Event, wheel.integer_y} ptr
  return $ SDLMouseWheelEvent t ts wid which x y direction mouseX mouseY integerX integerY

pokeMouseWheelEvent :: Ptr SDLEvent -> SDLMouseWheelEvent -> IO ()
pokeMouseWheelEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlMouseWheelType e) (sdlMouseWheelTimestamp e))
  #{poke SDL_Event, wheel.windowID} ptr (sdlMouseWheelWindowID e)
  #{poke SDL_Event, wheel.which} ptr (sdlMouseWheelWhich e)
  #{poke SDL_Event, wheel.x} ptr (sdlMouseWheelX e)
  #{poke SDL_Event, wheel.y} ptr (sdlMouseWheelY e)
  #{poke SDL_Event, wheel.direction} ptr (sdlMouseWheelDirection e)
  #{poke SDL_Event, wheel.mouse_x} ptr (sdlMouseWheelMouseX e)
  #{poke SDL_Event, wheel.mouse_y} ptr (sdlMouseWheelMouseY e)
  #{poke SDL_Event, wheel.integer_x} ptr (sdlMouseWheelIntegerX e)
  #{poke SDL_Event, wheel.integer_y} ptr (sdlMouseWheelIntegerY e)

peekGamepadDeviceEvent :: Ptr SDLEvent -> IO SDLGamepadDeviceEvent
peekGamepadDeviceEvent ptr = do
  t <- #{peek SDL_Event, gdevice.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  which <- #{peek SDL_Event, gdevice.which} ptr
  return $ SDLGamepadDeviceEvent t ts which

pokeGamepadDeviceEvent :: Ptr SDLEvent -> SDLGamepadDeviceEvent -> IO ()
pokeGamepadDeviceEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlGamepadDeviceType e) (sdlGamepadDeviceTimestamp e))
  #{poke SDL_Event, gdevice.which} ptr (sdlGamepadDeviceWhich e)

peekGamepadButtonEvent :: Ptr SDLEvent -> IO SDLGamepadButtonEvent
peekGamepadButtonEvent ptr = do
  t <- #{peek SDL_Event, gbutton.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  which <- #{peek SDL_Event, gbutton.which} ptr
  button <- #{peek SDL_Event, gbutton.button} ptr
  down <- #{peek SDL_Event, gbutton.down} ptr :: IO CBool
  return $ SDLGamepadButtonEvent t ts which button (toBool down)

pokeGamepadButtonEvent :: Ptr SDLEvent -> SDLGamepadButtonEvent -> IO ()
pokeGamepadButtonEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlGamepadButtonType e) (sdlGamepadButtonTimestamp e))
  #{poke SDL_Event, gbutton.which} ptr (sdlGamepadButtonWhich e)
  #{poke SDL_Event, gbutton.button} ptr (sdlGamepadButtonButton e)
  #{poke SDL_Event, gbutton.down} ptr (fromBool (sdlGamepadButtonDown e) :: CBool)

peekQuitEvent :: Ptr SDLEvent -> IO SDLQuitEvent
peekQuitEvent ptr = do
  t <- #{peek SDL_Event, quit.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  return $ SDLQuitEvent t ts

pokeQuitEvent :: Ptr SDLEvent -> SDLQuitEvent -> IO ()
pokeQuitEvent ptr e = pokeCommonEvent ptr (SDLCommonEvent (sdlQuitType e) (sdlQuitTimestamp e))

peekUserEvent :: Ptr SDLEvent -> IO SDLUserEvent
peekUserEvent ptr = do
  t <- #{peek SDL_Event, user.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  wid <- #{peek SDL_Event, user.windowID} ptr
  code <- #{peek SDL_Event, user.code} ptr
  data1 <- #{peek SDL_Event, user.data1} ptr
  data2 <- #{peek SDL_Event, user.data2} ptr
  return $ SDLUserEvent t ts wid code data1 data2

pokeUserEvent :: Ptr SDLEvent -> SDLUserEvent -> IO ()
pokeUserEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlUserType e) (sdlUserTimestamp e))
  #{poke SDL_Event, user.windowID} ptr (sdlUserWindowID e)
  #{poke SDL_Event, user.code} ptr (sdlUserCode e)
  #{poke SDL_Event, user.data1} ptr (sdlUserData1 e)
  #{poke SDL_Event, user.data2} ptr (sdlUserData2 e)

peekPinchEvent :: Ptr SDLEvent -> IO SDLPinchFingerEvent
peekPinchEvent ptr = do
  t <- #{peek SDL_Event, pinch.type} ptr
  ts <- #{peek SDL_Event, common.timestamp} ptr
  scale <- #{peek SDL_Event, pinch.scale} ptr
  wid <- #{peek SDL_Event, pinch.windowID} ptr
  return $ SDLPinchFingerEvent t ts scale wid

pokePinchEvent :: Ptr SDLEvent -> SDLPinchFingerEvent -> IO ()
pokePinchEvent ptr e = do
  pokeCommonEvent ptr (SDLCommonEvent (sdlPinchType e) (sdlPinchTimestamp e))
  #{poke SDL_Event, pinch.scale} ptr (sdlPinchScale e)
  #{poke SDL_Event, pinch.windowID} ptr (sdlPinchWindowID e)

-- | Event filter callback type
type SDLEventFilter = Ptr () -> Ptr SDLEvent -> IO Bool

foreign import ccall "SDL_PumpEvents"
  sdlPumpEvents :: IO ()

foreign import ccall "SDL_PeepEvents"
  sdlPeepEventsRaw :: Ptr SDLEvent -> CInt -> SDLEventAction -> Word32 -> Word32 -> IO CInt

-- Events fetched per call into SDL. A buffer costs 128 bytes an event and a call costs about
-- as much as decoding a dozen events, so a few hundred balance the two.
fetchChunk :: Int
fetchChunk = 256

fetchInto :: Int -> SDLEventAction -> Word32 -> Word32 -> IO [SDLEvent]
fetchInto capacity action minType maxType =
  allocaBytes (capacity * (#size SDL_Event)) $ \ptr -> do
    res <- sdlPeepEventsRaw ptr (fromIntegral capacity) action minType maxType
    if res < 0 then return [] else peekArray (fromIntegral res) ptr

-- | Look at the events in the queue without taking them out (SDL_PeepEvents with
-- 'SDL_PEEKEVENT'): up to @num@ events of a type from @minType@ to @maxType@, oldest first.
-- The list is empty when nothing matches or when the event system is shut down. 'sdlGetEvents'
-- takes the events out; 'sdlAddEvents' and 'sdlPushEvent' put them in.
sdlPeepEvents :: Int -> Word32 -> Word32 -> IO [SDLEvent]
sdlPeepEvents num minType maxType
  | num <= 0 = return []
  -- A buffer for more events than a chunk is not allocated blind. SDL counts the events
  -- waiting, which walks the whole queue, so a request that small does not pay for it.
  | num <= fetchChunk = fetchInto num SDL_PEEKEVENT minType maxType
  | otherwise = do
      waiting <- sdlPeepEventsRaw nullPtr 0 SDL_PEEKEVENT minType maxType
      let count = min num (max 0 (fromIntegral waiting))
      if count <= 0 then return [] else fetchInto count SDL_PEEKEVENT minType maxType

-- | Take events out of the queue (SDL_PeepEvents with 'SDL_GETEVENT'): up to @num@ events of a
-- type from @minType@ to @maxType@, oldest first. The list is empty when nothing matches or
-- when the event system is shut down.
sdlGetEvents :: Int -> Word32 -> Word32 -> IO [SDLEvent]
sdlGetEvents num minType maxType
  | num <= 0 = return []
  | otherwise = takeChunks num []
  where
    -- The events fetched so far are kept back to front, so that each chunk can go in front.
    takeChunks left acc = do
      events <- fetchInto (min left fetchChunk) SDL_GETEVENT minType maxType
      let left' = left - length events
          acc' = reverse events ++ acc
      -- A buffer that came back short means the queue has nothing more to give.
      if length events < min left fetchChunk || left' <= 0
        then return (reverse acc')
        else takeChunks left' acc'

-- | Put events onto the queue (SDL_PeepEvents with 'SDL_ADDEVENT'). Returns how many went in,
-- which is 0 when the queue is full or the event system is shut down. An 'SDLEventTextInput'
-- cannot go in and throws, as it does in 'sdlPushEvent'. Unlike 'sdlPushEvent' this neither
-- fills in a zero timestamp nor passes the events through the event filter and the watches.
sdlAddEvents :: [SDLEvent] -> IO Int
sdlAddEvents [] = return 0
sdlAddEvents events = withArrayLen events $ \num ptr -> do
  res <- sdlPeepEventsRaw ptr (fromIntegral num) SDL_ADDEVENT 0 0
  return (max 0 (fromIntegral res))

foreign import ccall "SDL_HasEvent"
  sdlHasEventRaw :: Word32 -> IO CBool

sdlHasEvent :: Word32 -> IO Bool
sdlHasEvent t = toBool <$> sdlHasEventRaw t

foreign import ccall "SDL_HasEvents"
  sdlHasEventsRaw :: Word32 -> Word32 -> IO CBool

sdlHasEvents :: Word32 -> Word32 -> IO Bool
sdlHasEvents minType maxType = toBool <$> sdlHasEventsRaw minType maxType

foreign import ccall "SDL_FlushEvent"
  sdlFlushEvent :: Word32 -> IO ()

foreign import ccall "SDL_FlushEvents"
  sdlFlushEvents :: Word32 -> Word32 -> IO ()

foreign import ccall "SDL_PollEvent"
  sdlPollEventRaw :: Ptr SDLEvent -> IO CBool

sdlPollEvent :: IO (Maybe SDLEvent)
sdlPollEvent = alloca $ \ptr -> do
  success <- toBool <$> sdlPollEventRaw ptr
  if success then Just <$> peek ptr else return Nothing

foreign import ccall "SDL_WaitEvent"
  sdlWaitEventRaw :: Ptr SDLEvent -> IO CBool

sdlWaitEvent :: IO (Maybe SDLEvent)
sdlWaitEvent = alloca $ \ptr -> do
  success <- toBool <$> sdlWaitEventRaw ptr
  if success then Just <$> peek ptr else return Nothing

foreign import ccall "SDL_WaitEventTimeout"
  sdlWaitEventTimeoutRaw :: Ptr SDLEvent -> Int32 -> IO CBool

sdlWaitEventTimeout :: Int -> IO (Maybe SDLEvent)
sdlWaitEventTimeout timeout = alloca $ \ptr -> do
  success <- toBool <$> sdlWaitEventTimeoutRaw ptr (fromIntegral timeout)
  if success then Just <$> peek ptr else return Nothing

foreign import ccall "SDL_PushEvent"
  sdlPushEventRaw :: Ptr SDLEvent -> IO CBool

-- | Put one event onto the queue (SDL_PushEvent), returning whether it went in: the event
-- filter can refuse it. A timestamp of zero is replaced by the current time. An
-- 'SDLEventTextInput' cannot be pushed.
sdlPushEvent :: SDLEvent -> IO Bool
sdlPushEvent event = with event $ \ptr -> toBool <$> sdlPushEventRaw ptr

foreign import ccall "SDL_SetEventFilter"
  sdlSetEventFilterRaw :: FunPtr SDLEventFilter -> Ptr () -> IO ()

-- The one installed event filter, so that replacing or clearing it can release the old one.
{-# NOINLINE eventFilterCell #-}
eventFilterCell :: CallbackCell (SDLCallback SDLEventFilter)
eventFilterCell = unsafePerformIO newCallbackCell

-- | Set a callback that sees every event (SDL_SetEventFilter).
--
-- There is one filter; installing a new one releases the previous one, as does
-- 'sdlClearEventFilter'. If the callback throws, the exception is logged and the event
-- is let through.
sdlSetEventFilter :: SDLEventFilter -> Ptr () -> IO (SDLCallback SDLEventFilter)
sdlSetEventFilter filt userdata = do
  (cb, ()) <- withNewCallback Nothing userdata
    (\slot -> wrapEventFilter (\ud ev -> runCallback slot "SDL event filter" (pure True) (filt ud ev)))
    (\_ p -> sdlSetEventFilterRaw p userdata)
  -- SDL_SetEventFilter takes the queue lock that dispatch holds across the filter call:
  -- once it returns, the previous filter is not running and cannot be entered again.
  _ <- replaceCallback eventFilterCell (Just cb) (\_ -> pure ())
  pure cb

-- | Remove the event filter installed by 'sdlSetEventFilter'.
sdlClearEventFilter :: IO ()
sdlClearEventFilter = do
  sdlSetEventFilterRaw nullFunPtr nullPtr
  old <- takeCallbackCell eventFilterCell
  mapM_ releaseCallback old

foreign import ccall "dynamic"
  mkEventFilter :: FunPtr SDLEventFilter -> SDLEventFilter

foreign import ccall "SDL_GetEventFilter"
  sdlGetEventFilterRaw :: Ptr (FunPtr SDLEventFilter) -> Ptr (Ptr ()) -> IO CBool

sdlGetEventFilter :: IO (Maybe (SDLEventFilter, Ptr ()))
sdlGetEventFilter = alloca $ \filterPtr -> alloca $ \userdataPtr -> do
  success <- toBool <$> sdlGetEventFilterRaw filterPtr userdataPtr
  if success then do
    filt <- peek filterPtr
    userdata <- peek userdataPtr
    return $ Just (mkEventFilter filt, userdata)
  else return Nothing

foreign import ccall "SDL_AddEventWatch"
  sdlAddEventWatchRaw :: FunPtr SDLEventFilter -> Ptr () -> IO CBool

-- | Add a callback to trigger each time an event is added (SDL_AddEventWatch).
--
-- Keep the returned handle and pass it to 'sdlRemoveEventWatch'. Returns 'Nothing' if SDL
-- refused the watch. If the callback throws, the exception is logged.
sdlAddEventWatch :: SDLEventFilter -> Ptr () -> IO (Maybe (SDLCallback SDLEventFilter))
sdlAddEventWatch filt userdata = do
  (cb, registered) <- withNewCallback Nothing userdata
    (\slot -> wrapEventFilter (\ud ev -> runCallback slot "SDL event watch" (pure True) (filt ud ev)))
    (\_ p -> sdlAddEventWatchRaw p userdata)
  if toBool registered then pure (Just cb) else releaseCallback cb >> pure Nothing

foreign import ccall "SDL_RemoveEventWatch"
  sdlRemoveEventWatchRaw :: FunPtr SDLEventFilter -> Ptr () -> IO ()

-- | Remove a watch added with 'sdlAddEventWatch' (SDL_RemoveEventWatch) and free it.
--
-- Once this returns the callback does not run again, even for an event being added right
-- now: SDL_RemoveEventWatch waits for that dispatch to finish.
sdlRemoveEventWatch :: SDLCallback SDLEventFilter -> IO ()
sdlRemoveEventWatch cb = do
  sdlRemoveEventWatchRaw (cbPtr cb) (cbUser cb)
  releaseCallback cb

foreign import ccall "SDL_FilterEvents"
  sdlFilterEventsRaw :: FunPtr SDLEventFilter -> Ptr () -> IO ()

-- | Run a filter over the events currently in the queue, removing those it rejects
-- (SDL_FilterEvents).
--
-- The filter only lives for this call. Unlike the callbacks above, an exception it throws
-- is not logged but propagates out of 'sdlFilterEvents' (after SDL has finished the queue).
sdlFilterEvents :: SDLEventFilter -> Ptr () -> IO ()
sdlFilterEvents filt userdata =
  bracket (newCallback Nothing userdata (\_ -> wrapEventFilter (\ud ev -> filt ud ev)))
          freeCallback $ \cb -> sdlFilterEventsRaw (cbPtr cb) userdata

foreign import ccall "SDL_SetEventEnabled"
  sdlSetEventEnabledRaw :: Word32 -> CBool -> IO ()

sdlSetEventEnabled :: Word32 -> Bool -> IO ()
sdlSetEventEnabled t enabled = sdlSetEventEnabledRaw t (fromBool enabled)

foreign import ccall "SDL_EventEnabled"
  sdlEventEnabledRaw :: Word32 -> IO CBool

sdlEventEnabled :: Word32 -> IO Bool
sdlEventEnabled t = toBool <$> sdlEventEnabledRaw t

foreign import ccall "SDL_RegisterEvents"
  sdlRegisterEvents :: CInt -> IO Word32

-- | 'SDL_GetWindowFromEvent' on an event that is still in memory, as the event filter and
-- the watches receive it. It knows every event kind, the ones this binding does not decode
-- included; the window comes back as the pointer 'SDLWindow' wraps, NULL when there is none.
foreign import ccall "SDL_GetWindowFromEvent"
  sdlGetWindowFromEventRaw :: Ptr SDLEvent -> IO (Ptr SDLWindow)

-- | The window an event names, for the event kinds that carry one.
sdlEventWindowID :: SDLEvent -> Maybe SDLWindowID
sdlEventWindowID event = case event of
  SDLEventWindow e -> Just (sdlWindowID e)
  SDLEventKeyboard e -> Just (sdlKeyboardWindowID e)
  SDLEventTextInput e -> Just (sdlTextInputWindowID e)
  SDLEventMouseMotion e -> Just (sdlMouseMotionWindowID e)
  SDLEventMouseButton e -> Just (sdlMouseButtonWindowID e)
  SDLEventMouseWheel e -> Just (sdlMouseWheelWindowID e)
  SDLEventUser e -> Just (sdlUserWindowID e)
  _ -> Nothing

-- | The window an event belongs to (SDL_GetWindowFromEvent), or 'Nothing' for an event of a
-- kind without a window. It reads the window ID off the event, which works for every decoded
-- kind; for an event in memory there is 'sdlGetWindowFromEventRaw'.
sdlGetWindowFromEvent :: SDLEvent -> IO (Maybe SDLWindow)
sdlGetWindowFromEvent event =
  maybe (return Nothing) sdlGetWindowFromID (sdlEventWindowID event)

-- Helper to wrap Haskell event filter into C-compatible FunPtr
foreign import ccall "wrapper"
 wrapEventFilter :: SDLEventFilter -> IO (FunPtr SDLEventFilter)

-- | Foreign import for SDL_GetEventDescription
foreign import ccall unsafe "SDL_GetEventDescription"
 c_sdlGetEventDescription :: Ptr SDLEvent -> CString -> CInt -> IO ()

-- | Get a human-readable description of an SDL_Event.
getEventDescription :: SDLEvent -> IO String
getEventDescription event =
 allocaBytes 256 $ \(buf :: CString) ->
   with event $ \eventPtr -> do
     c_sdlGetEventDescription eventPtr buf 256
     peekCString buf
