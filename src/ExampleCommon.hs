-- |
-- Module      : ExampleCommon
-- Description : Helpers shared by the examples that do not use SDL GPU
-- Copyright   : (c) Kyle Lukaszek, 2025
-- License     : BSD3
--
-- The examples that print the initialized subsystems all need the same name for a flag.
module ExampleCommon
  ( printSubsystem,
  )
where

import SDL3

-- | Logs the name of one initialized subsystem, as 'sdlWasInit' lists it.
printSubsystem :: SDLInitFlags -> IO ()
printSubsystem flag =
  sdlLog $
    "  - " ++ case flag of
      SDL_INIT_AUDIO -> "Audio"
      SDL_INIT_VIDEO -> "Video"
      SDL_INIT_JOYSTICK -> "Joystick"
      SDL_INIT_HAPTIC -> "Haptic"
      SDL_INIT_GAMEPAD -> "Gamepad"
      SDL_INIT_EVENTS -> "Events"
      SDL_INIT_SENSOR -> "Sensor"
      SDL_INIT_CAMERA -> "Camera"
      _ -> "Unknown subsystem"
