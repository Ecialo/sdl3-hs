{-|
Module      : SDL3.Callback
Description : Handles for callbacks registered with SDL.
Copyright   : (c) Kyle Lukaszek, 2025
License     : BSD3

Every function that hands a Haskell callback to SDL returns an 'SDLCallback' handle. The
handle is the only way to release the adapter SDL was given: pass it to the matching
@ sdlRemove* @ function, or clear the slot the callback sits in, and the memory behind it
is freed as soon as SDL guarantees the callback cannot run again. A handle that is simply
dropped releases nothing.
-}
module SDL3.Callback
  ( SDLCallback
  , callbackLiveCount
  ) where

import SDL3.Callback.Internal (SDLCallback, callbackLiveCount)
