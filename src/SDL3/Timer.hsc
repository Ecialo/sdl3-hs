{-# LANGUAGE ForeignFunctionInterface #-}
{-|
Module      : SDL.Timer
Description : SDL time management utilities
Copyright   : (c) Kyle Lukaszek, 2025
License     : BSD3

SDL provides time management functionality for dealing with small durations of time.

This module offers tools for measuring elapsed time (e.g., 'sdlGetTicks', 'sdlGetPerformanceCounter'),
delaying execution (e.g., 'sdlDelay', 'sdlDelayNS'), and scheduling callbacks to fire after a specified
time has elapsed (e.g., 'sdlAddTimer'). It is distinct from calendar time management, which is handled
elsewhere in SDL.

These utilities are useful for timing operations in games or applications, such as controlling frame
rates, profiling performance, or triggering events after delays.
-}

module SDL3.Timer
  ( -- * Time Constants
    sdlMsPerSecond
  , sdlUsPerSecond
  , sdlNsPerSecond
  , sdlNsPerMs
  , sdlNsPerUs

    -- * Conversion Functions
  , sdlSecondsToNs
  , sdlNsToSeconds
  , sdlMsToNs
  , sdlNsToMs
  , sdlUsToNs
  , sdlNsToUs

    -- * Time Query Functions
  , sdlGetTicks
  , sdlGetTicksNS
  , sdlGetPerformanceCounter
  , sdlGetPerformanceFrequency

    -- * Delay Functions
  , sdlDelay
  , sdlDelayNS
  , sdlDelayPrecise

    -- * Timer Types
  , SDLTimerID
  , SDLTimer
  , SDLTimerCallback
  , SDLNSTimerCallback

    -- * Timer Management Functions
  , sdlAddTimer
  , sdlAddTimerNS
  , sdlRemoveTimer
  , sdlFlushRetiredTimers
  ) where

#include <SDL3/SDL_timer.h>

import Control.Concurrent (threadDelay)
import Control.Monad (when)
import Data.IORef
import Foreign.Ptr (FunPtr, Ptr, castFunPtr, nullFunPtr, nullPtr)
import Data.Word (Word32, Word64)
import System.IO.Unsafe (unsafePerformIO)
import SDL3.Callback (SDLCallback)
import SDL3.Callback.Internal

-- | Number of milliseconds in a second (SDL_MS_PER_SECOND).
sdlMsPerSecond = (#const SDL_MS_PER_SECOND) :: Word32

-- | Number of microseconds in a second (SDL_US_PER_SECOND).
sdlUsPerSecond = (#const SDL_US_PER_SECOND) :: Word32

-- | Number of nanoseconds in a second (SDL_NS_PER_SECOND).
sdlNsPerSecond = (#const SDL_NS_PER_SECOND) :: Word64

-- | Number of nanoseconds in a millisecond (SDL_NS_PER_MS).
sdlNsPerMs = (#const SDL_NS_PER_MS) :: Word32

-- | Number of nanoseconds in a microsecond (SDL_NS_PER_US).
sdlNsPerUs = (#const SDL_NS_PER_US) :: Word32

-- | Convert seconds to nanoseconds (SDL_SECONDS_TO_NS).
sdlSecondsToNs :: Word64 -> Word64
sdlSecondsToNs s = s * sdlNsPerSecond

-- | Convert nanoseconds to seconds (SDL_NS_TO_SECONDS).
sdlNsToSeconds :: Word64 -> Word64
sdlNsToSeconds ns = ns `div` sdlNsPerSecond

-- | Convert milliseconds to nanoseconds (SDL_MS_TO_NS).
sdlMsToNs :: Word64 -> Word64
sdlMsToNs ms = ms * fromIntegral sdlNsPerMs

-- | Convert nanoseconds to milliseconds (SDL_NS_TO_MS).
sdlNsToMs :: Word64 -> Word64
sdlNsToMs ns = ns `div` fromIntegral sdlNsPerMs

-- | Convert microseconds to nanoseconds (SDL_US_TO_NS).
sdlUsToNs :: Word64 -> Word64
sdlUsToNs us = us * fromIntegral sdlNsPerUs

-- | Convert nanoseconds to microseconds (SDL_NS_TO_US).
sdlNsToUs :: Word64 -> Word64
sdlNsToUs ns = ns `div` fromIntegral sdlNsPerUs

-- | Get the number of milliseconds since SDL library initialization (SDL_GetTicks).
foreign import ccall "SDL_GetTicks"
  sdlGetTicks :: IO Word64

-- | Get the number of nanoseconds since SDL library initialization (SDL_GetTicksNS).
foreign import ccall "SDL_GetTicksNS"
  sdlGetTicksNS :: IO Word64

-- | Get the current value of the high resolution counter (SDL_GetPerformanceCounter).
foreign import ccall "SDL_GetPerformanceCounter"
  sdlGetPerformanceCounter :: IO Word64

-- | Get the count per second of the high resolution counter (SDL_GetPerformanceFrequency).
foreign import ccall "SDL_GetPerformanceFrequency"
  sdlGetPerformanceFrequency :: IO Word64

-- | Wait a specified number of milliseconds before returning (SDL_Delay).
foreign import ccall "SDL_Delay"
  sdlDelay :: Word32 -> IO ()

-- | Wait a specified number of nanoseconds before returning (SDL_DelayNS).
foreign import ccall "SDL_DelayNS"
  sdlDelayNS :: Word64 -> IO ()

-- | Wait a specified number of nanoseconds with higher precision (SDL_DelayPrecise).
foreign import ccall "SDL_DelayPrecise"
  sdlDelayPrecise :: Word64 -> IO ()

-- | Definition of the timer ID type (SDL_TimerID).
type SDLTimerID = Word32

-- | A timer added with 'sdlAddTimer' or 'sdlAddTimerNS'. Pass it to 'sdlRemoveTimer'.
data SDLTimer = SDLTimer !SDLTimerID !(SDLCallback ())

instance Show SDLTimer where
  show (SDLTimer tid _) = "<SDL timer " ++ show tid ++ ">"

-- | Function prototype for the millisecond timer callback (SDL_TimerCallback).
--
-- Return the interval at which to call the callback again, or 0 to cancel the timer.
-- If the callback throws, the exception is logged and the timer is cancelled.
type SDLTimerCallback = Ptr () -> SDLTimerID -> Word32 -> IO Word32

-- | Function prototype for the nanosecond timer callback (SDL_NSTimerCallback).
type SDLNSTimerCallback = Ptr () -> SDLTimerID -> Word64 -> IO Word64

-- | Foreign import for SDL_AddTimer with dynamic wrapper.
foreign import ccall "wrapper"
  wrapSDLTimerCallback :: SDLTimerCallback -> IO (FunPtr SDLTimerCallback)

-- | Foreign import for SDL_AddTimerNS with dynamic wrapper.
foreign import ccall "wrapper"
  wrapSDLNSTimerCallback :: SDLNSTimerCallback -> IO (FunPtr SDLNSTimerCallback)

-- | Call a callback function at a future time in milliseconds (SDL_AddTimer).
foreign import ccall "SDL_AddTimer"
  sdlAddTimerRaw :: Word32 -> FunPtr SDLTimerCallback -> Ptr () -> IO SDLTimerID

-- | Call a callback function at a future time in milliseconds (SDL_AddTimer).
--
-- Returns 'Nothing' if the timer could not be created.
sdlAddTimer :: Word32 -> SDLTimerCallback -> Ptr () -> IO (Maybe SDLTimer)
sdlAddTimer interval callback userdata = do
  self <- newIORef nullFunPtr
  (cb, timerID) <- withNewCallback Nothing userdata
    (\slot -> do
        p <- wrapSDLTimerCallback (timerWrapper slot self callback)
        writeIORef self (castFunPtr p)
        pure p)
    (\_ p -> sdlAddTimerRaw interval p userdata)
  if timerID == 0
    then releaseCallback cb >> pure Nothing
    else pure (Just (SDLTimer timerID (castCallback cb)))

-- | Call a callback function at a future time in nanoseconds (SDL_AddTimerNS).
foreign import ccall "SDL_AddTimerNS"
  sdlAddTimerNSRaw :: Word64 -> FunPtr SDLNSTimerCallback -> Ptr () -> IO SDLTimerID

-- | Call a callback function at a future time in nanoseconds (SDL_AddTimerNS).
--
-- Returns 'Nothing' if the timer could not be created.
sdlAddTimerNS :: Word64 -> SDLNSTimerCallback -> Ptr () -> IO (Maybe SDLTimer)
sdlAddTimerNS interval callback userdata = do
  self <- newIORef nullFunPtr
  (cb, timerID) <- withNewCallback Nothing userdata
    (\slot -> do
        p <- wrapSDLNSTimerCallback (timerWrapper slot self callback)
        writeIORef self (castFunPtr p)
        pure p)
    (\_ p -> sdlAddTimerNSRaw interval p userdata)
  if timerID == 0
    then releaseCallback cb >> pure Nothing
    else pure (Just (SDLTimer timerID (castCallback cb)))

-- | The body every timer callback runs in.
--
-- SDL_RemoveTimer only sets a flag: the timer thread may still be inside the callback, or
-- between checking the flag and calling it. It is therefore never safe to free a timer's
-- adapter from the thread that removes the timer. SDL has a single timer thread that runs
-- callbacks one after another, which makes the start of any timer callback an airtight
-- moment: everything retired before this call has returned, and nothing retired can be
-- entered again. So removed timers are parked in 'retiredTimers' and freed here, or by
-- the drain timer below when nothing else fires.
timerWrapper :: (Eq n, Num n) => IORef Slot -> IORef (FunPtr ()) -> (Ptr () -> SDLTimerID -> n -> IO n) -> Ptr () -> SDLTimerID -> n -> IO n
timerWrapper slot self user ud tid interval = do
  drainRetiredTimers
  Slot _ dead <- readIORef slot
  if dead
    then pure 0                 -- removed in the meantime; SDL may still enter us once
    else do
      r <- runCallback slot "SDL timer" (pure 0) (user ud tid interval)
      when (r == 0) $ do         -- SDL drops a timer whose callback returns 0
        p <- readIORef self
        buryTimer (SDLCallback p slot Nothing nullPtr)
        scheduleTimerDrain
      pure r

-- | Remove a timer created with 'sdlAddTimer' or 'sdlAddTimerNS' (SDL_RemoveTimer).
--
-- Returns 'False' if SDL did not know the timer, typically because its callback had
-- already cancelled it. The adapter is freed on SDL's timer thread shortly after; the
-- callback does not run again once this returns, even if SDL was about to call it.
sdlRemoveTimer :: SDLTimer -> IO Bool
sdlRemoveTimer (SDLTimer timerID cb) = do
  ok <- sdlRemoveTimerRaw timerID
  when ok (buryTimer cb)
  scheduleTimerDrain
  pure ok

-- | Remove a timer created with SDL_AddTimer or SDL_AddTimerNS (SDL_RemoveTimer).
foreign import ccall "SDL_RemoveTimer"
  sdlRemoveTimerRaw :: SDLTimerID -> IO Bool

{-# NOINLINE retiredTimers #-}
retiredTimers :: IORef [SDLCallback ()]
retiredTimers = unsafePerformIO (newIORef [])

-- | Park an adapter for freeing on the timer thread. Claiming it here makes a second
-- removal, or the callback cancelling itself, harmless.
buryTimer :: SDLCallback () -> IO ()
buryTimer cb = do
  claimed <- atomicModifyIORef' (cbSlot cb) (\(Slot n c) -> (Slot n True, not c))
  when claimed (atomicModifyIORef' retiredTimers (\cs -> (cb : cs, ())))

drainRetiredTimers :: IO ()
drainRetiredTimers = do
  cs <- atomicModifyIORef' retiredTimers (\cs -> ([], cs))
  mapM_ freeCallback cs

-- | Wait until the callbacks of the timers removed so far have been freed.
--
-- 'sdlRemoveTimer' only retires a callback; SDL's timer thread frees it shortly after. This
-- returns once that has happened, or at once when nothing is pending. It gives up after
-- half a second, and must not be called from a timer callback, as the timer thread is the
-- one doing the freeing.
sdlFlushRetiredTimers :: IO ()
sdlFlushRetiredTimers = do
  pending <- readIORef timerDrainPending
  when pending (wait (500 :: Int))
  where
    wait n
      | n <= 0 = pure ()
      | otherwise = do
          still <- readIORef timerDrainPending
          when still (threadDelay 1000 >> wait (n - 1))

{-# NOINLINE timerDrainPending #-}
timerDrainPending :: IORef Bool
timerDrainPending = unsafePerformIO (newIORef False)

-- | A zero-interval timer, registered whenever something is retired and nothing is going to
-- fire, so that 'drainRetiredTimers' runs on the timer thread all the same. One adapter per
-- process, never freed.
{-# NOINLINE timerDrainFun #-}
timerDrainFun :: FunPtr SDLTimerCallback
timerDrainFun = unsafePerformIO $ wrapSDLTimerCallback $ \_ _ _ -> do
  writeIORef timerDrainPending False   -- first: whoever retires from now on schedules its own drain
  drainRetiredTimers
  pure 0

scheduleTimerDrain :: IO ()
scheduleTimerDrain = do
  pending <- atomicModifyIORef' timerDrainPending (\p -> (True, p))
  when (not pending) $ do
    timerID <- sdlAddTimerRaw 0 timerDrainFun nullPtr
    when (timerID == 0) (writeIORef timerDrainPending False)   -- timers not initialized: the next callback drains
