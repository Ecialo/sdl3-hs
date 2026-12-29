{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ScopedTypeVariables #-}
-- | Regression tests for the lifecycle of SDL callbacks: every adapter handed to SDL is
-- released at a moment when SDL cannot call it any more, removal really removes, and an
-- exception in a callback does not take the process down.
--
-- Headless: needs no display. Exits with a non-zero status if a check fails.
module Main (main) where

import Control.Concurrent (forkIO, newEmptyMVar, putMVar, threadDelay, tryTakeMVar)
import Control.Exception (SomeException, throwIO, try)
import Control.Monad (forM, forM_, unless, void, when)
import Data.IORef
import Data.Word (Word32)
import Foreign.C.Types (CBool (..), CSize (..))
import Foreign.Marshal.Alloc (allocaBytes)
import Foreign.Ptr
import Foreign.Storable (poke, pokeByteOff)
import System.Exit (exitFailure, exitSuccess)
import System.IO (BufferMode (LineBuffering), hSetBuffering, stdout)
import System.Mem (performMajorGC)
import System.Timeout (timeout)
import SDL3

-- The library's Storable SDLEvent has no poke, so a user event is built by hand.
foreign import ccall "SDL_PushEvent" c_pushEvent :: Ptr () -> IO CBool

data Check = Check String (IO (Maybe String))

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
  -- Headless drivers: the tests exercise the callback machinery, not the hardware.
  _ <- sdlSetHint sdlHintAudioDriver "dummy"
  _ <- sdlSetHint sdlHintVideoDriver "dummy"
  ok <- sdlInit [SDL_INIT_EVENTS, SDL_INIT_AUDIO, SDL_INIT_VIDEO]
  unless ok $ putStrLn "FAIL: SDL_Init" >> exitFailure
  let checks =
        [ Check "timer: add and remove release the adapter" timerAddRemove
        , Check "timer: a callback that stops itself releases the adapter" timerSelfStopping
        , Check "timer: removing a stopped timer reports False" timerRemoveStopped
        , Check "timer: removing a timer as it fires does not crash" timerRemoveWhileFiring
        , Check "timer: exception is contained and stops the timer" timerException
        , Check "event watch: gone after sdlRemoveEventWatch" watchRemoved
        , Check "event watch: exception is contained" watchException
        , Check "event filter: replacing and clearing release the adapters" filterReplaced
        , Check "sdlFilterEvents releases its filter" filterEventsReleased
        , Check "hint watch: gone after sdlRemoveHintCallback" hintRemoved
        , Check "hint watch: unset hint arrives as Nothing" hintUnsetIsNull
        , Check "sdlRunOnMainThread releases its callback" runOnMainThreadReleased
        , Check "audio stream: replaced and destroyed callbacks are released" audioStreamReleased
        , Check "audio: completed no-copy buffers are released" audioNoCopyReleased
        , Check "mouse transform: replaced and cleared adapters are released" mouseTransformReleased
        , Check "clipboard: replaced and cleared callbacks are released" clipboardReleased
#ifndef mingw32_HOST_OS
        , Check "file dialog: a declined dialog releases callback and filters" dialogReleased
#endif
          -- Last: it shuts SDL down.
        , Check "quit: sdlQuit returns right after a timer was removed" quitAfterRemove
        ]
  failures <- fmap concat $ forM checks $ \(Check name body) -> do
    r <- timeout (120 * 1000 * 1000) body
    let outcome = case r of
          Nothing       -> Just "(timed out)"
          Just Nothing  -> Nothing
          Just (Just msg) -> Just msg
    putStrLn $ maybe ("PASS " ++ name) (("FAIL " ++ name) ++) outcome
    pure (maybe [] pure outcome)
  live <- callbackLiveCount
  putStrLn ("live callback adapters at exit: " ++ show live)
  if null failures && live == 0
    then putStrLn "ALL PASSED" >> exitSuccess
    else putStrLn "FAILED" >> exitFailure

-- | Poll until the condition holds; 'False' after about five seconds.
waitFor :: IO Bool -> IO Bool
waitFor cond = go (500 :: Int)
  where
    go n
      | n <= 0 = pure False
      | otherwise = do
          ok <- cond
          if ok then pure True else threadDelay 10000 >> go (n - 1)

-- | Let GC-run finalizers do their work, for the callbacks SDL gives no synchronisation for.
collectGarbage :: IO ()
collectGarbage = performMajorGC >> threadDelay 200000

assertLive :: Int -> IO (Maybe String)
assertLive expected = do
  n <- callbackLiveCount
  pure $ if n <= expected then Nothing else Just ("live adapters: " ++ show n ++ ", expected at most " ++ show expected)

pushUserEvent :: IO ()
pushUserEvent = do
  etype <- sdlRegisterEvents 1
  allocaBytes 128 $ \ev -> do
    pokeByteOff ev 0 (etype :: Word32)
    void (c_pushEvent ev)

------------------------------------------------------------------------
-- Timers

timerAddRemove :: IO (Maybe String)
timerAddRemove = do
  forM_ [1 .. 100000 :: Int] $ \_ -> do
    added <- sdlAddTimer 1 (\_ _ _ -> pure 0) nullPtr
    forM_ added sdlRemoveTimer
  freed <- waitFor ((<= 1) <$> callbackLiveCount)
  pure $ if freed then Nothing else Just "adapters were not freed on the timer thread"

timerSelfStopping :: IO (Maybe String)
timerSelfStopping = do
  forM_ [1 .. 100000 :: Int] $ \_ -> void (sdlAddTimer 1 (\_ _ _ -> pure 0) nullPtr)
  freed <- waitFor ((<= 1) <$> callbackLiveCount)
  pure $ if freed then Nothing else Just "adapters were not freed on the timer thread"

timerRemoveStopped :: IO (Maybe String)
timerRemoveStopped = do
  added <- sdlAddTimer 1 (\_ _ _ -> pure 0) nullPtr
  case added of
    Nothing -> pure (Just "sdlAddTimer failed")
    Just timer -> do
      threadDelay 50000
      removed <- sdlRemoveTimer timer
      pure $ if removed then Just "SDL still knew the timer" else Nothing

timerRemoveWhileFiring :: IO (Maybe String)
timerRemoveWhileFiring = do
  fired <- newIORef (0 :: Int)
  forM_ [1 .. 2000 :: Int] $ \_ -> do
    added <- sdlAddTimer 1 (\_ _ _ -> modifyIORef' fired (+ 1) >> threadDelay 500 >> pure 1) nullPtr
    threadDelay 900
    forM_ added sdlRemoveTimer
    threadDelay 600
  -- Getting here at all is the check: freeing right after SDL_RemoveTimer dies with SIGSEGV
  -- or an RTS internal error within a few thousand iterations of this.
  n <- readIORef fired
  pure $ if n > 0 then Nothing else Just "the timer never fired; the race was not exercised"

timerException :: IO (Maybe String)
timerException = do
  calls <- newIORef (0 :: Int)
  added <- sdlAddTimer 10 (\_ _ _ -> modifyIORef' calls (+ 1) >> throwIO (userError "boom")) nullPtr
  case added of
    Nothing -> pure (Just "sdlAddTimer failed")
    Just timer -> do
      threadDelay 200000
      removed <- sdlRemoveTimer timer
      n <- readIORef calls
      pure $ if n == 1 && not removed
               then Nothing
               else Just ("callback ran " ++ show n ++ " times, SDL still knew it: " ++ show removed)

------------------------------------------------------------------------
-- Events

watchRemoved :: IO (Maybe String)
watchRemoved = do
  fired <- newIORef (0 :: Int)
  watch <- sdlAddEventWatch (\_ _ -> modifyIORef' fired (+ 1) >> pure True) nullPtr
  case watch of
    Nothing -> pure (Just "sdlAddEventWatch failed")
    Just w -> do
      sdlRemoveEventWatch w
      pushUserEvent
      n <- readIORef fired
      live <- assertLive 0
      pure $ if n == 0 then live else Just ("fired " ++ show n ++ " times after removal")

watchException :: IO (Maybe String)
watchException = do
  fired <- newIORef (0 :: Int)
  watch <- sdlAddEventWatch (\_ _ -> modifyIORef' fired (+ 1) >> throwIO (userError "boom")) nullPtr
  case watch of
    Nothing -> pure (Just "sdlAddEventWatch failed")
    Just w -> do
      r <- try pushUserEvent :: IO (Either SomeException ())
      sdlRemoveEventWatch w
      n <- readIORef fired
      live <- assertLive 0
      pure $ case r of
        Left e -> Just ("the exception escaped into the caller: " ++ show e)
        Right () | n /= 1 -> Just ("fired " ++ show n ++ " times")
                 | otherwise -> live

filterReplaced :: IO (Maybe String)
filterReplaced = do
  forM_ [1 .. 10000 :: Int] $ \_ -> void (sdlSetEventFilter (\_ _ -> pure True) nullPtr)
  sdlClearEventFilter
  assertLive 0

filterEventsReleased :: IO (Maybe String)
filterEventsReleased = do
  forM_ [1 .. 10000 :: Int] $ \_ -> sdlFilterEvents (\_ _ -> pure True) nullPtr
  assertLive 0

------------------------------------------------------------------------
-- Hints

hintRemoved :: IO (Maybe String)
hintRemoved = do
  fired <- newIORef (0 :: Int)
  watch <- sdlAddHintCallback "sdl3-hs.test.hint" (\_ _ _ _ -> modifyIORef' fired (+ 1)) nullPtr
  case watch of
    Nothing -> pure (Just "sdlAddHintCallback failed")
    Just w -> do
      sdlRemoveHintCallback w
      _ <- sdlSetHint "sdl3-hs.test.hint" "1"
      _ <- sdlSetHint "sdl3-hs.test.hint" "2"
      n <- readIORef fired
      live <- assertLive 0
      pure $ if n == 1 then live else Just ("fired " ++ show n ++ " times in total, expected 1")

hintUnsetIsNull :: IO (Maybe String)
hintUnsetIsNull = do
  seen <- newIORef (Just "", Just "")
  watch <- sdlAddHintCallback "some.unset.hint" (\_ _ old new -> writeIORef seen (old, new)) nullPtr
  forM_ watch sdlRemoveHintCallback
  (old, new) <- readIORef seen
  pure $ if old == Nothing && new == Nothing then Nothing else Just ("got " ++ show (old, new))

------------------------------------------------------------------------
-- Main thread, audio, mouse

runOnMainThreadReleased :: IO (Maybe String)
runOnMainThreadReleased = do
  done <- newEmptyMVar
  _ <- forkIO $ do
    forM_ [1 .. 20000 :: Int] $ \_ -> void (sdlRunOnMainThread (\_ -> pure ()) nullPtr True)
    putMVar done ()
  let pump = do
        sdlPumpEvents
        finished <- tryTakeMVar done
        case finished of
          Nothing -> sdlDelay 1 >> pump
          Just () -> pure ()
  pump
  assertLive 0

testSpec :: SDLAudioSpec
testSpec = SDLAudioSpec SDL_AUDIO_F32 1 8000

audioStreamReleased :: IO (Maybe String)
audioStreamReleased = do
  stream <- sdlCreateAudioStream testSpec testSpec
  case stream of
    Nothing -> pure (Just "sdlCreateAudioStream failed")
    Just st -> do
      forM_ [1 .. 10000 :: Int] $ \_ ->
        void (sdlSetAudioStreamGetCallback st (Just (\_ _ _ _ -> pure (), nullPtr)))
      void (sdlSetAudioStreamPutCallback st (Just (\_ _ _ _ -> pure (), nullPtr)))
      sdlDestroyAudioStream st
      assertLive 0

audioNoCopyReleased :: IO (Maybe String)
audioNoCopyReleased = do
  stream <- sdlCreateAudioStream testSpec testSpec
  case stream of
    Nothing -> pure (Just "sdlCreateAudioStream failed")
    Just st -> do
      -- A zero-length buffer completes at once: SDL calls the callback inside the call,
      -- without looking at the buffer.
      forM_ [1 .. 1000 :: Int] $ \_ ->
        void (sdlPutAudioStreamDataNoCopy st (nullPtr `plusPtr` 16) 0 (\_ -> pure ()) nullPtr)
      collectGarbage
      sdlDestroyAudioStream st
      assertLive 0

mouseTransformReleased :: IO (Maybe String)
mouseTransformReleased = do
  forM_ [1 .. 1000 :: Int] $ \_ ->
    void (sdlSetRelativeMouseTransform (Just (\_ _ _ _ _ _ -> pure ())) nullPtr)
  void (sdlSetRelativeMouseTransform Nothing nullPtr)
  collectGarbage
  assertLive 0

------------------------------------------------------------------------
-- Clipboard, dialogs

clipboardReleased :: IO (Maybe String)
clipboardReleased = do
  let provide _ _ size = poke size (1 :: CSize) >> pure nullPtr
  forM_ [1 .. 1000 :: Int] $ \_ ->
    void (sdlSetClipboardData provide (\_ -> pure ()) nullPtr ["text/plain"])
  _ <- sdlClearClipboardData
  assertLive 0

dialogReleased :: IO (Maybe String)
dialogReleased = do
  -- A driver hint makes every platform backend decline at once and answer with no files.
  _ <- sdlSetHint sdlHintFileDialogDriver "disabled"
  answered <- newIORef (0 :: Int)
  forM_ [1 .. 1000 :: Int] $ \_ ->
    sdlShowOpenFileDialog
      (\_ files _ -> when (files == nullPtr) (modifyIORef' answered (+ 1)))
      nullPtr Nothing [SDLDialogFileFilter "Text" "txt"] Nothing True
  collectGarbage
  live <- assertLive 0
  n <- readIORef answered
  pure $ if n == 1000 then live else Just ("answered " ++ show n ++ " times, expected 1000")

-- | SDL_Quit joins the timer thread, which may be entering a callback: with the capability of
-- the quitting thread held, that never finishes. Before the drain timer existed this was a
-- rare race; removing a timer right before quitting made it certain.
quitAfterRemove :: IO (Maybe String)
quitAfterRemove = do
  added <- sdlAddTimer 1000 (\_ _ _ -> pure 0) nullPtr
  forM_ added sdlRemoveTimer
  sdlQuit
  pure Nothing
