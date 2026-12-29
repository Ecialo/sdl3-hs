import Control.Monad (when)
import Foreign.Ptr (nullPtr)
import SDL3

main :: IO ()
main = do
  -- Measure elapsed time
  start <- sdlGetTicks
  sdlDelay 1000 -- Wait 1 second
  end <- sdlGetTicks
  sdlLog $ "Elapsed time: " ++ show (end - start) ++ " ms"

  -- Add a timer callback
  let callback :: SDLTimerCallback
      callback _ timerID interval = do
        sdlLog $ "Timer " ++ show timerID ++ " fired after " ++ show interval ++ " ms"
        return 0 -- Stop the timer after one run
  added <- sdlAddTimer 500 callback nullPtr
  case added of
    Nothing -> sdlLog "Could not add the timer"
    Just timer -> do
      sdlLog $ "Timer added: " ++ show timer
      sdlDelay 1000 -- Wait to see the timer fire
      -- The callback stopped the timer itself, so SDL no longer knows it.
      sdlRemoveTimer timer >>= \removed -> sdlLog $ "sdlRemoveTimer: " ++ show removed
      sdlQuit
