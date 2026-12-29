module Main where

import Control.Monad (unless, when)
import Data.IORef
import Foreign.C.String (CString, peekCString)
import Foreign.C.Types (CInt (..))
import Foreign.Marshal.Array (peekArray0)
import Foreign.Ptr (Ptr, nullPtr)
import SDL3
import System.Exit (exitFailure, exitSuccess)

main :: IO ()
main = do
  -- Initialize SDL
  initSuccess <- sdlInit [SDL_INIT_VIDEO]
  unless initSuccess $ do
    sdlLog "Failed to initialize SDL!"
    exitFailure

  -- Create a window for our dialog
  maybeWindow <-
    sdlCreateWindow
      "SDL Dialog Example"
      800
      600
      [SDL_WINDOW_RESIZABLE]

  case maybeWindow of
    Nothing -> do
      sdlLog "Failed to create window!"
      sdlQuit
      exitFailure
    Just window -> do
      -- Define some file filters
      let filters =
            [ SDLDialogFileFilter
                { filterName = "Text Files",
                  filterPattern = "txt;doc;md"
                },
              SDLDialogFileFilter
                { filterName = "All Files",
                  filterPattern = "*"
                }
            ]

      -- Four dialogs are shown below; the program ends once all of them have answered.
      pending <- newIORef (4 :: Int)

      let dialogCallback :: Ptr () -> Ptr CString -> CInt -> IO ()
          dialogCallback _ filelist filterIndex = do
            if filelist == nullPtr
              then sdlLog "Dialog was cancelled or error occurred"
              else do
                -- Get the list of files
                files <- peekArray0 nullPtr filelist
                fileNames <- mapM peekCString files
                sdlLog $ "Selected files (filter index " ++ show filterIndex ++ "):"
                mapM_ (sdlLog . ("  - " ++)) fileNames
            modifyIORef' pending (subtract 1)

      -- Show different types of dialogs. Each call returns at once; the filters are copied
      -- and the callback is released by the library once it has run.
      sdlLog "\nShowing Open File Dialog..."
      sdlShowOpenFileDialog dialogCallback nullPtr (Just window) filters Nothing True

      sdlLog "\nShowing Save File Dialog..."
      sdlShowSaveFileDialog dialogCallback nullPtr (Just window) filters Nothing

      sdlLog "\nShowing Folder Dialog..."
      sdlShowOpenFolderDialog dialogCallback nullPtr (Just window) Nothing False

      -- Show a dialog with custom properties
      sdlLog "\nShowing Custom Dialog..."
      props <- sdlCreateProperties

      -- Set some custom properties
      _ <- sdlSetStringProperty props sdlPropFileDialogTitleString "Select a File"
      _ <- sdlSetStringProperty props sdlPropFileDialogAcceptString "Choose"
      _ <- sdlSetStringProperty props sdlPropFileDialogCancelString "Never Mind"

      sdlShowFileDialogWithProperties SDL_FILEDIALOG_OPENFILE dialogCallback nullPtr props

      -- Wait for the dialogs (at most 30 seconds), pumping events as dialogs need that
      let waitForDialogs 0 = sdlLog "Timed out waiting for the dialogs"
          waitForDialogs n = do
            left <- readIORef pending
            when (left > 0) $ do
              _ <- sdlPollEvent
              sdlDelay 100
              waitForDialogs (n - 1 :: Int)
      waitForDialogs 300

      sdlDestroyProperties props
      sdlDestroyWindow window
      sdlQuit
      exitSuccess
