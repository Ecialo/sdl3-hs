-- SDL/Dialog.hsc
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE DerivingStrategies #-}

#include <SDL3/SDL_dialog.h>

{-|
Module      : SDL.Dialog
Description : File dialog support for SDL
Copyright   : (c) Kyle Lukaszek, 2025
License     : BSD3

This module provides bindings to SDL's file dialog functionality, allowing applications
to present native GUI file selection dialogs to users. Supports open dialogs, save dialogs,
and folder selection dialogs with various customization options.

Note that launching file dialogs is non-blocking; control returns to the application
immediately and callbacks are used to handle user selections.
-}

module SDL3.Dialog
  ( -- * Types
    SDLDialogFileFilter(..)
  , SDLDialogFileCallback
  , SDLFileDialogType(..)
  , pattern SDL_FILEDIALOG_OPENFILE
  , pattern SDL_FILEDIALOG_SAVEFILE
  , pattern SDL_FILEDIALOG_OPENFOLDER

    -- * Dialog Functions
  , sdlShowOpenFileDialog
  , sdlShowSaveFileDialog
  , sdlShowOpenFolderDialog
  , sdlShowFileDialogWithProperties

    -- * Filters
  , newDialogFilters
  , freeDialogFilters

    -- * Property Constants
  , sdlPropFileDialogFiltersPointer
  , sdlPropFileDialogNfiltersNumber
  , sdlPropFileDialogWindowPointer
  , sdlPropFileDialogLocationString
  , sdlPropFileDialogManyBoolean
  , sdlPropFileDialogTitleString
  , sdlPropFileDialogAcceptString
  , sdlPropFileDialogCancelString
  ) where

import Control.Monad (forM_, zipWithM_)
import Data.IORef
import Foreign
import Foreign.C.Types
import Foreign.C.String
import Foreign.Marshal.Array (mallocArray, pokeArray)
import SDL3.Video (SDLWindow(..)) -- Import the newtype
import SDL3.Properties (SDLPropertiesID)
import SDL3.Callback (SDLCallback)
import SDL3.Callback.Internal

-- | File filter entry for dialog windows.
--
-- Build a filter list for SDL with 'newDialogFilters' rather than @with@ or
-- @withArrayLen@: SDL requires the list to stay valid until the dialog's callback has
-- run, which is long after the call that shows the dialog returns, and the 'poke' of the
-- 'Storable' instance cannot know when to free the copies it makes.
data SDLDialogFileFilter = SDLDialogFileFilter
  { filterName    :: String  -- ^ User-readable label for the filter
  , filterPattern :: String  -- ^ Semicolon-separated list of extensions
  }

instance Storable SDLDialogFileFilter where
  sizeOf _ = #{size SDL_DialogFileFilter}
  alignment _ = #{alignment SDL_DialogFileFilter}
  peek ptr = do
    namePtr <- #{peek SDL_DialogFileFilter, name} ptr
    patternPtr <- #{peek SDL_DialogFileFilter, pattern} ptr
    SDLDialogFileFilter
      <$> peekCString namePtr
      <*> peekCString patternPtr
  -- Use a different variable name for the pattern field's value
  poke ptr (SDLDialogFileFilter name pattern_) = do -- Renamed pattern to pattern_
    -- WARNING: This assumes ptr points to memory managed by 'with' or similar
    cname <- newCString name
    cpattern <- newCString pattern_ -- Use the renamed variable
    #{poke SDL_DialogFileFilter, name} ptr cname
    #{poke SDL_DialogFileFilter, pattern} ptr cpattern
    -- Note: If this struct is used long-term, the CStrings allocated here
    -- would need to be freed manually later, which poke doesn't handle.

-- | Callback type for file dialog results
type SDLDialogFileCallback =
  Ptr () ->              -- ^ userdata
  Ptr CString ->         -- ^ filelist (null-terminated array of strings)
  CInt ->                -- ^ selected filter index
  IO ()

-- | Types of file dialogs available
newtype SDLFileDialogType = SDLFileDialogType CInt
  deriving newtype (Show, Eq, Ord, Storable, Enum)

pattern SDL_FILEDIALOG_OPENFILE :: SDLFileDialogType
pattern SDL_FILEDIALOG_OPENFILE   = SDLFileDialogType #{const SDL_FILEDIALOG_OPENFILE}
pattern SDL_FILEDIALOG_SAVEFILE :: SDLFileDialogType
pattern SDL_FILEDIALOG_SAVEFILE   = SDLFileDialogType #{const SDL_FILEDIALOG_SAVEFILE}
pattern SDL_FILEDIALOG_OPENFOLDER :: SDLFileDialogType
pattern SDL_FILEDIALOG_OPENFOLDER = SDLFileDialogType #{const SDL_FILEDIALOG_OPENFOLDER}

-- | FFI import for SDL_ShowOpenFileDialog
foreign import ccall safe "SDL_ShowOpenFileDialog"
  c_sdlShowOpenFileDialog ::
    FunPtr SDLDialogFileCallback ->     -- ^ callback
    Ptr () ->                           -- ^ userdata
    Ptr SDLWindow ->                   -- ^ window (using opaque C type)
    Ptr SDLDialogFileFilter ->          -- ^ filters
    CInt ->                             -- ^ nfilters
    CString ->                          -- ^ default_location
    CBool ->                            -- ^ allow_many
    IO ()

-- | Allocate a filter list for a file dialog.
--
-- SDL requires the list to stay valid until the dialog's callback has run; free it then
-- with 'freeDialogFilters'. The list may be empty.
newDialogFilters :: [SDLDialogFileFilter] -> IO (Ptr SDLDialogFileFilter, CInt)
newDialogFilters filters = do
  let n = length filters
  arr <- mallocArray n
  zipWithM_ (pokeFilter arr) [0 ..] filters
  pure (arr, fromIntegral n)
  where
    pokeFilter arr i (SDLDialogFileFilter name pattern_) = do
      cname <- newCString name
      cpattern <- newCString pattern_
      #{poke SDL_DialogFileFilter, name} (arr `advancePtr` i) cname
      #{poke SDL_DialogFileFilter, pattern} (arr `advancePtr` i) cpattern

-- | Free a filter list allocated with 'newDialogFilters'.
freeDialogFilters :: Ptr SDLDialogFileFilter -> CInt -> IO ()
freeDialogFilters arr nfilters = do
  forM_ [0 .. fromIntegral nfilters - 1 :: Int] $ \i -> do
    let p = arr `advancePtr` i
    namePtr <- #{peek SDL_DialogFileFilter, name} p
    patternPtr <- #{peek SDL_DialogFileFilter, pattern} p
    free namePtr
    free patternPtr
  free arr

-- | Wrap a dialog callback: SDL calls it once. Filters given here are freed right after the
-- user's callback returns, and the callback itself is released.
dialogCallback :: Maybe (Ptr SDLDialogFileFilter, CInt) -> SDLDialogFileCallback
               -> IO (SDLCallback SDLDialogFileCallback)
dialogCallback filters user = do
  self <- newIORef nullFunPtr
  fst <$> withNewCallback Nothing nullPtr
    (\slot -> do
        p <- mkDialogFileCallback $ \ud filelist index -> do
          fun <- readIORef self
          retireCallback (SDLCallback fun slot Nothing nullPtr)   -- one-shot
          runCallback slot "file dialog" (pure ()) (user ud filelist index)
          mapM_ (uncurry freeDialogFilters) filters
        writeIORef self (castFunPtr p)
        pure p)
    (\_ _ -> pure ())

foreign import ccall "wrapper"
  mkDialogFileCallback :: SDLDialogFileCallback -> IO (FunPtr SDLDialogFileCallback)

-- | Show an open file dialog (SDL_ShowOpenFileDialog).
--
-- The call returns at once; the callback runs later, once, with the files chosen (a null
-- list if the dialog was cancelled or failed). The filters are copied and kept alive until
-- then, as SDL requires. The callback is released by the library; if it throws, the
-- exception is logged.
sdlShowOpenFileDialog ::
    SDLDialogFileCallback ->        -- ^ callback
    Ptr () ->                       -- ^ userdata
    Maybe SDLWindow ->              -- ^ Optional window
    [SDLDialogFileFilter] ->        -- ^ filters
    Maybe String ->                 -- ^ Optional default location
    Bool ->                         -- ^ allow_many
    IO ()
sdlShowOpenFileDialog callback userdata mWindow filters mDefaultLoc allowMany = do
  (filterPtr, nfilters) <- newDialogFilters filters
  cb <- dialogCallback (Just (filterPtr, nfilters)) callback
  let windowPtr = maybe nullPtr (\(SDLWindow p) -> p) mWindow
  maybeWith withCString mDefaultLoc $ \cDefaultLoc ->
    c_sdlShowOpenFileDialog (cbPtr cb) userdata windowPtr filterPtr nfilters cDefaultLoc (fromBool allowMany)

-- | FFI import for SDL_ShowSaveFileDialog
foreign import ccall safe "SDL_ShowSaveFileDialog"
  c_sdlShowSaveFileDialog ::
    FunPtr SDLDialogFileCallback ->     -- ^ callback
    Ptr () ->                           -- ^ userdata
    Ptr SDLWindow ->                   -- ^ window (using opaque C type)
    Ptr SDLDialogFileFilter ->          -- ^ filters
    CInt ->                             -- ^ nfilters
    CString ->                          -- ^ default_location
    IO ()

-- | Show a save file dialog (SDL_ShowSaveFileDialog). Behaves like 'sdlShowOpenFileDialog'.
sdlShowSaveFileDialog ::
    SDLDialogFileCallback ->
    Ptr () ->
    Maybe SDLWindow ->
    [SDLDialogFileFilter] ->
    Maybe String ->
    IO ()
sdlShowSaveFileDialog callback userdata mWindow filters mDefaultLoc = do
  (filterPtr, nfilters) <- newDialogFilters filters
  cb <- dialogCallback (Just (filterPtr, nfilters)) callback
  let windowPtr = maybe nullPtr (\(SDLWindow p) -> p) mWindow
  maybeWith withCString mDefaultLoc $ \cDefaultLoc ->
    c_sdlShowSaveFileDialog (cbPtr cb) userdata windowPtr filterPtr nfilters cDefaultLoc

-- | FFI import for SDL_ShowOpenFolderDialog
foreign import ccall safe "SDL_ShowOpenFolderDialog"
  c_sdlShowOpenFolderDialog ::
    FunPtr SDLDialogFileCallback ->     -- ^ callback
    Ptr () ->                           -- ^ userdata
    Ptr SDLWindow ->                   -- ^ window (using opaque C type)
    CString ->                          -- ^ default_location
    CBool ->                            -- ^ allow_many (Added based on example, check SDL header)
    IO ()

-- | Show a folder selection dialog (SDL_ShowOpenFolderDialog). Behaves like
-- 'sdlShowOpenFileDialog', without filters.
sdlShowOpenFolderDialog ::
    SDLDialogFileCallback ->
    Ptr () ->
    Maybe SDLWindow ->
    Maybe String ->
    Bool ->
    IO ()
sdlShowOpenFolderDialog callback userdata mWindow mDefaultLoc allowMany = do
  cb <- dialogCallback Nothing callback
  let windowPtr = maybe nullPtr (\(SDLWindow p) -> p) mWindow
  maybeWith withCString mDefaultLoc $ \cDefaultLoc ->
    c_sdlShowOpenFolderDialog (cbPtr cb) userdata windowPtr cDefaultLoc (fromBool allowMany)

-- | FFI import for SDL_ShowFileDialogWithProperties
foreign import ccall safe "SDL_ShowFileDialogWithProperties"
  c_sdlShowFileDialogWithProperties ::
    CInt ->                             -- ^ type
    FunPtr SDLDialogFileCallback ->     -- ^ callback
    Ptr () ->                           -- ^ userdata
    SDLPropertiesID ->                  -- ^ props
    IO ()

-- | Show a file dialog using properties (SDL_ShowFileDialogWithProperties).
--
-- Filters set through 'sdlPropFileDialogFiltersPointer' are the caller's responsibility:
-- allocate them with 'newDialogFilters' and free them in the callback. The callback is
-- released by the library; if it throws, the exception is logged.
sdlShowFileDialogWithProperties ::
    SDLFileDialogType ->                -- ^ Dialog type
    SDLDialogFileCallback ->            -- ^ callback
    Ptr () ->                           -- ^ userdata
    SDLPropertiesID ->                  -- ^ Properties ID
    IO ()
sdlShowFileDialogWithProperties dialogType callback userdata props = do
  cb <- dialogCallback Nothing callback
  c_sdlShowFileDialogWithProperties
    (fromIntegral $ fromEnum dialogType) -- Convert SDLFileDialogType to CInt
    (cbPtr cb)
    userdata
    props

-- Property constants (using const_str for safety)
sdlPropFileDialogFiltersPointer = #{const_str SDL_PROP_FILE_DIALOG_FILTERS_POINTER}
sdlPropFileDialogNfiltersNumber = #{const_str SDL_PROP_FILE_DIALOG_NFILTERS_NUMBER}
sdlPropFileDialogWindowPointer = #{const_str SDL_PROP_FILE_DIALOG_WINDOW_POINTER}
sdlPropFileDialogLocationString = #{const_str SDL_PROP_FILE_DIALOG_LOCATION_STRING}
sdlPropFileDialogManyBoolean = #{const_str SDL_PROP_FILE_DIALOG_MANY_BOOLEAN}
sdlPropFileDialogTitleString = #{const_str SDL_PROP_FILE_DIALOG_TITLE_STRING}
sdlPropFileDialogAcceptString = #{const_str SDL_PROP_FILE_DIALOG_ACCEPT_STRING}
sdlPropFileDialogCancelString = #{const_str SDL_PROP_FILE_DIALOG_CANCEL_STRING}
