{-# LANGUAGE ForeignFunctionInterface #-}
{-# OPTIONS_GHC -fno-warn-unused-top-binds #-}

-- SDL/Callback/Internal.hs
{-|
Module      : SDL3.Callback.Internal
Description : Machinery behind 'SDL3.Callback'. Not exposed to users of the library.
Copyright   : (c) Kyle Lukaszek, 2025
License     : BSD3

Internal Module
-}
module SDL3.Callback.Internal
  ( -- * Callback handles
    SDLCallback(..)
  , Slot(..)
  , callbackLiveCount
  , castCallback
  , newCallback
  , withNewCallback
    -- * Running callback bodies
  , runCallback
    -- * Releasing handles
  , releaseCallback
  , retireCallback
  , freeCallback
    -- * Slots holding "the one current callback"
  , CallbackCell
  , newCallbackCell
  , readCallbackCell
  , takeCallbackCell
  , swapCallbackCell
  , replaceCallback
  , replaceCallbackWith
    -- * Cells attached to SDL objects
    -- $cells
  , propertyCell
  , lookupPropertyCell
  , CellRegistry
  , newCellRegistry
  , registryCell
  , forgetCell
  , peekCStringMaybe
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (SomeException, mask_, try)
import Control.Monad (when)
import Data.IORef
import Data.Maybe (fromMaybe)
import qualified Foreign.Concurrent as Concurrent
import Foreign.C.String (CString, peekCString, withCString)
import Foreign.Ptr
import Foreign.StablePtr (StablePtr, castStablePtrToPtr, castPtrToStablePtr, deRefStablePtr, newStablePtr)
import System.IO.Unsafe (unsafePerformIO)
import SDL3.Properties (SDLPropertiesID, sdlGetPointerProperty, sdlSetPointerProperty)

-- | Bookkeeping for one adapter. @busy@ counts invocations currently inside the Haskell
-- wrapper; @claimed@ is set exactly once, by whoever is going to free the adapter.
data Slot = Slot !Int !Bool

-- | A Haskell function handed to SDL. The phantom type ties a handle to the SDL function
-- family it was made for, so a timer handle cannot be passed to @ sdlRemoveEventWatch @.
--
-- Keep the handle for as long as SDL may call the callback, and release it with the
-- matching @ sdlRemove* @ function. Dropping a handle does not release anything.
data SDLCallback a = SDLCallback
  { cbPtr  :: !(FunPtr a)     -- ^ the adapter handed to SDL
  , cbSlot :: !(IORef Slot)
  , cbTag  :: !(Maybe String) -- ^ what it was registered under, when SDL needs it to undo the registration
  , cbUser :: !(Ptr ())       -- ^ the userdata it was registered with
  }

instance Eq (SDLCallback a) where
  a == b = cbPtr a == cbPtr b

instance Show (SDLCallback a) where
  show c = "<SDL callback " ++ show (cbPtr c) ++ ">"

-- | Retag a handle. Only for wrappers that present a simpler handle type to the user.
castCallback :: SDLCallback a -> SDLCallback b
castCallback (SDLCallback p slot tag user) = SDLCallback (castFunPtr p) slot tag user

{-# NOINLINE liveCount #-}
liveCount :: IORef Int
liveCount = unsafePerformIO (newIORef 0)

-- | Number of callback adapters currently registered with SDL, process-wide. Meant for
-- leak checks: it returns to its earlier value once everything registered has been released.
callbackLiveCount :: IO Int
callbackLiveCount = readIORef liveCount

-- | Allocate an adapter. @mk@ wraps the user's function and receives the slot that
-- 'runCallback' keeps up to date. The caller is responsible for handing the result to SDL.
newCallback :: Maybe String -> Ptr () -> (IORef Slot -> IO (FunPtr a)) -> IO (SDLCallback a)
newCallback tag userdata mk = do
  slot <- newIORef (Slot 0 False)
  p <- mk slot
  _ <- atomicModifyIORef' liveCount (\n -> (n + 1, ()))
  pure (SDLCallback p slot tag userdata)

-- | Allocate an adapter and hand it to SDL. If @register@ reports failure, the caller
-- releases the adapter with 'releaseCallback'.
--
-- An asynchronous exception arriving during @register@ leaks the adapter on purpose. It is
-- delivered when the foreign call returns, at which point SDL may already hold the pointer,
-- and the result saying whether it does is lost with the exception. A leak is the only safe
-- outcome there.
withNewCallback :: Maybe String -> Ptr () -> (IORef Slot -> IO (FunPtr a))
                -> (SDLCallback a -> FunPtr a -> IO r) -> IO (SDLCallback a, r)
withNewCallback tag userdata mk register = mask_ $ do
  cb <- newCallback tag userdata mk
  r <- register cb (cbPtr cb)
  pure (cb, r)

-- | Run a callback body on SDL's behalf: exceptions are logged through @ SDL_LogCritical @
-- and turn into the result of the given fallback action instead of killing the process. Nothing may
-- propagate: an exception leaving an adapter invoked from one of SDL's threads aborts the
-- program, and one leaving an adapter re-entered on a Haskell thread resurfaces from that
-- thread's SDL call with SDL none the wiser.
runCallback :: IORef Slot -> String -> IO b -> IO b -> IO b
runCallback slot what fallback body = mask_ $ do
  -- Nothing in here is interruptible from outside: the callback runs in a thread of its
  -- own that no one can throw to, so the in-flight count is always restored.
  atomicModifyIORef' slot (\(Slot n c) -> (Slot (n + 1) c, ()))
  r <- try body
  atomicModifyIORef' slot (\(Slot n c) -> (Slot (n - 1) c, ()))
  case r of
    Right v -> pure v
    Left e -> do
      logCallbackException what e
      fallback

foreign import ccall safe "wrapper_SDL_LogCallbackException"
  c_logCallbackException :: CString -> IO ()

logCallbackException :: String -> SomeException -> IO ()
logCallbackException what e =
  withCString ("sdl3-hs: exception in " ++ what ++ " callback: " ++ show e) c_logCallbackException

-- | Release a callback SDL has been told not to invoke any more. The adapter is freed at
-- once, unless an invocation is still running: that can only be the caller's own (the
-- callback is removing itself), in which case a finalizer frees the adapter after the
-- next garbage collection, once the invocation has returned.
releaseCallback :: SDLCallback a -> IO ()
releaseCallback cb = mask_ $ do
  claimed <- claim cb
  when claimed $ do
    Slot n _ <- readIORef (cbSlot cb)
    if n == 0
      then freeCallback cb
      else scheduleFinalizer cb

-- | Like 'releaseCallback', but never frees at once: SDL has been told not to invoke the
-- callback, yet does not synchronise against a thread that may already be entering it.
-- The finalizer runs after the next garbage collection and waits for any invocation to
-- return before freeing.
retireCallback :: SDLCallback a -> IO ()
retireCallback cb = mask_ $ do
  claimed <- claim cb
  when claimed (scheduleFinalizer cb)

claim :: SDLCallback a -> IO Bool
claim cb = atomicModifyIORef' (cbSlot cb) (\(Slot n c) -> (Slot n True, not c))

scheduleFinalizer :: SDLCallback a -> IO ()
scheduleFinalizer cb = do
  _ <- Concurrent.newForeignPtr (castFunPtrToPtr (cbPtr cb)) finalize
  pure ()
  where
    finalize = do
      let waitIdle = do
            Slot n _ <- readIORef (cbSlot cb)
            when (n /= 0) (threadDelay 1000 >> waitIdle)
      waitIdle
      freeCallback cb

-- | Free the adapter unconditionally. Only for callers that know SDL cannot be inside it.
freeCallback :: SDLCallback a -> IO ()
freeCallback cb = mask_ $ do
  freeHaskellFunPtr (cbPtr cb)
  _ <- atomicModifyIORef' liveCount (\n -> (n - 1, ()))
  pure ()

-- | A place to keep the handle of the one callback installed in a given slot (an event
-- filter, a stream's get callback, the mouse transform, ...), so that installing a new
-- one can release the old.
newtype CallbackCell a = CallbackCell (IORef (Maybe a))

newCallbackCell :: IO (CallbackCell a)
newCallbackCell = CallbackCell <$> newIORef Nothing

readCallbackCell :: CallbackCell a -> IO (Maybe a)
readCallbackCell (CallbackCell r) = readIORef r

takeCallbackCell :: CallbackCell a -> IO (Maybe a)
takeCallbackCell (CallbackCell r) = atomicModifyIORef' r (\old -> (Nothing, old))

-- | Store a new value and return the previous one.
swapCallbackCell :: CallbackCell a -> Maybe a -> IO (Maybe a)
swapCallbackCell (CallbackCell r) new = atomicModifyIORef' r (\old -> (new, old))

-- | Install a callback with @install@, remember it in the cell, then release the callback
-- it replaced. @install@ receives the raw pointer, or a null pointer to clear the slot.
replaceCallback :: CallbackCell (SDLCallback a) -> Maybe (SDLCallback a) -> (FunPtr a -> IO r) -> IO r
replaceCallback = replaceCallbackWith releaseCallback

replaceCallbackWith :: (SDLCallback a -> IO ()) -> CallbackCell (SDLCallback a) -> Maybe (SDLCallback a) -> (FunPtr a -> IO r) -> IO r
replaceCallbackWith release cell new install = do
  r <- install (maybe nullFunPtr cbPtr new)
  old <- swapCallbackCell cell new
  mapM_ release old
  pure r

-- $cells
--
-- When SDL offers no way to ask which callback is installed, the library remembers the
-- handle itself: in the object's properties where it has some ('propertyCell'), otherwise
-- in a 'CellRegistry' keyed by SDL's identifier for the object. Either way a callback that
-- is still installed when its object goes away has to be released by the function that
-- destroys the object.

-- | The cell stored in an SDL object's properties under the given key, created on first
-- use. The cell is referenced through a 'StablePtr'; when the object goes away SDL drops
-- the property, so a callback still installed there must be released before that.
propertyCell :: SDLPropertiesID -> String -> IO (CallbackCell a)
propertyCell props key = do
  existing <- lookupPropertyCell props key
  case existing of
    Just cell -> pure cell
    Nothing -> do
      cell <- newCallbackCell
      sp <- newStablePtr cell
      _ <- sdlSetPointerProperty props key (castStablePtrToPtr sp)
      -- Another thread may have won the race; whatever is stored now is the cell to use.
      fromMaybe cell <$> lookupPropertyCell props key

lookupPropertyCell :: SDLPropertiesID -> String -> IO (Maybe (CallbackCell a))
lookupPropertyCell props key = withCString key $ \ckey -> do
  stored <- sdlGetPointerProperty props key nullPtr
  if stored == nullPtr
    then pure Nothing
    else Just <$> deRefStablePtr (castPtrToStablePtr stored)

-- | Cells for SDL objects that have no properties, keyed by the identifier SDL uses for them.
newtype CellRegistry k a = CellRegistry (IORef [(k, CallbackCell a)])

newCellRegistry :: IO (CellRegistry k a)
newCellRegistry = CellRegistry <$> newIORef []

registryCell :: Eq k => CellRegistry k a -> k -> IO (CallbackCell a)
registryCell (CellRegistry r) key = do
  cell <- lookup key <$> readIORef r
  case cell of
    Just c -> pure c
    Nothing -> do
      c <- newCallbackCell
      -- Keep the first cell registered under the key, whoever created it.
      atomicModifyIORef' r (\entries -> ((key, c) : entries, ()))
      entries <- readIORef r
      pure (maybe c id (lookup key entries))

-- | Drop the cell registered for @key@ and return its content.
forgetCell :: Eq k => CellRegistry k a -> k -> IO (Maybe a)
forgetCell (CellRegistry r) key = do
  removed <- atomicModifyIORef' r (\entries ->
    case lookup key entries of
      Nothing  -> (entries, Nothing)
      Just old -> (filter ((/= key) . fst) entries, Just old))
  maybe (pure Nothing) takeCallbackCell removed

-- | Read a C string that SDL may leave NULL.
peekCStringMaybe :: CString -> IO (Maybe String)
peekCStringMaybe cstr
  | cstr == nullPtr = pure Nothing
  | otherwise = Just <$> peekCString cstr
