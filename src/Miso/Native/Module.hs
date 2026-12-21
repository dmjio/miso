-----------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Miso.Native.Module
-- Copyright   :  (C) 2016-2026 David M. Johnson
-- License     :  BSD3-style (see the file LICENSE)
-- Maintainer  :  David M. Johnson <code@dmj.io>
-- Stability   :  experimental
-- Portability :  non-portable
--
-- Bindings to Lynx <https://lynxjs.org/guide/use-native-modules.html native modules>.
--
-- Native modules are exposed to JavaScript through a single global
-- @NativeModules@ object and support two call shapes:
--
--   * __synchronous / void__ — @NativeModules.\<module\>.\<method\>(args…)@
--   * __asynchronous__ — @NativeModules.\<module\>.\<method\>(args…, callback)@,
--     where the native side invokes @callback@ with the result.
--
-- __N.B.__ Per the Lynx documentation, native modules can /only/ be used on the
-- background thread (BTS). These are plain 'IO' actions, so the caller is
-- responsible for running them on the BTS — e.g. from the @update@ of an action
-- dispatched to the BTS with 'Miso.Effect.runOnBG', or a background-thread
-- subscription.
--
-- @since 1.13.0.0
----------------------------------------------------------------------------
module Miso.Native.Module
  ( -- * Combinators
    callNativeModule
  , callNativeModuleWith
    -- * Low-level handles
  , nativeModules
  , getNativeModule
  ) where
----------------------------------------------------------------------------
import           Control.Monad (void, unless, when)
import           Control.Concurrent.MVar (newMVar, modifyMVar)
----------------------------------------------------------------------------
import           Miso.DSL
import           Miso.FFI (consoleError, onBTS)
import           Miso.JSON
  ( Value, FromJSON, fromJSON, Result(..), toJSVal_Value, fromJSVal_Value )
import           Miso.String (MisoString, ms)
----------------------------------------------------------------------------
-- | The global Lynx @NativeModules@ object.
--
-- __N.B.__ only available on the background thread (BTS); @undefined@ on the
-- main thread.
--
-- Lynx core hands @NativeModules@ to bundle code as a scoped variable, and
-- not every host also publishes it on @globalThis@ (Lynxtron 0.0.34 does
-- not). When the global is missing, fall back to what it wraps:
-- @lynx.getNativeApp().nativeModuleProxy@.
nativeModules :: IO JSVal
nativeModules = do
  global_ <- jsg "NativeModules"
  missing <- isUndefined global_
  -- @lynx.getNativeApp@ is not a function on the main thread
  bts     <- onBTS
  if missing && bts
    then (jsg "lynx" # "getNativeApp" $ ()) ! ("nativeModuleProxy" :: MisoString)
    else pure global_
----------------------------------------------------------------------------
-- | Look up a native module by name: @NativeModules.\<name\>@.
--
-- __N.B.__ only available on the background thread (BTS); @undefined@ on the
-- main thread.
getNativeModule :: MisoString -> IO JSVal
getNativeModule name = do
  modules <- nativeModules
  none    <- absent modules
  if none then pure modules else modules ! name
----------------------------------------------------------------------------
-- | Invoke a synchronous (void-returning) native-module method.
--
-- > callNativeModule "NativeLocalStorageModule" "setStorageItem"
-- >   [ String "myKey", String "myValue" ]
--
-- @NativeModules@ exists only on the background thread (BTS). On the main
-- thread this does nothing, so an effect that runs on both threads (a @mount@
-- action, say) makes the call once, from its background copy.
callNativeModule
  :: MisoString
  -- ^ Module name
  -> MisoString
  -- ^ Method name
  -> [Value]
  -- ^ Arguments
  -> IO ()
callNativeModule name method args = onBTS >>= \bts -> when bts $ do
  m      <- getNativeModule name
  undef  <- absent m
  -- A fire-and-forget call is otherwise silent: if the module isn't present
  -- the call throws and the failure vanishes. Surface it. Visible on device via
  -- 'Miso.Native.FFI.enableDebugging'.
  if undef
    then consoleError ("callNativeModule: NativeModules." <> name <> " is undefined")
    else do
      jsArgs <- traverse toJSVal_Value args
      void $ m # method $ jsArgs
----------------------------------------------------------------------------
-- | Invoke a callback-based native-module method. The native result is decoded
-- via 'FromJSON' and handed to the supplied continuation, which fires at most
-- once. It fires with @'Left' error@ if the module or the method is missing,
-- or the result fails to decode, so those failures cannot leave a caller
-- waiting (e.g. on an t'Control.Concurrent.MVar.MVar').
--
-- If the native method accepts the call and then never invokes its callback,
-- the continuation never fires: nothing on this side can tell that apart from
-- a slow reply.
--
-- > callNativeModuleWith "NativeLocalStorageModule" "getStorageItem"
-- >   [ String "myKey" ] (either (const Nothing) Just)
--
-- The callback is appended to @args@ automatically.
--
-- @NativeModules@ exists only on the background thread (BTS). On the main
-- thread this does nothing and the continuation never fires, as for
-- 'callNativeModule'.
callNativeModuleWith
  :: FromJSON result
  => MisoString
  -- ^ Module name
  -> MisoString
  -- ^ Method name
  -> [Value]
  -- ^ Arguments (callback appended automatically)
  -> (Either MisoString result -> IO ())
  -- ^ Continuation invoked at most once
  -> IO ()
callNativeModuleWith name method args k = onBTS >>= \bts -> when bts $ do
  -- Fire the continuation exactly once, from whichever path responds first: some
  -- Lynx native modules are callback-based (@method(args…, cb)@), others return
  -- the value synchronously (@method(args…) -> value@). We pass a callback AND
  -- inspect the synchronous return, guarding with a one-shot 'MVar' so a module
  -- that does both still yields a single 'k'.
  fired  <- newMVar False
  let once r = do
        already <- modifyMVar fired (\f -> pure (True, f))
        unless already (k r)
      failed msg = do
        consoleError ("callNativeModuleWith: " <> msg)
        once (Left msg)
      deliver jval = do
        result <- fromJSVal_Value jval
        case fromJSON <$> result of
          Just (Success x) -> once (Right x)
          Just (Error e)   -> failed (ms e)
          Nothing          -> failed "unreadable native result"
  -- Checked here because a JavaScript @TypeError@ raised through the FFI
  -- cannot be caught: it would end this thread without a word.
  m        <- getNativeModule name
  noModule <- absent m
  noMethod <- if noModule then pure True else absent =<< m ! method
  if noModule
    then failed ("NativeModules." <> name <> " is undefined")
    else if noMethod
    then failed ("NativeModules." <> name <> "." <> method <> " is undefined")
    else do
      jsArgs <- traverse toJSVal_Value args
      cb     <- toJSVal =<< asyncCallback1 deliver
      ret    <- m # method $ (jsArgs ++ [cb])
      -- If the module returned a usable value synchronously, deliver it now; if
      -- it returned @undefined@ (the async shape), leave delivery to the
      -- callback.
      noValue <- absent ret
      unless noValue (deliver ret)
----------------------------------------------------------------------------
-- | @undefined@ or @null@. Lynxtron's module proxy answers @null@ for a
-- module it does not have, where the @NativeModules@ global of the mobile
-- hosts answers @undefined@.
absent :: JSVal -> IO Bool
absent v = do
  undef <- isUndefined v
  if undef then pure True else isNull v
----------------------------------------------------------------------------
