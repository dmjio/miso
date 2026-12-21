-----------------------------------------------------------------------------
{-# LANGUAGE OverloadedStrings #-}
-----------------------------------------------------------------------------
-- |
-- Module      :  Miso.Native.Lynxtron
-- Copyright   :  (C) 2016-2026 David M. Johnson
-- License     :  BSD3-style (see the file LICENSE)
-- Maintainer  :  David M. Johnson <code@dmj.io>
-- Stability   :  experimental
-- Portability :  non-portable
--
-- Bindings to the <https://github.com/lynx-family/lynxtron Lynxtron> desktop
-- host. Lynxtron is Electron with the Chromium half replaced by Lynx: a Node.js
-- __main process__ (@app@, @LynxWindow@, @Menu@, @Tray@, @dialog@, …) hosts
-- ordinary @.lynx.bundle@s as windows. The bundle miso already produces for
-- iOS \/ Android (see @mkLynxBundle@) loads unchanged; this module covers the
-- one thing that is Lynxtron-specific — the __card ↔ Node bridge__.
--
-- Four channels exist, all on the background thread (BTS):
--
-- +--------------------+-----------------------------------+----------------------------------------------------+
-- | Direction          | Haskell (card, BTS)               | Node (main process)                                |
-- +====================+===================================+====================================================+
-- | card → node, reply | 'invokeNode'                      | @lynxBridge.handle(name, (ev, args) => result)@    |
-- +--------------------+-----------------------------------+----------------------------------------------------+
-- | card → node, fire  | 'sendNode'                        | @lynxBridge.on(name, (args) => …)@                 |
-- +--------------------+-----------------------------------+----------------------------------------------------+
-- | node → card, event | 'nodeEventSub'                    | @win.sendGlobalEvent(name, payload)@               |
-- +--------------------+-----------------------------------+----------------------------------------------------+
-- | node → card, API   | 'callExposed'                     | preload: @contextBridge.exposeInLynxBTS({ f })@    |
-- +--------------------+-----------------------------------+----------------------------------------------------+
--
-- The bridge lives on the BTS @NativeModules@ object, so — like everything in
-- "Miso.Native.Module" — these are plain 'IO' actions that must run on the
-- BTS: from the @update@ of a BTS handler (@event . static@), an 'Miso.Effect.io_',
-- or a background-thread subscription. An effect that runs on both threads (a
-- @mount@ action, say) is safe: on the main thread these do nothing, the
-- continuation-passing ones never call back, and 'callExposed',
-- 'callExposedRaw' and 'getExposed' answer 'Left'. When the bridge is missing (e.g. the same bundle on a mobile host),
-- 'invokeNode', 'callExposed' and their variants answer with 'Left', and
-- 'sendNode' logs to the console and does nothing.
--
-- Failures are reported as values because they cannot be caught: a JavaScript
-- error raised through miso's FFI ends the Haskell thread it reaches.
--
-- @since 1.16.0.0
----------------------------------------------------------------------------
module Miso.Native.Lynxtron
  ( -- * Card → Node
    invokeNode
  , invokeNodeTimeout
  , sendNode
    -- * Node → Card
  , nodeEventSub
  , nodeEventSubArgs
    -- * Preload API
  , callExposed
  , callExposedWith
  , callExposedRaw
  , getExposed
    -- * Introspection
  , isLynxtron
  ) where
----------------------------------------------------------------------------
import           Control.Concurrent (forkIO, threadDelay)
import           Control.Concurrent.MVar (newMVar, modifyMVar)
import           Control.Exception (bracket)
import           Data.Maybe (fromMaybe)
import           Control.Monad (forever, unless, void, when)
----------------------------------------------------------------------------
import           Miso.DSL
import           Miso.Effect (Sub, Sink)
import           Miso.FFI (consoleError, onBTS)
import           Miso.JSON
  ( Value, ToJSON(..), FromJSON, fromJSON, Result(..), toJSVal_Value, fromJSVal_Value )
import           Miso.Native.Module (callNativeModule, callNativeModuleWith, getNativeModule, nativeModules)
import           Miso.String (MisoString, ms, fromMisoString)
----------------------------------------------------------------------------
-- | 'True' when running inside a Lynxtron window — i.e. @NativeModules.bridge@
-- is present. Lets one bundle branch between desktop and mobile behaviour.
--
-- __N.B.__ must be run on the background thread (BTS); always 'False' on the MTS.
isLynxtron :: IO Bool
isLynxtron = do
  bts <- onBTS
  if not bts then pure False else do
    bridge <- getNativeModule "bridge"
    undef  <- isUndefined bridge
    nul    <- isNull bridge
    pure (not (undef || nul))
----------------------------------------------------------------------------
-- | Request \/ reply round-trip to the main process:
-- @NativeModules.bridge.call(name, params, callback)@. Node answers with
-- @lynxBridge.handle(name, (event, args) => result)@, where @result@ may be a
-- Promise, and the continuation receives the decoded reply.
--
-- > invokeNode "read-file" (object ["path" .= "/etc/hosts"]) $ \case
-- >   Right (contents :: MisoString) -> sink (GotFile contents)
-- >   Left err                       -> sink (BridgeError err)
--
-- The continuation fires at most once. Lynxtron sends no reply at all when
-- the handler throws, its Promise rejects, or no handler is registered for
-- @name@ (checked on Lynxtron 0.0.34), and in those cases the continuation
-- __never fires__. Have handlers catch their own errors and return them as
-- data, or use 'invokeNodeTimeout'.
--
-- __N.B.__ must be run on the background thread (BTS).
invokeNode
  :: (ToJSON params, FromJSON result)
  => MisoString
  -- ^ Channel name (matches @lynxBridge.handle(name, …)@)
  -> params
  -- ^ Payload, JSON-encoded
  -> (Either MisoString result -> IO ())
  -- ^ Continuation, fired at most once
  -> IO ()
invokeNode name params k =
  callNativeModuleWith "bridge" "call" [toJSON' name, toJSON params] k
----------------------------------------------------------------------------
-- | 'invokeNode' that gives up: if no reply has arrived after the given
-- number of milliseconds the continuation receives a 'Left', so it fires
-- exactly once. A reply that arrives later is dropped.
--
-- Pick the limit to suit the handler. One that waits on the user (a file
-- dialog, say) can legitimately take minutes.
--
-- > invokeNodeTimeout 2000 "os-info" (object []) (sink . either BridgeError GotOs)
--
-- __N.B.__ must be run on the background thread (BTS).
invokeNodeTimeout
  :: (ToJSON params, FromJSON result)
  => Int
  -- ^ Milliseconds to wait for the reply
  -> MisoString
  -- ^ Channel name
  -> params
  -- ^ Payload, JSON-encoded
  -> (Either MisoString result -> IO ())
  -- ^ Continuation, fired exactly once
  -> IO ()
invokeNodeTimeout millis name params k = onBTS >>= \bts -> when bts $ do
  fired <- newMVar False
  let once r = do
        already <- modifyMVar fired (\f -> pure (True, f))
        unless already (k r)
  void . forkIO $ do
    delayMillis millis
    once . Left $
      "invokeNode: no reply to \"" <> name <> "\" after " <> ms (show millis) <> " ms"
  invokeNode name params once
----------------------------------------------------------------------------
-- | 'threadDelay' in milliseconds, slept a piece at a time: 'Int' is 32 bits
-- on the JavaScript backends, so a single 'threadDelay' cannot be given more
-- than about 35 minutes.
delayMillis :: Int -> IO ()
delayMillis millis
  | millis > piece = threadDelay (piece * 1000) >> delayMillis (millis - piece)
  | otherwise      = threadDelay (max 0 millis * 1000)
  where
    piece = 1000000
----------------------------------------------------------------------------
-- | Fire-and-forget message to the main process:
-- @NativeModules.bridge.send(name, params)@. Node receives it with
-- @lynxBridge.on(name, (params) => …)@.
--
-- __N.B.__ must be run on the background thread (BTS).
sendNode :: ToJSON params => MisoString -> params -> IO ()
sendNode name params =
  callNativeModule "bridge" "send" [toJSON' name, toJSON params]
----------------------------------------------------------------------------
-- | Subscribe to global events pushed from the main process with
-- @win.sendGlobalEvent(name, payload)@. Wraps
-- @lynx.getJSModule('GlobalEventEmitter').addListener(name, …)@; the listener
-- is removed when the subscription ends (the component unmounts).
--
-- > subs = [ nodeEventSub "tick" (either BridgeError Tick) ]
--
-- @sendGlobalEvent@ takes any number of arguments. This delivers the first;
-- 'nodeEventSubArgs' delivers them all.
--
-- Subs start on both threads (see "Miso.Native"); this one is BTS-only and the
-- MTS copy returns immediately.
nodeEventSub
  :: FromJSON payload
  => MisoString
  -- ^ Event name
  -> (Either MisoString payload -> action)
  -- ^ Decode result → action
  -> Sub model action
nodeEventSub name f = globalEventSub name $ \sink ->
  toJSVal =<< asyncCallback1
    (\jval -> sink . f =<< decoded "nodeEventSub: unreadable payload" jval)
----------------------------------------------------------------------------
-- | 'nodeEventSub' for events sent with several arguments. The payload is
-- decoded from the array of all of them, so
-- @win.sendGlobalEvent(\"moved\", 10, 20)@ can be read as an @(Int, Int)@.
--
-- > subs = [ nodeEventSubArgs "moved" (either BridgeError (uncurry Moved)) ]
nodeEventSubArgs
  :: FromJSON payload
  => MisoString
  -- ^ Event name
  -> (Either MisoString payload -> action)
  -- ^ Decode result → action
  -> Sub model action
nodeEventSubArgs name f = globalEventSub name $ \sink -> do
  -- A Haskell callback has a fixed arity, so a JS function gathers the
  -- arguments into an array for it.
  gather <- eval "(function(f){return function(){f(Array.prototype.slice.call(arguments));};})"
  cb <- toJSVal =<< asyncCallback1
    (\jval -> sink . f =<< decoded "nodeEventSubArgs: unreadable payload" jval)
  call gather global [cb]
----------------------------------------------------------------------------
-- | Keep a @GlobalEventEmitter@ listener registered for as long as the
-- subscription runs.
globalEventSub :: MisoString -> (Sink action -> IO JSVal) -> Sub model action
globalEventSub name mkListener sink _ = do
  bts <- onBTS
  when bts $ do
    emitter <- jsg "lynx" # "getJSModule" $ ["GlobalEventEmitter" :: MisoString]
    undef   <- isUndefined emitter
    if undef
      then consoleError "nodeEventSub: GlobalEventEmitter is undefined"
      else do
        lynx  <- jsg "lynx"
        nameV <- toJSVal name
        bracket
          (do listener <- mkListener sink
              void $ emitter # "addListener" $ [nameV, listener, lynx]
              pure listener)
          (\listener -> void $ emitter # "removeListener" $ [nameV, listener])
          -- the delay is below 2^31 microseconds; see 'Miso.Subscription.Util.createSub'
          (\_ -> forever (threadDelay 1000000000))
----------------------------------------------------------------------------
-- | Call a function the main process exposed through a preload script with
-- @contextBridge.exposeInLynxBTS({ f: … })@ — i.e.
-- @NativeModules.nodejs.exposed.f(args…)@. The exposed function may be sync or
-- @async@; a returned Promise is awaited. Nested objects are addressed with a
-- dotted path (@"fileApi.exists"@).
--
-- > r <- callExposed "hostname" []
-- > r <- callExposed "fileApi.exists" [String "/tmp/x"]
--
-- Arguments and result travel as JSON. To pass a function, or to keep an
-- object the call returns, use 'callExposedRaw'.
--
-- __N.B.__ must be run on the background thread (BTS).
callExposed :: FromJSON result => MisoString -> [Value] -> IO (Either MisoString result)
callExposed path args = do
  r <- callExposedRaw path =<< traverse toJSVal_Value args
  case r of
    Left e  -> pure (Left e)
    Right v -> decoded "callExposed: unreadable result" v
----------------------------------------------------------------------------
-- | Continuation-passing 'callExposed', convenient inside 'Miso.Effect.io_'.
-- On the main thread it does nothing and the continuation never fires.
callExposedWith
  :: FromJSON result
  => MisoString -> [Value] -> (Either MisoString result -> IO ()) -> IO ()
callExposedWith path args k = onBTS >>= \bts -> when bts (callExposed path args >>= k)
----------------------------------------------------------------------------
-- | 'callExposed' without the JSON step: arguments and result are JavaScript
-- values. Exposed functions can take callbacks and return objects that have
-- methods of their own, neither of which survives JSON.
--
-- > -- preload: createReader: (dir) => ({ read: (file) => fs.promises.readFile(…) })
-- > Right reader <- callExposedRaw "createReader" =<< traverse toJSVal ["/tmp" :: MisoString]
-- > contents     <- await =<< (reader # "read" $ ["notes.txt" :: MisoString])
--
-- A returned Promise is awaited, as in 'callExposed'. An exposed function
-- that throws, a rejected Promise and a name that was not exposed all come
-- back as 'Left'.
--
-- __N.B.__ must be run on the background thread (BTS).
callExposedRaw :: MisoString -> [JSVal] -> IO (Either MisoString JSVal)
callExposedRaw path args = backgroundOnly $ do
  -- The call is made by a JS function so that it can catch what the exposed
  -- function throws, and the lookup failing, and hand either back as a value.
  invoke <- eval
    "(function(root,path,args){try{var o=root;for(var i=0;i<path.length-1;i++)o=o[path[i]];\
    \return {value:o[path[path.length-1]].apply(o,args)};}catch(e){return {error:String(e)};}})"
  r <- outcome =<< call invoke global =<< exposedArgs path [toJSVal args]
  case r of
    Left e    -> Left e <$ consoleError ("callExposed: " <> path <> ": " <> e)
    Right ret -> do
      promise <- isPromise ret
      if not promise then pure (Right ret) else do
        -- settled in JS, so that a rejection keeps its reason
        settle <- eval
          "(function(p){return p.then(function(v){return {value:v};},\
          \function(e){return {error:String(e)};});})"
        settled <- outcome =<< await =<< call settle global [ret]
        case settled of
          Left e  -> Left e <$ consoleError ("callExposed: " <> path <> ": " <> e)
          Right v -> pure (Right v)
----------------------------------------------------------------------------
-- | Read a value the preload script exposed, without calling it:
-- @NativeModules.nodejs.exposed.\<path\>@. For exposed constants, and for
-- objects to keep and use through "Miso.DSL". A name that was not exposed
-- reads as @undefined@.
--
-- > Right v <- getExposed "appVersion"
-- > version <- fromJSVal v :: IO (Maybe MisoString)
--
-- __N.B.__ must be run on the background thread (BTS).
getExposed :: MisoString -> IO (Either MisoString JSVal)
getExposed path = backgroundOnly $ do
  read_ <- eval
    "(function(root,path){try{var o=root;for(var i=0;i<path.length;i++)o=o[path[i]];\
    \return {value:o};}catch(e){return {error:String(e)};}})"
  r <- outcome =<< call read_ global =<< exposedArgs path []
  case r of
    Left e  -> Left e <$ consoleError ("getExposed: " <> path <> ": " <> e)
    Right v -> pure (Right v)
----------------------------------------------------------------------------
-- | @NativeModules@ exists only on the background thread; on the main thread
-- answer 'Left' without touching it.
backgroundOnly :: IO (Either MisoString a) -> IO (Either MisoString a)
backgroundOnly act = do
  bts <- onBTS
  if bts then act else pure (Left "only available on the background thread")
----------------------------------------------------------------------------
-- | Arguments for the helpers above: the @NativeModules@ object, the full
-- path of a name under @nodejs.exposed@, and any others.
exposedArgs :: MisoString -> [IO JSVal] -> IO [JSVal]
exposedArgs path rest = do
  root  <- nativeModules
  path' <- toJSVal ("nodejs" : "exposed" : splitDots path)
  (root :) . (path' :) <$> sequence rest
----------------------------------------------------------------------------
-- | Read the @{value}@ or @{error}@ a helper above returned.
outcome :: JSVal -> IO (Either MisoString JSVal)
outcome r = do
  err    <- r ! ("error" :: MisoString)
  failed <- not <$> isUndefined err
  if failed
    then Left . fromMaybe "unknown error" <$> fromJSVal err
    else Right <$> r ! ("value" :: MisoString)
----------------------------------------------------------------------------
decoded :: FromJSON a => MisoString -> JSVal -> IO (Either MisoString a)
decoded unreadable jval = do
  mv <- fromJSVal_Value jval
  pure $ case fromJSON <$> mv of
    Just (Success x) -> Right x
    Just (Error e)   -> Left (ms e)
    Nothing          -> Left unreadable
----------------------------------------------------------------------------
isPromise :: JSVal -> IO Bool
isPromise v = do
  undef <- isUndefined v
  nul   <- isNull v
  if undef || nul then pure False else do
    th <- v ! ("then" :: MisoString)
    u  <- isUndefined th
    pure (not u)

toJSON' :: MisoString -> Value
toJSON' = toJSON

splitDots :: MisoString -> [MisoString]
splitDots s = case break (== '.') (fromMisoString s) of
  (a, [])      -> [ms a]
  (a, _ : rest) -> ms a : splitDots (ms rest)
----------------------------------------------------------------------------
