-----------------------------------------------------------------------------
{-# LANGUAGE CPP                 #-}
{-# LANGUAGE DataKinds           #-}
{-# LANGUAGE LambdaCase          #-}
{-# LANGUAGE NamedFieldPuns      #-}
{-# LANGUAGE DeriveGeneric       #-}
{-# LANGUAGE DeriveAnyClass      #-}
{-# LANGUAGE RecordWildCards     #-}
{-# LANGUAGE TypeApplications    #-}
{-# LANGUAGE OverloadedStrings   #-}
{-# LANGUAGE DerivingStrategies  #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StaticPointers      #-}
#if !defined(__MHS__)
{-# LANGUAGE QuasiQuotes #-}
#endif
-----------------------------------------------------------------------------
module Main where
-----------------------------------------------------------------------------
import           Control.Concurrent (MVar, newEmptyMVar, putMVar, takeMVar, threadDelay, killThread)
import           Control.Monad.Reader
import           Control.Exception (try, evaluate, SomeException)
import qualified Data.Map.Strict as M
import           Data.Map.Strict (Map)
import qualified Data.IntMap.Strict as IM
import           Data.IntMap.Strict (IntMap)
import           Data.Char (toLower)
#ifdef __MHS__
import           Prelude hiding (setField, (!!))
#else
import           Prelude hiding ((!!))
#endif
import           GHC.Generics
import           Control.Monad
import           Data.Either
import           Data.IORef
import           Data.Text (Text)
import           GHC.Fingerprint (Fingerprint(..), fingerprint0)
import           Numeric.Natural (Natural)
#ifndef __MHS__
import           GHC.StaticPtr (StaticKey)
#endif
import qualified Data.Text as T
import qualified Data.ByteString.Lazy as BL
import           Control.Monad.State
-----------------------------------------------------------------------------
import           Miso
import qualified Miso.JSON as JSON
import           Miso.Random
import           Miso.Router
import           Miso.UUID (UUID)
import qualified Miso.UUID as UUID
import qualified Miso.String as S
import           Miso.Subscription.Keyboard (Arrows (..), arrowsSub)
import           Miso.Subscription.Util (createSub)
import qualified Miso.FFI as FFI
import qualified Miso.WebSocket as WS
import qualified Miso.Data.Map as MDM
import qualified Miso.Data.Set as MDS
import qualified Miso.Data.Array as Array
import qualified Miso.Date as D
#if !defined(__MHS__)
import           Miso.FFI.QQ (js)
#endif
#ifndef __MHS__
import           Miso.Lens.Generic
#endif
import           Miso.Lens
import           Miso.Test
import           Miso.Html
import           Miso.JSON.Parser (decodePure)
#ifdef NATIVE
import           Miso.Native.X.Element.Input.Event (InputEvent (..), inputDecoder)
import           Miso.Native.X.Element.Textarea.Event (TextareaEvent (..), textareaDecoder)
#endif
import           Miso.Html.Property
import           Miso.Cookie (Cookie (..), cookieValue, defaultCookie, cookieSet_, cookieGet_, cookieDelete_, cookieDeleteWith_, cookieGetAll_)
import           Miso.Runtime.Internal (ComponentState (..), components, componentIds, globalQueue, schedulerThread, unmountComponent)
-----------------------------------------------------------------------------
-- | Clears the component state and DOM between each test.
--
-- Also kills the scheduler thread the just-finished test's 'startApp' \/
-- 'startAppWithContext' forked ('Miso.Reload' does the same before remounting).
clearComponentState :: IO ()
clearComponentState = do
  -- Stop every component's subscriptions, which removes their listeners
  -- (createSub's release): a listener left behind would keep sinking actions
  -- into a later test's component with the same id.
  comps <- readIORef components :: IO (IM.IntMap (ComponentState () () () ()))
  forM_ (IM.elems comps) $ \cs -> mapM_ killThread . M.elems =<< readIORef (_componentSubThreads cs)
  writeIORef components mempty
  writeIORef componentIds initialComponentId
  -- Actions a test left queued would otherwise reach the next test's
  -- component with the same id (ids restart), which has another action type.
  writeIORef globalQueue mempty
  _ <- try @SomeException (readIORef schedulerThread >>= killThread)
  pure ()
-----------------------------------------------------------------------------
clearBody :: IO ()
clearBody = void $ eval ("document.body.innerHTML = '';" :: MisoString)
-----------------------------------------------------------------------------
initialComponentId :: ComponentId
initialComponentId = 1
-----------------------------------------------------------------------------
nodeLength :: Test Int
nodeLength = do
  liftIO $
    fromJSValUnchecked =<< eval ("document.body.childNodes.length" :: MisoString)
-----------------------------------------------------------------------------
-- | Reads @n@ elements out of a JS array-like (e.g. a 'Uint8Array' or a
-- 'Uint8Array' view over an 'ArrayBuffer') via index access, for asserting
-- on exact byte content in Fetch tests.
readBytes :: JSVal -> Int -> IO [Int]
readBytes raw n = mapM (\i -> fromJSValUnchecked =<< raw !! i) [0 .. n - 1]
-----------------------------------------------------------------------------
-- | Reads a 'Blob'\'s content out as bytes, by bridging its asynchronous
-- @.arrayBuffer()@ Promise to a blocking call (same MVar idiom the sync
-- Fetch\/Cookie API uses internally to turn callbacks into blocking IO).
blobBytes :: JSVal -> IO [Int]
blobBytes raw = do
  mvar <- newEmptyMVar
  promise <- raw # "arrayBuffer" $ ()
  cb <- asyncCallback1 $ \buf -> do
    view <- new (jsg "Uint8Array") [buf]
    len <- fromJSValUnchecked =<< view ! "length"
    putMVar mvar =<< readBytes view len
  _ <- promise # "then" $ [cb]
  takeMVar mvar
-----------------------------------------------------------------------------
-- | Exact bytes served by the local echo server at @\/bytes\/16?seed=42@.
-- They match the original @https:\/\/httpbin.org\/bytes\/16?seed=42@ response
-- so the test can assert on exact content instead of just size\/length.
seededBytes :: [Int]
seededBytes = [0x39, 0x0c, 0x8c, 0x7d, 0x72, 0x47, 0x34, 0x2c, 0xd8, 0x10, 0x0f, 0x2f, 0x6f, 0x77, 0x0d, 0x65]
-----------------------------------------------------------------------------
-- | The PNG file signature — the first 8 bytes of any valid PNG file.
-- <https://en.wikipedia.org/wiki/PNG#File_header>
pngMagicBytes :: [Int]
pngMagicBytes = [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]
-----------------------------------------------------------------------------
-- | The local echo server occasionally needs a retry if the background
-- process hasn't fully started yet. Retries a Fetch call a couple of
-- times before giving up, to absorb that transient flakiness in tests
-- that expect a successful ('Right') response.
retryFetch :: Int -> IO (Either e a) -> IO (Either e a)
retryFetch n action
  | n <= 1 = action
  | otherwise = do
      result <- action
      case result of
        Right _ -> pure result
        Left _  -> retryFetch (n - 1) action
-----------------------------------------------------------------------------
mountedComponents :: Test Int
mountedComponents = IM.size <$> liftIO (readIORef components)
-----------------------------------------------------------------------------
-- | Polls @check@ every 20ms until it returns 'True' or @n@ attempts have
-- elapsed. Used to observe an effect of the async scheduler (e.g. a
-- context-propagation redraw) without a fixed, guessed sleep duration.
pollFor :: Int -> IO Bool -> IO Bool
pollFor 0 check = check
pollFor n check = do
  ok <- check
  if ok then pure True else threadDelay 20000 >> pollFor (n - 1) check
-----------------------------------------------------------------------------
-- | Budget for 'pollFor' when waiting on a scheduler-driven redraw
-- (context \/ props propagation): 100 * 20ms = 2s.
propagationAttempts :: Int
propagationAttempts = 100
-----------------------------------------------------------------------------
-- | The @textContent@ of the element with the given @id@.
readText :: MisoString -> IO MisoString
readText elemId = fromJSValUnchecked =<< eval
  ("document.getElementById('" <> elemId <> "').textContent")
-----------------------------------------------------------------------------
newtype ArrowsAction = SetArrows MisoString
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
-- | Shows the arrow keys held down, from 'arrowsSub' (which listens on
-- @window@ via 'Miso.FFI.Internal.addEventListener').
arrowsComponent :: Component () () MisoString ArrowsAction
arrowsComponent =
  (component "0,0" (\(SetArrows a) -> this .= a) $ \a ->
    span_ [ id_ "arrows-out" ] [ text a ])
  { subs = [ arrowsSub (\(Arrows x y) -> SetArrows (ms x <> "," <> ms y)) ] }
-----------------------------------------------------------------------------
data BlurAction = Blurred
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
-- | A window @keydown@ listener that blurs the input, like Finch's Enter key.
-- @blur()@ fires @blur@ synchronously, so the delegator and the 'onBlur'
-- handler run re-entrantly, inside the @keydown@ callback.
blurOnKeyComponent :: Component () () MisoString BlurAction
blurOnKeyComponent =
  (component "" (\Blurred -> this .= "blurred") $ \s ->
    div_ []
      [ input_ [ id_ "blur-input", onBlur Blurred ]
      , span_ [ id_ "blur-out" ] [ text s ]
      ])
  { subs = [ blurOnKey ] }
  where
    blurOnKey = createSub acquire (\(win, cb) -> FFI.removeEventListener win "keydown" cb)
    acquire = do
      win <- jsg "window"
      -- The listener outlives the test (only the scheduler is killed between
      -- tests), so it must cope with the input being gone: blur() on null
      -- throws in JavaScript, which can stop the whole runtime.
      cb <- FFI.addEventListener win "keydown" $ \_ -> do
        el <- jsg "document" # "getElementById" $ ["blur-input" :: MisoString]
        gone <- isNull el
        unless gone $ void (el # "blur" $ ())
      pure (win, cb)
-----------------------------------------------------------------------------
data BumpAction = Bump
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
-- | A counter, clicked from the browser's event loop in the test below.
bumpComponent :: Component () () Int BumpAction
bumpComponent = component 0 (\Bump -> this += 1) $ \n ->
  div_ []
    [ button_ [ id_ "bump-btn", onClick Bump ] [ "+" ]
    , span_ [ id_ "bump-out" ] [ text (ms n) ]
    ]
-----------------------------------------------------------------------------
data RAFAction = RAFStart | RAFTick Double
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
-- | Starts an 'rAFSub' on mount and stops it from the first 'RAFTick' it
-- dispatches, i.e. from an action sunk by the very frame callback that
-- 'stopSub' releases. Shows the number of ticks seen.
rAFStopComponent :: Component () () Int RAFAction
rAFStopComponent =
  (component 0 update_ $ \n -> span_ [ id_ "raf-ticks" ] [ text (ms n) ])
  { mount = Just RAFStart }
  where
    update_ = \case
      RAFStart -> startSub ("raf" :: MisoString) (rAFSub RAFTick)
      RAFTick _ -> do
        this += 1
        stopSub ("raf" :: MisoString)
-----------------------------------------------------------------------------
data ProtocolAction
  = ProtocolConnect
  | ProtocolOpened Int
  | ProtocolSelected Int (Maybe MisoString)
  | ProtocolClosed
  | ProtocolIgnore
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
-- | Connects to the echo server's @\/ws@ endpoint requesting @offered@ and
-- puts the subprotocol it selected into @result@. A test must also wait for @closed@:
-- a socket that outlives its test sinks its late events into the next test's component.
protocolComponent :: MVar (Maybe MisoString) -> MVar () -> [MisoString] -> Component () () () ProtocolAction
protocolComponent result closed offered =
  (component () update_ $ \_ -> div_ [] [])
  { mount = Just ProtocolConnect }
  where
    update_ = \case
      ProtocolConnect ->
        WS.connectTextWith WS.defaultConnectOptions { WS.protocols = offered }
          "ws://127.0.0.1:8081/ws" (\(WS.WebSocket n) -> ProtocolOpened n) (const ProtocolClosed)
          (const ProtocolIgnore) (const ProtocolIgnore)
      -- Close only after protocol has answered: effects run concurrently,
      -- so closing alongside it could remove the socket before it is read.
      ProtocolOpened n -> WS.protocol (WS.WebSocket n) (ProtocolSelected n)
      ProtocolSelected n selected -> do
        io_ (putMVar result selected)
        WS.close (WS.WebSocket n)
      ProtocolClosed -> io_ (putMVar closed ())
      ProtocolIgnore -> pure ()
-----------------------------------------------------------------------------
data SharedAction
  = SharedConnect
  | SharedOpened Int
  | SharedReceived MisoString
  | SharedClosed
  | SharedIgnore
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
data SharedChildAction
  = SharedChildMount
  | SharedChildState Bool
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
-- | A parent opens a WebSocket to the echo server and passes it to a child via
-- @props@ (dmjio/miso#1739). On mount the child puts whether it sees the socket
-- as OPEN into @open@ and sends "from child" on it. The echo comes back to
-- the parent (only the opener gets messages), which puts it into @received@.
-- Then the socket is closed, by the child if @childCloses@, else by the parent,
-- and the parent's @onClosed@ puts () into @closed@.
sharedSocketParent
  :: MVar Bool -> MVar MisoString -> MVar () -> Bool
  -> Component () () (Maybe Int) SharedAction
sharedSocketParent open received closed childCloses =
  (component Nothing update_ view_)
  { mount = Just SharedConnect }
  where
    view_ = \case
      Nothing -> div_ [] []
      Just n -> div_ [] [ mountWithProps n child ]
    update_ = \case
      SharedConnect ->
        WS.connectText "ws://127.0.0.1:8081/ws" sharedOpened'
          (const SharedClosed) SharedReceived (const SharedIgnore)
      SharedOpened n -> put (Just n)
      SharedReceived msg -> do
        io_ (putMVar received msg)
        unless childCloses $
          get >>= \case
            Just n -> WS.close (WS.WebSocket n)
            Nothing -> pure ()
      SharedClosed -> io_ (putMVar closed ())
      SharedIgnore -> pure ()
    sharedOpened' (WS.WebSocket n) = SharedOpened n
    child :: Component () Int () SharedChildAction
    child = (component () childUpdate (\_ -> div_ [] []))
      { mount = Just SharedChildMount }
    childUpdate = \case
      SharedChildMount -> do
        ws <- WS.WebSocket <$> getProps
        WS.socketState ws (SharedChildState . (== WS.OPEN))
        WS.sendText ws "from child"
      SharedChildState isOpen -> do
        io_ (putMVar open isOpen)
        when childCloses $
          WS.close . WS.WebSocket =<< getProps
-----------------------------------------------------------------------------
data ConnectAction
  = ConnectStart
  | ConnectClosed Bool Bool
  | ConnectIgnore
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
-- | Connects to @url@ and puts the first close it sees into @result@: whether the code
-- was abnormal (1006), and whether the close was clean.
connectComponent :: MVar ConnectAction -> MisoString -> Component () () () ConnectAction
connectComponent result url =
  (component () update_ $ \_ -> div_ [] [])
  { mount = Just ConnectStart }
  where
    update_ = \case
      ConnectStart ->
        WS.connectText url (const ConnectIgnore)
          (\c -> ConnectClosed (WS.closedCode c == WS.CLOSE_ABNORMAL) (WS.wasClean c))
          (const ConnectIgnore) (const ConnectIgnore)
      ConnectClosed abnormal clean -> io_ (putMVar result (ConnectClosed abnormal clean))
      ConnectIgnore -> pure ()
-----------------------------------------------------------------------------
testComponent :: Component () () Int Action
testComponent = component (0 :: Int) update_ $ \_ -> button_ [ id_ "foo", onClick AddOne ] [ "click me " ]
  where
    update_ = \case
      AddOne -> this += 1
-----------------------------------------------------------------------------
data Action = AddOne
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
-- | Two distinct components mounted statically at the same position by
-- 'staticSwapRoot'; the differ must replace one with the other, not keep the
-- first and run the second's @diffProps@ against it.
#ifndef __MHS__
staticProbeA, staticProbeB :: Component () () () Action
staticProbeA = component () noop $ \_ -> div_ [ id_ "static-a" ] [ "A" ]
staticProbeB = component () noop $ \_ -> div_ [ id_ "static-b" ] [ "B" ]
-----------------------------------------------------------------------------
staticSwapRoot :: Component () () Bool Action
staticSwapRoot = component False (\AddOne -> this %= not) $ \swapped ->
  div_ []
    [ if swapped
        then vcomp_ (static (mountStatic staticProbeB))
        else vcomp_ (static (mountStatic staticProbeA))
    ]
#endif
-----------------------------------------------------------------------------
-- | Increments the app-global @context@ (an 'Int'); used to test that
-- 'useContext' gates whether a 'vcontext' subtree observes the change.
data ContextAction = BumpContext
  deriving stock (Show, Eq, Generic)
#ifndef __MHS__
  deriving anyclass (JSON.FromJSON, JSON.ToJSON)
#endif
-----------------------------------------------------------------------------
#ifdef WASM
#ifndef INTERACTIVE
foreign export javascript "hs_start" main :: IO ()
#endif
#endif
-----------------------------------------------------------------------------
#ifndef __MHS__
data Route
  = Index
  | Home
  | Widget (Capture "thing" Int) (Path "foo") (Capture "other" MisoString) (QueryParam "bar" Int) (QueryParam "lol" Int)
  | Section (Fragment "intro")
  | Search (QueryParam "q" MisoString) (QueryFlag "all")
  deriving stock (Generic, Show, Eq)
  deriving anyclass Router

-- | Index routes with fields. Only the first camel-case hump of a
-- constructor name is used, so "IndexPage" and "IndexFlag" are both "index".
data IndexRoute = IndexPage (QueryParam "page" Int)
  deriving stock (Generic, Show, Eq)
  deriving anyclass Router

data IndexFlagRoute = IndexFlag (QueryFlag "x")
  deriving stock (Generic, Show, Eq)
  deriving anyclass Router
#endif
-----------------------------------------------------------------------------
data Person = Person { name :: MisoString, age :: Int }
#ifndef __MHS__
  deriving stock Generic
  deriving anyclass (ToJSVal, ToObject)
#else
-- MicroHs has no Generic-based defaults
instance ToObject Person where
  toObject (Person n a) = do
    o <- create
    setField o "name" =<< toJSVal n
    setField o "age" =<< toJSVal a
    pure o
instance ToJSVal Person where
  toJSVal p = toJSVal =<< toObject p
#endif
----------------------------------------------------------------------------
-- Types for generic JSON encoding/decoding tests
----------------------------------------------------------------------------
-- Nullary sum
data Color = Red | Green | Blue
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- Single-constructor record (no tag)
data Point = Point { px :: Int, py :: Int }
  deriving stock (Generic, Show, Eq)

instance JSON.ToJSON Point where
  toJSON (Point x y) = JSON.object [("px", JSON.toJSON x), ("py", JSON.toJSON y)]

instance JSON.FromJSON Point where
  parseJSON = JSON.withObject "Point" $ \o ->
    Point <$> o JSON..: "px" <*> o JSON..: "py"
----------------------------------------------------------------------------
-- Single-constructor newtype-like (unwrapped)
data Wrapper = Wrapper Int
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- Single-constructor with a list field (exercises parseProd gFieldCount == 1 fix)
data WrapperList = WrapperList [MisoString]
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- Multi-constructor sum with positional fields
data Shape
  = Circle Double
  | Rectangle Double Double
  | Dot
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- Multi-constructor sum with record fields
data Animal
  = Cat { catName :: MisoString, lives :: Int }
  | Dog { dogName :: MisoString, tricks :: Int }
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- Record with Maybe field
data Profile = Profile { handle :: MisoString, bio :: Maybe MisoString }
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- Record with camelCase fields for fieldLabelModifier tests
data CamelRecord = CamelRecord { firstName :: MisoString, lastName :: MisoString }
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- Sum type with a single-field constructor whose field type is a list
-- (exercises the parseTaggedCon gFieldCount == 1 fix)
data NestedList
  = NestedList [MisoString]
  | EmptyNested
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- Zero-field single constructor (exercises parseProd 0-field guard)
data Nullary = Nullary
  deriving stock (Generic, Show, Eq)
#ifndef __MHS__
  deriving anyclass (JSON.ToJSON, JSON.FromJSON)
#endif
----------------------------------------------------------------------------
-- JSON helpers that work whether miso is built with its own JSON
-- representation or with the aeson flag (where Value is aeson's type:
-- Vector arrays, KeyMap objects, Scientific numbers).
jsonArray :: [JSON.Value] -> JSON.Value
jsonArray = JSON.toJSON
----------------------------------------------------------------------------
lookupKey :: MisoString -> JSON.Value -> Maybe JSON.Value
lookupKey k v =
  case JSON.fromJSON v :: JSON.Result (Map MisoString JSON.Value) of
    JSON.Success m -> M.lookup k m
    JSON.Error _   -> Nothing
----------------------------------------------------------------------------
memberKey :: MisoString -> JSON.Value -> Bool
memberKey k v = case lookupKey k v of
  Just _  -> True
  Nothing -> False
----------------------------------------------------------------------------
isError :: JSON.Result a -> Bool
isError (JSON.Error _) = True
isError _              = False
----------------------------------------------------------------------------
getAge :: Person -> IO Int
getAge = inline "return age;"
----------------------------------------------------------------------------
#if !defined(__MHS__)
factorial :: Int -> IO Int
factorial n = [js|
  let x = 1;
  for (i = 1; i <= ${n}; i++) {
    x *= i;
  }
  return x;
|]
-----------------------------------------------------------------------------
square :: Int -> IO Int
square n = [js|
  return ${n} * ${n};
|]
#endif
-----------------------------------------------------------------------------
main :: IO ()
main = withJS $ do
  runTests $ beforeEach clearBody $ afterEach clearComponentState $ do
    lensGenericTests
    storageTests
    cookieFFITests
    webSocketTests
    fetchFFITests
    dataArrayTests
    dateTests
    jsonDecodePureTests
    jsonEitherDecodeTests
    toHtmlEscapingTests
    jsonGenericEncodingTests
    jsonStringVsListEncodingTests
    dataMapTests
    dataSetTests
    inlineJSQQTests
    randomTests
    uuidTests
    lensTests
    inlineJSTests
    routerTests
    misoStringTests
    jsStringTests
    jsDSLTests
    marshalTests
    staticKeyFingerprintTests
    domTests
    componentTests
    staticMountIdentityTests
    vContextTests
    vPropsTests
    vModelTests
    nonNativeTests
    nativeTests
    dslAwaitTests
-----------------------------------------------------------------------------
lensGenericTests :: Test ()
lensGenericTests = do
#ifndef __MHS__
    describe "Miso.Lens.Generic tests" $ do
      it "Should update field generically" $ do
        let john = Person "john" 30
        (john ^. field @"name") `shouldBe` "john"
        let bob = john & field @"name" .~ "bob"
        (bob ^. field @"name") `shouldBe` "bob"
#endif
    pure ()
-----------------------------------------------------------------------------
storageTests :: Test ()
storageTests = do
    describe "Miso.Storage tests" $ do
      it "Should get and set in localStorage" $ do
        (`shouldBe` 0) =<< liftIO localStorageLength
        liftIO (setLocalStorage "key1" "value1")
        (`shouldBe` (Just "value1")) =<< liftIO (getLocalStorage "key1")
        liftIO (setLocalStorage "key2" "value2")
        (`shouldBe` (Just "value2")) =<< liftIO (getLocalStorage "key2")
        (`shouldBe` Nothing) =<< liftIO (getLocalStorage "key3")
        (`shouldBe` 2) =<< liftIO localStorageLength
        liftIO (removeLocalStorage "key2")
        (`shouldBe` Nothing) =<< liftIO (getLocalStorage "key2")
        liftIO clearLocalStorage
        (`shouldBe` 0) =<< liftIO localStorageLength

      it "Should get and set in sessionStorage" $ do
        (`shouldBe` 0) =<< liftIO sessionStorageLength
        liftIO (setSessionStorage "key1" "value1")
        (`shouldBe` (Just "value1")) =<< liftIO (getSessionStorage "key1")
        liftIO (setSessionStorage "key2" "value2")
        (`shouldBe` (Just "value2")) =<< liftIO (getSessionStorage "key2")
        (`shouldBe` Nothing) =<< liftIO (getSessionStorage "key3")
        (`shouldBe` 2) =<< liftIO sessionStorageLength
        liftIO (removeSessionStorage "key2")
        (`shouldBe` Nothing) =<< liftIO (getSessionStorage "key2")
        liftIO clearSessionStorage
        (`shouldBe` 0) =<< liftIO sessionStorageLength
-----------------------------------------------------------------------------
cookieFFITests :: Test ()
cookieFFITests = do
    describe "Miso.Cookie FFI tests" $ do
      it "Should set a cookie" $ do
        result <- liftIO (cookieSet_ (defaultCookie "miso-test-set" "hello"))
        result `shouldBe` Right ()

      it "Should get a cookie that exists" $ do
        Right _ <- liftIO (cookieSet_ (defaultCookie "miso-test-get" "world"))
        Right mc <- liftIO (cookieGet_ "miso-test-get")
        mc `shouldBe` Just "world"

      it "Should return Nothing for a missing cookie" $ do
        result <- liftIO (cookieGet_ "miso-nonexistent-xyzabc123")
        result `shouldBe` (Right Nothing :: Either MisoString (Maybe MisoString))

      it "Should get all cookies" $ do
        Right _ <- liftIO (cookieSet_ (defaultCookie "miso-test-getall" "allvalue"))
        Right cs <- liftIO cookieGetAll_
        cs `shouldSatisfy` (not . null)

      it "Should delete a cookie" $ do
        Right _ <- liftIO (cookieSet_ (defaultCookie "miso-test-delete" "bye"))
        Right _ <- liftIO (cookieDelete_ "miso-test-delete")
        result <- liftIO (cookieGet_ "miso-test-delete")
        result `shouldBe` (Right Nothing :: Either MisoString (Maybe MisoString))

      it "Should delete a cookie with cookieDeleteWith by path" $ do
        let cookie = (defaultCookie "miso-test-deletewith" "pathval") { cookiePath = "/" }
        Right _ <- liftIO (cookieSet_ cookie)
        Right _ <- liftIO (cookieDeleteWith_ cookie)
        result <- liftIO (cookieGet_ "miso-test-deletewith")
        result `shouldBe` (Right Nothing :: Either MisoString (Maybe MisoString))

      it "Should delete a cookie by name without a hardcoded path" $ do
        -- cookieDelete passes the name as a bare string, not { name, path: "/" },
        -- so the browser matches cookies on any path the current page can see.
        let cookie = (defaultCookie "miso-test-delete-nopath" "val") { cookiePath = "/" }
        Right _ <- liftIO (cookieSet_ cookie)
        Right _ <- liftIO (cookieDelete_ "miso-test-delete-nopath")
        result <- liftIO (cookieGet_ "miso-test-delete-nopath")
        result `shouldBe` (Right Nothing :: Either MisoString (Maybe MisoString))
-----------------------------------------------------------------------------
webSocketTests :: Test ()
webSocketTests = do
    describe "Miso.WebSocket tests" $ do
      it "Should negotiate a requested subprotocol" $ do
        result <- liftIO newEmptyMVar
        closed <- liftIO newEmptyMVar
        liftIO (startApp mempty (protocolComponent result closed ["graphql-transport-ws"]))
        (`shouldBe` Just "graphql-transport-ws") =<< liftIO (takeMVar result)
        liftIO (takeMVar closed)
      it "Should report no subprotocol when none is requested" $ do
        result <- liftIO newEmptyMVar
        closed <- liftIO newEmptyMVar
        liftIO (startApp mempty (protocolComponent result closed []))
        (`shouldBe` Nothing) =<< liftIO (takeMVar result)
        liftIO (takeMVar closed)
      it "Should let a child use a WebSocket its parent passed down via props" $ do
        open <- liftIO newEmptyMVar
        received <- liftIO newEmptyMVar
        closed <- liftIO newEmptyMVar
        liftIO (startApp mempty (sharedSocketParent open received closed False))
        isOpen <- liftIO (takeMVar open)
        isOpen `shouldBe` True
        -- if the child cannot see the socket, its send is lost: don't wait for the echo
        when isOpen $ do
          (`shouldBe` "from child") =<< liftIO (takeMVar received)
          liftIO (takeMVar closed)
      it "Should let a child close a WebSocket its parent opened" $ do
        open <- liftIO newEmptyMVar
        received <- liftIO newEmptyMVar
        closed <- liftIO newEmptyMVar
        liftIO (startApp mempty (sharedSocketParent open received closed True))
        isOpen <- liftIO (takeMVar open)
        isOpen `shouldBe` True
        when isOpen $ liftIO (takeMVar closed)
      it "Should call onClosed (1006, not clean) when the connection cannot be created" $ do
        result <- liftIO newEmptyMVar
        liftIO (startApp mempty (connectComponent result "not a url"))
        (`shouldBe` ConnectClosed True False) =<< liftIO (takeMVar result)
-----------------------------------------------------------------------------
fetchFFITests :: Test ()
fetchFFITests = do
    -- dmj: these hit a local echo server (echo-server.ts, port 8081) started
    -- by the playwright-wasm/playwright-js Nix scripts.
    -- The echo server mimics the httpbin.org endpoints used below and sets
    -- the appropriate CORS headers so the browser can reach it from the
    -- test page served on port 8080.
    describe "Miso.Fetch FFI tests" $ do
      it "Should getJSON_ successfully" $ do
        result <- liftIO (retryFetch 3 (getJSON_ "http://127.0.0.1:8081/get" []) :: IO (Either (Response JSON.Value) (Response JSON.Value)))
        case result of
          Right Response{..} -> do
            status `shouldBe` Just 200
            memberKey "url" body `shouldBe` True
          Left _ -> False `shouldBe` True

      it "Should getJSON_ report an HTTP error status" $ do
        result <- liftIO (getJSON_ "http://127.0.0.1:8081/status/404" [] :: IO (Either (Response JSON.Value) (Response JSON.Value)))
        case result of
          Left Response{..} -> status `shouldBe` Just 404
          Right _ -> False `shouldBe` True

      it "Should postJSON_ successfully" $ do
        result <- liftIO (retryFetch 3 (postJSON_ "http://127.0.0.1:8081/post" (Point 3 4) []) :: IO (Either (Response JSON.Value) (Response ())))
        case result of
          Right Response{..} -> status `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should postJSON'_ successfully and decode the echoed body" $ do
        result <- liftIO (retryFetch 3 (postJSON'_ "http://127.0.0.1:8081/post" (Point 3 4) []) :: IO (Either (Response JSON.Value) (Response JSON.Value)))
        case result of
          Right Response{..} -> do
            status `shouldBe` Just 200
            lookupKey "json" body `shouldBe`
              Just (JSON.object [("px", JSON.Number 3), ("py", JSON.Number 4)])
          Left _ -> False `shouldBe` True

      it "Should putJSON_ successfully" $ do
        result <- liftIO (retryFetch 3 (putJSON_ "http://127.0.0.1:8081/put" (Point 5 6) []) :: IO (Either (Response JSON.Value) (Response ())))
        case result of
          Right Response{..} -> status `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should getText_ successfully" $ do
        result <- liftIO (retryFetch 3 (getText_ "http://127.0.0.1:8081/robots.txt" []) :: IO (Either (Response JSON.Value) (Response MisoString)))
        case result of
          Right Response{..} -> do
            status `shouldBe` Just 200
            body `shouldSatisfy` S.isInfixOf "Disallow"
          Left _ -> False `shouldBe` True

      it "Should postText_ successfully" $ do
        result <- liftIO (retryFetch 3 (postText_ "http://127.0.0.1:8081/post" "hello miso" []) :: IO (Either (Response JSON.Value) (Response ())))
        case result of
          Right Response{..} -> status `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should putText_ successfully" $ do
        result <- liftIO (retryFetch 3 (putText_ "http://127.0.0.1:8081/put" "hello miso" []) :: IO (Either (Response JSON.Value) (Response ())))
        case result of
          Right Response{..} -> status `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      -- dmj: the Blob is fetched once and reused for postBlob_/putBlob_ below
      -- to avoid making extra round-trips to the local echo server.
      it "Should getBlob_, postBlob_, and putBlob_ successfully" $ do
        Right Response{..} <-
          liftIO (retryFetch 3 (getBlob_ "http://127.0.0.1:8081/image/png" []) :: IO (Either (Response JSON.Value) (Response Blob)))
        status `shouldBe` Just 200
        case body of
          Blob raw -> do
            size <- liftIO (fromJSValUnchecked =<< raw ! "size")
            size `shouldSatisfy` (> (0 :: Int))
            magic <- liftIO (take 8 <$> blobBytes raw)
            magic `shouldBe` pngMagicBytes
        postResult <- liftIO (retryFetch 3 (postBlob_ "http://127.0.0.1:8081/post" body []) :: IO (Either (Response JSON.Value) (Response ())))
        case postResult of
          Right Response{ status = postStatus } -> postStatus `shouldBe` Just 200
          Left _ -> False `shouldBe` True
        putResult <- liftIO (retryFetch 3 (putBlob_ "http://127.0.0.1:8081/put" body []) :: IO (Either (Response JSON.Value) (Response ())))
        case putResult of
          Right Response{ status = putStatus } -> putStatus `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should getArrayBuffer_, postArrayBuffer_, and putArrayBuffer_ successfully" $ do
        Right Response{..} <-
          liftIO (retryFetch 3 (getArrayBuffer_ "http://127.0.0.1:8081/bytes/16?seed=42" []) :: IO (Either (Response JSON.Value) (Response ArrayBuffer)))
        status `shouldBe` Just 200
        case body of
          ArrayBuffer raw -> do
            len <- liftIO (fromJSValUnchecked =<< raw ! "byteLength")
            len `shouldBe` (16 :: Int)
            view <- liftIO (new (jsg "Uint8Array") [raw])
            bytes <- liftIO (readBytes view 16)
            bytes `shouldBe` seededBytes
        postResult <- liftIO (retryFetch 3 (postArrayBuffer_ "http://127.0.0.1:8081/post" body []) :: IO (Either (Response JSON.Value) (Response ())))
        case postResult of
          Right Response{ status = postStatus } -> postStatus `shouldBe` Just 200
          Left _ -> False `shouldBe` True
        putResult <- liftIO (retryFetch 3 (putArrayBuffer_ "http://127.0.0.1:8081/put" body []) :: IO (Either (Response JSON.Value) (Response ())))
        case putResult of
          Right Response{ status = putStatus } -> putStatus `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should getUint8Array_, postUint8Array_, and putUint8Array_ successfully" $ do
        Right Response{..} <-
          liftIO (retryFetch 3 (getUint8Array_ "http://127.0.0.1:8081/bytes/16?seed=42" []) :: IO (Either (Response JSON.Value) (Response Uint8Array)))
        status `shouldBe` Just 200
        case body of
          Uint8Array raw -> do
            len <- liftIO (fromJSValUnchecked =<< raw ! "length")
            len `shouldBe` (16 :: Int)
            bytes <- liftIO (readBytes raw 16)
            bytes `shouldBe` seededBytes
        postResult <- liftIO (retryFetch 3 (postUint8Array_ "http://127.0.0.1:8081/post" body []) :: IO (Either (Response JSON.Value) (Response ())))
        case postResult of
          Right Response{ status = postStatus } -> postStatus `shouldBe` Just 200
          Left _ -> False `shouldBe` True
        putResult <- liftIO (retryFetch 3 (putUint8Array_ "http://127.0.0.1:8081/put" body []) :: IO (Either (Response JSON.Value) (Response ())))
        case putResult of
          Right Response{ status = putStatus } -> putStatus `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should getFormData_ report an HTTP error status" $ do
        -- dmj: the local echo server has no GET endpoint that responds with a
        -- real multipart/form-data body, so only the error path is exercised here.
        result <- liftIO (getFormData_ "http://127.0.0.1:8081/status/404" [] :: IO (Either (Response JSON.Value) (Response FormData)))
        case result of
          Left Response{..} -> status `shouldBe` Just 404
          Right _ -> False `shouldBe` True

      it "Should postFormData_ successfully" $ do
        fd <- liftIO $ do
          raw <- new (jsg "FormData") ()
          _ <- raw # "append" $ ("key" :: MisoString, "value" :: MisoString)
          pure (FormData raw)
        result <- liftIO (retryFetch 3 (postFormData_ "http://127.0.0.1:8081/post" fd []) :: IO (Either (Response JSON.Value) (Response ())))
        case result of
          Right Response{..} -> status `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should putFormData_ successfully" $ do
        fd <- liftIO $ do
          raw <- new (jsg "FormData") ()
          _ <- raw # "append" $ ("key" :: MisoString, "value" :: MisoString)
          pure (FormData raw)
        result <- liftIO (retryFetch 3 (putFormData_ "http://127.0.0.1:8081/put" fd []) :: IO (Either (Response JSON.Value) (Response ())))
        case result of
          Right Response{..} -> status `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should postImage_ successfully" $ do
        img <- liftIO (newImage "http://127.0.0.1:8081/image/png")
        result <- liftIO (retryFetch 3 (postImage_ "http://127.0.0.1:8081/post" img []) :: IO (Either (Response JSON.Value) (Response ())))
        case result of
          Right Response{..} -> status `shouldBe` Just 200
          Left _ -> False `shouldBe` True

      it "Should putImage_ successfully" $ do
        img <- liftIO (newImage "http://127.0.0.1:8081/image/png")
        result <- liftIO (retryFetch 3 (putImage_ "http://127.0.0.1:8081/put" img []) :: IO (Either (Response JSON.Value) (Response ())))
        case result of
          Right Response{..} -> status `shouldBe` Just 200
          Left _ -> False `shouldBe` True
-----------------------------------------------------------------------------
dataArrayTests :: Test ()
dataArrayTests = do
    describe "Miso.Data.Array tests" $ do
      it "Should create a new array" $ do
        (`shouldBe` 0) =<< liftIO (Array.size =<< (Array.new :: IO (Array.Array Int)))

      it "Should create a new array from a list" $ do
        (`shouldBe` [1,2,3]) =<< liftIO (Array.toList =<< Array.fromList [1,2,3 :: Int])
        (`shouldBe` []) =<< liftIO (Array.toList =<< Array.fromList ([] :: [Int]))

      it "Should insert a new element into an array" $ do
        array <- liftIO $ Array.fromList [0 :: Int]
        liftIO (Array.insert 0 (1 :: Int) array)
        (`shouldBe` [1 :: Int]) =<<
          liftIO (Array.toList array)

      it "Should push an element onto an array" $ do
        array <- liftIO $ Array.fromList [1,2,3 :: Int]
        liftIO (Array.push (4 :: Int) array)
        (`shouldBe` [1,2,3 :: Int,4]) =<< liftIO (Array.toList array)

      it "Should lookup an element from an array" $ do
        array <- liftIO $ Array.fromList [10 :: Int]
        (`shouldBe` (Just 10)) =<< liftIO (Array.lookup (0 :: Int) array)
        (`shouldBe` Nothing) =<< liftIO (Array.lookup (1 :: Int) array)

      it "Should (!?) an element onto an array" $ do
        array <- liftIO $ Array.fromList [10 :: Int]
        (`shouldBe` 10) =<< liftIO ((0 :: Int) Array.!? array)

      it "Should size on an array" $ do
        array <- liftIO $ Array.fromList [10 :: Int]
        (`shouldBe` 1) =<< liftIO (Array.size array)

      it "Should null on an array" $ do
        x <- liftIO $ Array.fromList [10 :: Int]
        (`shouldBe` False) =<< liftIO (Array.null x)
        (`shouldBe` True) =<< liftIO (Array.null =<< Array.new)

      it "Should member on an array" $ do
        x <- liftIO $ Array.fromList [10 :: Int]
        (`shouldBe` True) =<<
          liftIO (Array.member (10 :: Int) x)

      it "Should singleton into an array" $ do
        x <- liftIO $ Array.singleton (10 :: Int)
        (`shouldBe` 1) =<< liftIO (Array.size x)

      it "Should pop an array" $ do
        arr <- liftIO $ Array.fromList [1,2,3 :: Int]
        (`shouldBe` Just 3) =<< liftIO (Array.pop arr)
        (`shouldBe` 2) =<< liftIO (Array.size arr)

        x :: Array.Array Int <- liftIO Array.new
        (`shouldBe` Nothing) =<< liftIO (Array.pop x)

      it "Should shift an array" $ do
        xs <- liftIO $ Array.fromList [1,2,3 :: Int]
        (`shouldBe` Just 1) =<< liftIO (Array.shift xs)
        (`shouldBe` Just 2) =<< liftIO (Array.shift xs)
        (`shouldBe` Just 3) =<< liftIO (Array.shift xs)
        (`shouldBe` Nothing) =<< liftIO (Array.shift xs)

      it "Should unshift an array" $ do
        xs <- liftIO Array.new
        liftIO $ Array.unshift (1::Int) xs
        liftIO $ Array.unshift (2::Int) xs
        liftIO $ Array.unshift (3::Int) xs
        (`shouldBe` [3,2,1]) =<< liftIO (Array.toList xs)

      it "Should reverse an array" $ do
        xs <- liftIO $ Array.fromList [1,2,3 :: Int]
        liftIO (Array.reverse xs)
        (`shouldBe` [3,2::Int, 1]) =<< liftIO (Array.toList xs)

      it "Should splice an array" $ do
        xs <- liftIO $ Array.fromList ["angel", "clown", "trumpet", "sturgeon" :: MisoString]
        ys <- liftIO (Array.splice 0 2 ["parrot", "anemone", "blue" :: MisoString] xs)
        (`shouldBe` ["parrot", "anemone", "blue", "trumpet", "sturgeon" :: MisoString])
          =<< liftIO (Array.toList xs)
        (`shouldBe` ["angel", "clown" :: MisoString]) =<< liftIO (Array.toList ys)
-----------------------------------------------------------------------------
dateTests :: Test ()
dateTests = do
    describe "Miso.Date tests" $ do
      it "Should set and get UTC components" $ do
        date <- liftIO D.new
        _ <- liftIO $ D.setUTCFullYear 2020 (Just 0) (Just 2) date
        _ <- liftIO $ D.setUTCHours 3 (Just 4) (Just 5) (Just 6) date
        (`shouldBe` 2020) =<< liftIO (D.getUTCFullYear date)
        (`shouldBe` 0) =<< liftIO (D.getUTCMonth date)
        (`shouldBe` 2) =<< liftIO (D.getUTCDate date)
        (`shouldBe` 3) =<< liftIO (D.getUTCHours date)
        (`shouldBe` 4) =<< liftIO (D.getUTCMinutes date)
        (`shouldBe` 5) =<< liftIO (D.getUTCSeconds date)
        (`shouldBe` 6) =<< liftIO (D.getUTCMilliseconds date)

      it "Should set and get time in milliseconds" $ do
        date <- liftIO D.new
        _ <- liftIO $ D.setTime 0 date
        (`shouldBe` 0.0) =<< liftIO (D.getTime date)
        (`shouldBe` 0.0) =<< liftIO (D.valueOf date)

      it "Should produce string conversions" $ do
        date <- liftIO D.new
        dateString <- liftIO (D.toDateString date)
        isoString <- liftIO (D.toISOString date)
        utcString <- liftIO (D.toUTCString date)
        (`shouldSatisfy` (/= "")) dateString
        (`shouldSatisfy` (/= "")) isoString
        (`shouldSatisfy` (/= "")) utcString
-----------------------------------------------------------------------------
jsonDecodePureTests :: Test ()
jsonDecodePureTests = do
    describe "Miso.JSON decodePure tests" $ do
      it "Should not decode \"foo\"" $ do
        decodePure "foo" `shouldSatisfy` isLeft
      it "Should decode an empty string \"\"" $ do
        decodePure "\"\"" `shouldBe` Right (JSON.String "")
      it "Should not decode empty input" $ do
        decodePure "" `shouldSatisfy` isLeft
      it "Should decode null" $ do
        decodePure "null" `shouldBe` Right JSON.Null
      it "Should decode true" $ do
        decodePure "true" `shouldBe` Right (JSON.Bool True)
      it "Should decode false" $ do
        decodePure "false" `shouldBe` Right (JSON.Bool False)
      it "Should decode a positive number" $ do
        decodePure "2" `shouldBe` Right (JSON.Number 2.0)
      it "Should decode a negative number" $ do
        decodePure "-2" `shouldBe` Right (JSON.Number (-2.0))
      it "Should decode a number w/ an exponential" $ do
        decodePure "2.2e4" `shouldBe` Right (JSON.Number 2.2e4)
        decodePure "2.2E4" `shouldBe` Right (JSON.Number 2.2e4)
        decodePure "2.2E+4" `shouldBe` Right (JSON.Number 2.2e+4)
        decodePure "2.2E-4" `shouldBe` Right (JSON.Number 2.2e-4)
        decodePure "2.2e+4" `shouldBe` Right (JSON.Number 2.2e+4)
        decodePure "2.2e-4" `shouldBe` Right (JSON.Number 2.2e-4)
      it "Should decode a string" $ do
        decodePure "\"a foo bar \"" `shouldBe` Right (JSON.String "a foo bar ")
      it "Should decode an empty list" $ do
        decodePure "[]" `shouldBe` Right (jsonArray [])
      it "Should decode an empty with an empty string" $ do
        decodePure "[\"\"]" `shouldBe` Right (jsonArray [ JSON.String "" ])
      it "Should decode an empty object" $ do
        decodePure "{}" `shouldBe` Right (JSON.Object mempty)
      it "Should decode a homogenous list" $ do
        decodePure "[1,2,3]" `shouldBe`
          Right (jsonArray [JSON.Number 1, JSON.Number 2, JSON.Number 3])
      it "Should decode a heterogenous list" $ do
        decodePure "[1,true,null]" `shouldBe`
          Right (jsonArray [JSON.Number 1, JSON.Bool True, JSON.Null])
        decodePure "{\"a\":true,\"b\":1.1}"
          `shouldBe` Right (JSON.object [("a",JSON.Bool True),("b",JSON.Number 1.1)])
-----------------------------------------------------------------------------
jsonEitherDecodeTests :: Test ()
jsonEitherDecodeTests = do
    describe "Miso.JSON eitherDecode tests" $ do
      it "Should decode valid JSON" $ do
        (JSON.eitherDecode "{ \"a\": 1 }" :: Either MisoString JSON.Value)
          `shouldSatisfy` isRight
      it "Should return Left for text after the JSON value, not throw" $ do
        -- JSON.parse throws a SyntaxError here; eitherDecode must not.
        (JSON.eitherDecode "{ \"a\": 1 }x" :: Either MisoString JSON.Value)
          `shouldSatisfy` isLeft
      it "Should return Left for invalid JSON, not throw" $ do
        (JSON.eitherDecode "x" :: Either MisoString JSON.Value)
          `shouldSatisfy` isLeft
      it "Should not decode invalid JSON as null for a type that accepts null" $ do
        (JSON.eitherDecode "nul" :: Either MisoString (Maybe Int))
          `shouldSatisfy` isLeft
      it "Should still decode null" $ do
        (JSON.eitherDecode "null" :: Either MisoString (Maybe Int))
          `shouldBe` Right Nothing
-----------------------------------------------------------------------------
toHtmlEscapingTests :: Test ()
toHtmlEscapingTests = do
    describe "toHtml escaping tests" $ do
      it "Should render a textarea's value as its escaped content" $ do
        toHtml (textarea_ [ value_ "{ \"a\": 1 } <b>" ] :: View () () () Action)
          `shouldBe` "<textarea>{ &quot;a&quot;: 1 } &lt;b&gt;</textarea>"
      it "Should render an empty textarea value as no content, not a space" $ do
        toHtml (textarea_ [ value_ "" ] :: View () () () Action)
          `shouldBe` "<textarea></textarea>"
      it "Should keep a textarea value's leading newline" $ do
        toHtml (textarea_ [ value_ "\nfoo" ] :: View () () () Action)
          `shouldBe` "<textarea>\n\nfoo</textarea>"
      it "Should escape a quote, ampersand and angle brackets in an attribute value" $ do
        toHtml (div_ [ Miso.Html.Property.title_ "a\"b&c<d>" ] [] :: View () () () Action)
          `shouldBe` "<div title=\"a&quot;b&amp;c&lt;d&gt;\"></div>"
      it "Should escape class names" $ do
        toHtml (div_ [ classList_ [ ("a\"b", True) ] ] [] :: View () () () Action)
          `shouldBe` "<div class=\"a&quot;b\"></div>"
-----------------------------------------------------------------------------
jsonGenericEncodingTests :: Test ()
jsonGenericEncodingTests = do
    describe "Miso.JSON generic encoding tests" $ do
#ifndef __MHS__
      -- Nullary sum constructors → bare String (allNullaryToStringTag = True)
      it "encodes nullary sum constructors as bare strings" $ do
        JSON.toJSON Red   `shouldBe` JSON.String "Red"
        JSON.toJSON Green `shouldBe` JSON.String "Green"
        JSON.toJSON Blue  `shouldBe` JSON.String "Blue"
      it "round-trips nullary sum constructors" $ do
        (JSON.fromJSON (JSON.toJSON Red)   :: JSON.Result Color) `shouldBe` JSON.Success Red
        (JSON.fromJSON (JSON.toJSON Green) :: JSON.Result Color) `shouldBe` JSON.Success Green
        (JSON.fromJSON (JSON.toJSON Blue)  :: JSON.Result Color) `shouldBe` JSON.Success Blue
#endif
      -- Single-constructor record → flat object, no tag
      it "encodes single-constructor records as flat objects" $ do
        JSON.toJSON (Point 3 4)
          `shouldBe` JSON.object [("px", JSON.Number 3), ("py", JSON.Number 4)]
      it "round-trips single-constructor records" $ do
        (JSON.fromJSON (JSON.toJSON (Point 3 4)) :: JSON.Result Point)
          `shouldBe` JSON.Success (Point 3 4)
#ifndef __MHS__
      -- Single-constructor positional → unwrapped value
      it "encodes single-constructor positional as unwrapped value" $ do
        JSON.toJSON (Wrapper 42) `shouldBe` JSON.Number 42
      it "round-trips single-constructor positional" $ do
        (JSON.fromJSON (JSON.toJSON (Wrapper 42)) :: JSON.Result Wrapper)
          `shouldBe` JSON.Success (Wrapper 42)
      -- Single-constructor with a list field: the whole array is the field value,
      -- not spread as multiple positional elements (parseProd gFieldCount fix)
      it "encodes single-constructor list field as bare array" $ do
        JSON.toJSON (WrapperList ["x", "y", "z"])
          `shouldBe` jsonArray [JSON.String "x", JSON.String "y", JSON.String "z"]
      it "round-trips single-constructor list field" $ do
        (JSON.fromJSON (JSON.toJSON (WrapperList ["x", "y", "z"])) :: JSON.Result WrapperList)
          `shouldBe` JSON.Success (WrapperList ["x", "y", "z"])
      it "round-trips single-constructor empty list field" $ do
        (JSON.fromJSON (JSON.toJSON (WrapperList [])) :: JSON.Result WrapperList)
          `shouldBe` JSON.Success (WrapperList [])
      -- Sum positional: 1 field → {"tag":"C","contents":v}
      it "encodes sum single-field constructor with contents" $ do
        JSON.toJSON (Circle 5.0)
          `shouldBe` JSON.object [("tag", JSON.String "Circle"), ("contents", JSON.Number 5.0)]
      -- Sum positional: 2 fields → {"tag":"C","contents":[v1,v2]}
      it "encodes sum multi-field positional constructor with contents array" $ do
        JSON.toJSON (Rectangle 3.0 4.0)
          `shouldBe` JSON.object
            [ ("tag", JSON.String "Rectangle")
            , ("contents", jsonArray [JSON.Number 3.0, JSON.Number 4.0])
            ]
      -- Sum nullary → {"tag":"C"}
      it "encodes sum nullary constructor as tagged object" $ do
        JSON.toJSON Dot `shouldBe` JSON.object [("tag", JSON.String "Dot")]
      it "round-trips sum positional constructors" $ do
        (JSON.fromJSON (JSON.toJSON (Circle 5.0))       :: JSON.Result Shape) `shouldBe` JSON.Success (Circle 5.0)
        (JSON.fromJSON (JSON.toJSON (Rectangle 3.0 4.0)) :: JSON.Result Shape) `shouldBe` JSON.Success (Rectangle 3.0 4.0)
        (JSON.fromJSON (JSON.toJSON Dot)                :: JSON.Result Shape) `shouldBe` JSON.Success Dot
      -- Sum record → {"tag":"C","field1":v1,...}
      it "encodes sum record constructors with tag and flat fields" $ do
        JSON.toJSON (Cat "Mittens" 9)
          `shouldBe` JSON.object
            [ ("tag",     JSON.String "Cat")
            , ("catName", JSON.String "Mittens")
            , ("lives",   JSON.Number 9)
            ]
        JSON.toJSON (Dog "Rex" 3)
          `shouldBe` JSON.object
            [ ("tag",     JSON.String "Dog")
            , ("dogName", JSON.String "Rex")
            , ("tricks",  JSON.Number 3)
            ]
      it "round-trips sum record constructors" $ do
        (JSON.fromJSON (JSON.toJSON (Cat "Mittens" 9)) :: JSON.Result Animal)
          `shouldBe` JSON.Success (Cat "Mittens" 9)
        (JSON.fromJSON (JSON.toJSON (Dog "Rex" 3)) :: JSON.Result Animal)
          `shouldBe` JSON.Success (Dog "Rex" 3)
      -- Record with Maybe field present
      it "encodes record with present Maybe field" $ do
        JSON.toJSON (Profile "dmjio" (Just "Haskell hacker"))
          `shouldBe` JSON.object
            [ ("handle", JSON.String "dmjio")
            , ("bio",    JSON.String "Haskell hacker")
            ]
      -- Record with Maybe field absent → null
      it "encodes record with absent Maybe field as null" $ do
        JSON.toJSON (Profile "dmjio" Nothing)
          `shouldBe` JSON.object
            [ ("handle", JSON.String "dmjio")
            , ("bio",    JSON.Null)
            ]
      it "round-trips record with Maybe field present" $ do
        (JSON.fromJSON (JSON.toJSON (Profile "dmjio" (Just "Haskell hacker"))) :: JSON.Result Profile)
          `shouldBe` JSON.Success (Profile "dmjio" (Just "Haskell hacker"))
      it "round-trips record with Maybe field absent" $ do
        (JSON.fromJSON (JSON.toJSON (Profile "dmjio" Nothing)) :: JSON.Result Profile)
          `shouldBe` JSON.Success (Profile "dmjio" Nothing)
      -- omitNothingFields
      it "omits Nothing fields when omitNothingFields = True" $ do
        let opts = JSON.defaultOptions { JSON.omitNothingFields = True }
        JSON.genericToJSON opts (Profile "dmjio" Nothing)
          `shouldBe` JSON.object [("handle", JSON.String "dmjio")]
      it "keeps Nothing fields as null when omitNothingFields = False" $ do
        JSON.toJSON (Profile "dmjio" Nothing)
          `shouldBe` JSON.object
            [("handle", JSON.String "dmjio"), ("bio", JSON.Null)]
      -- constructorTagModifier
      it "applies constructorTagModifier to sum tags" $ do
        let opts = JSON.defaultOptions
              { JSON.constructorTagModifier = map toLower
              , JSON.allNullaryToStringTag  = False
              }
        JSON.genericToJSON opts Red   `shouldBe` JSON.object [("tag", JSON.String "red")]
        JSON.genericToJSON opts Green `shouldBe` JSON.object [("tag", JSON.String "green")]
      it "applies constructorTagModifier to nullary string tags" $ do
        let opts = JSON.defaultOptions
              { JSON.constructorTagModifier = map toLower }
        JSON.genericToJSON opts Red   `shouldBe` JSON.String "red"
        JSON.genericToJSON opts Green `shouldBe` JSON.String "green"
      -- Single-field constructor whose field is a list type.
      -- Exercises the parseTaggedCon gFieldCount == 1 fix: the whole
      -- "contents" array must be passed as one value, not spread.
      it "encodes single-field list constructor as {tag, contents:[...]}" $ do
        JSON.toJSON (NestedList ["a", "b", "c"])
          `shouldBe` JSON.object
            [ ("tag",      JSON.String "NestedList")
            , ("contents", jsonArray [JSON.String "a", JSON.String "b", JSON.String "c"])
            ]
      it "round-trips single-field list constructor" $ do
        (JSON.fromJSON (JSON.toJSON (NestedList ["a", "b", "c"])) :: JSON.Result NestedList)
          `shouldBe` JSON.Success (NestedList ["a", "b", "c"])
      it "round-trips single-field empty-list constructor" $ do
        (JSON.fromJSON (JSON.toJSON (NestedList [])) :: JSON.Result NestedList)
          `shouldBe` JSON.Success (NestedList [])
      it "round-trips nullary sibling of single-field list constructor" $ do
        (JSON.fromJSON (JSON.toJSON EmptyNested) :: JSON.Result NestedList)
          `shouldBe` JSON.Success EmptyNested
#if !defined(__MHS__)
      -- #3: omitNothingFields = True decode — missing key decodes as Nothing
      it "decodes missing key as Nothing when omitNothingFields was used" $ do
        let opts = JSON.defaultOptions { JSON.omitNothingFields = True }
            encoded = JSON.genericToJSON opts (Profile "dmjio" Nothing)
        -- encoded = {"handle":"dmjio"} — no "bio" key at all
        (JSON.fromJSON encoded :: JSON.Result Profile)
          `shouldBe` JSON.Success (Profile "dmjio" Nothing)
#endif
      -- #5: fieldLabelModifier round-trip
      it "round-trips record with fieldLabelModifier (camelTo2 '_')" $ do
        let opts = JSON.defaultOptions { JSON.fieldLabelModifier = JSON.camelTo2 '_' }
            val  = JSON.genericToJSON opts (CamelRecord "John" "Doe")
        val `shouldBe` JSON.object
          [ ("first_name", JSON.String "John")
          , ("last_name",  JSON.String "Doe")
          ]
        -- decoding with default opts fails (looks for "firstName")
        (JSON.fromJSON val :: JSON.Result CamelRecord)
          `shouldSatisfy` isError
        -- decoding with matching opts succeeds
        JSON.parseEither (JSON.genericParseJSON opts) val
          `shouldBe` Right (CamelRecord "John" "Doe")
#endif
      -- #7: full string round-trip via encodePure / decodePure
      it "round-trips Point through encodePure/decodePure" $ do
        let s = JSON.encodePure (Point 7 8)
            result = do
              v <- decodePure s
              case JSON.fromJSON v of
                JSON.Success x -> Right (x :: Point)
                JSON.Error e   -> Left (S.unpack e)
        result `shouldBe` Right (Point 7 8)
#ifndef __MHS__
      it "round-trips Animal through encodePure/decodePure" $ do
        let s = JSON.encodePure (Cat "Mittens" 9)
            result = do
              v <- decodePure s
              case JSON.fromJSON v of
                JSON.Success x -> Right (x :: Animal)
                JSON.Error e   -> Left (S.unpack e)
        result `shouldBe` Right (Cat "Mittens" 9)
      it "round-trips NestedList through encodePure/decodePure" $ do
        let s = JSON.encodePure (NestedList ["a", "b"])
            result = do
              v <- decodePure s
              case JSON.fromJSON v of
                JSON.Success x -> Right (x :: NestedList)
                JSON.Error e   -> Left (S.unpack e)
        result `shouldBe` Right (NestedList ["a", "b"])
      -- #8: parseProd 0-field constructor only accepts Array []
      it "encodes 0-field constructor as Array []" $ do
        JSON.toJSON Nullary `shouldBe` jsonArray []
      it "round-trips 0-field constructor" $ do
        (JSON.fromJSON (JSON.toJSON Nullary) :: JSON.Result Nullary)
          `shouldBe` JSON.Success Nullary
      it "rejects non-Array for 0-field constructor" $ do
        (JSON.fromJSON (JSON.String "Nullary") :: JSON.Result Nullary)
          `shouldSatisfy` \case
            JSON.Error _ -> True
            _            -> False
      -- #9: parseProd multi-field non-record rejects non-Array
      it "rejects non-Array for multi-field positional constructor" $ do
        (JSON.fromJSON (JSON.String "oops") :: JSON.Result Shape)
          `shouldSatisfy` \case
            JSON.Error _ -> True
            _            -> False
#endif
      -- #10: encodePure escapes special characters in strings (Bug 2 fix)
      it "encodePure escapes double quotes in strings" $ do
        JSON.encodePure (JSON.String "say \"hello\"")
          `shouldBe` "\"say \\\"hello\\\"\""
      it "encodePure escapes backslashes in strings" $ do
        JSON.encodePure (JSON.String "back\\slash")
          `shouldBe` "\"back\\\\slash\""
      it "encodePure escapes special chars in object keys" $ do
        JSON.encodePure (JSON.object [("ke\"y", JSON.Bool True)])
          `shouldBe` "{\"ke\\\"y\":true}"
-----------------------------------------------------------------------------
jsonStringVsListEncodingTests :: Test ()
jsonStringVsListEncodingTests = do
    -- toJSONList: String (i.e. [Char]) serializes as a JSON string while
    -- other lists serialize as JSON arrays. This replaces the old
    -- OVERLAPPING/OVERLAPPABLE ToJSON String / ToJSON [a] instances.
    describe "Miso.JSON String vs list encoding (toJSONList) tests" $ do
      -- String ([Char]) encodes as a JSON string, not an array of chars
      it "encodes String as a JSON string" $ do
        JSON.toJSON ("hello" :: String) `shouldBe` JSON.String "hello"
      it "encodes a Char as a single-character JSON string" $ do
        JSON.toJSON 'a' `shouldBe` JSON.String "a"
      -- the empty String is "" (a string), not [] (an array): the Char
      -- toJSONList specialization wins over the default Array encoding
      it "encodes empty String as an empty JSON string, not an empty array" $ do
        JSON.toJSON ("" :: String) `shouldBe` JSON.String ""
      -- [a] for non-Char encodes as a JSON array (default toJSONList)
      it "encodes [Int] as a JSON array" $ do
        JSON.toJSON ([1,2,3] :: [Int])
          `shouldBe` jsonArray [JSON.Number 1, JSON.Number 2, JSON.Number 3]
      it "encodes empty [Int] as an empty JSON array" $ do
        JSON.toJSON ([] :: [Int]) `shouldBe` jsonArray []
      -- [String] is an array of JSON strings (each element via the Char path)
      it "encodes [String] as an array of JSON strings" $ do
        JSON.toJSON (["foo", "bar"] :: [String])
          `shouldBe` jsonArray [JSON.String "foo", JSON.String "bar"]
      -- nested lists still nest as arrays
      it "encodes [[Int]] as a JSON array of arrays" $ do
        JSON.toJSON ([[1,2],[3]] :: [[Int]])
          `shouldBe` jsonArray
            [ jsonArray [JSON.Number 1, JSON.Number 2]
            , jsonArray [JSON.Number 3]
            ]
      -- round-trips through toJSON/fromJSON
      it "round-trips String through toJSON/fromJSON" $ do
        (JSON.fromJSON (JSON.toJSON ("hello world" :: String)) :: JSON.Result String)
          `shouldBe` JSON.Success "hello world"
      it "round-trips empty String through toJSON/fromJSON" $ do
        (JSON.fromJSON (JSON.toJSON ("" :: String)) :: JSON.Result String)
          `shouldBe` JSON.Success ""
      it "round-trips [Int] through toJSON/fromJSON" $ do
        (JSON.fromJSON (JSON.toJSON ([1,2,3] :: [Int])) :: JSON.Result [Int])
          `shouldBe` JSON.Success [1,2,3]
      it "round-trips [String] through toJSON/fromJSON" $ do
        (JSON.fromJSON (JSON.toJSON (["foo","bar"] :: [String])) :: JSON.Result [String])
          `shouldBe` JSON.Success ["foo","bar"]
      it "round-trips [[Int]] through toJSON/fromJSON" $ do
        (JSON.fromJSON (JSON.toJSON ([[1,2],[3]] :: [[Int]])) :: JSON.Result [[Int]])
          `shouldBe` JSON.Success [[1,2],[3]]
      -- full string round-trips via encodePure / decodePure
      it "round-trips String through encodePure/decodePure" $ do
        let s = JSON.encodePure ("a \"quoted\" string" :: String)
            result = do
              v <- decodePure s
              case JSON.fromJSON v of
                JSON.Success x -> Right (x :: String)
                JSON.Error e   -> Left (S.unpack e)
        result `shouldBe` Right "a \"quoted\" string"
      it "round-trips [Int] through encodePure/decodePure" $ do
        let s = JSON.encodePure ([1,2,3] :: [Int])
            result = do
              v <- decodePure s
              case JSON.fromJSON v of
                JSON.Success x -> Right (x :: [Int])
                JSON.Error e   -> Left (S.unpack e)
        result `shouldBe` Right [1,2,3]
-----------------------------------------------------------------------------
dataMapTests :: Test ()
dataMapTests = do
    describe "Miso.Data.Map tests" $ do
      it "should construct a Map from a list and perform operations" $ do
        m <- liftIO (MDM.fromList [(1 :: Int, "foo" :: MisoString), (2 :: Int, "bar" :: MisoString)])
        (`shouldBe` 2)            =<< liftIO (MDM.size m)
        (`shouldBe` (Just "foo")) =<< liftIO (MDM.lookup 1 m)
        (`shouldBe` (Just "bar")) =<< liftIO (MDM.lookup 2 m)
        (`shouldBe` Nothing)      =<< liftIO (MDM.lookup 3 m)
        (`shouldBe` True)         =<< liftIO (MDM.has 1 m)
        (`shouldBe` True)         =<< liftIO (MDM.has 2 m)
        (`shouldBe` False)        =<< liftIO (MDM.has 3 m)
        (`shouldBe` True)         =<< liftIO (MDM.delete 1 m)
        (`shouldBe` False)        =<< liftIO (MDM.has 1 m)
        (`shouldBe` ())           =<< liftIO (MDM.clear m)
        (`shouldBe` 0)            =<< liftIO (MDM.size m)
-----------------------------------------------------------------------------
dataSetTests :: Test ()
dataSetTests = do
    describe "Miso.Data.Set tests" $ do
      it "should construct a Set from a list and perform operations" $ do
        m <- liftIO (MDS.fromList [1 :: Int .. 10])
        (`shouldBe` 10)    =<< liftIO (MDS.size m)
        (`shouldBe` 10)    =<< liftIO (MDS.size m)
        (`shouldBe` True)  =<< liftIO (MDS.member 1 m)
        (`shouldBe` False) =<< liftIO (MDS.member 11 m)
        (`shouldBe` True)  =<< liftIO (MDS.delete 1 m)
        (`shouldBe` 9)     =<< liftIO (MDS.size m)
        (`shouldBe` ())    =<< liftIO (MDS.clear m)
        (`shouldBe` 0)     =<< liftIO (MDS.size m)
        x <- liftIO (MDS.fromList [1 :: Int .. 10])
        y <- liftIO (MDS.fromList [11 :: Int .. 20])
        z <- liftIO (MDS.union x y)
        (`shouldBe` 20) =<< liftIO (MDS.size z)
        w <- liftIO (MDS.intersection x y)
        (`shouldBe` 0) =<< liftIO (MDS.size w)
        k <- liftIO (MDS.difference x y)
        (`shouldBe` 20) =<< liftIO (MDS.size k)
        (`shouldBe` True) =<< liftIO (MDS.isSubset k k)
        (`shouldBe` False) =<< liftIO (MDS.isSubset x y)
        (`shouldBe` True) =<< liftIO (MDS.isSuperset k k)
        (`shouldBe` False) =<< liftIO (MDS.isSuperset x y)
        (`shouldBe` False) =<< liftIO (MDS.isDisjoint k k)
        (`shouldBe` True) =<< liftIO (MDS.isDisjoint x y)
-----------------------------------------------------------------------------
inlineJSQQTests :: Test ()
inlineJSQQTests = do
#if !defined(__MHS__)
    describe "inline JS QQ tests" $ do
      it "should use inline JS to calc factorial" $
        (`shouldBe` 120) =<< liftIO (factorial 5)
      it "should use inline JS to square a number" $
        (`shouldBe` 25) =<< liftIO (square 5)
#endif
    pure ()
-----------------------------------------------------------------------------
randomTests :: Test ()
randomTests = do
    describe "Miso.Random tests" $ do
      it "Should generate some random numbers" $ do
        let xs = flip evalState (mkStdGen 0) $ replicateM 10 (state next)
        length xs `shouldBe` 10

      it "Should pick a random seed every time" $ do
        stdgen <- liftIO newStdGen
        let xs = flip evalState stdgen $ replicateM 10 (state next)
        stdgen' <- liftIO newStdGen
        let ys = flip evalState stdgen' $ replicateM 10 (state next)
        xs `shouldNotBe` ys

      it "Should generate the same random numbers using the same seed" $ do
        let xs = flip evalState (mkStdGen 0) $ replicateM 10 (state next)
        let ys = flip evalState (mkStdGen 0) $ replicateM 10 (state next)
        xs `shouldBe` ys

      it "Should generate different random numbers using different seeds" $ do
        let xs = flip evalState (mkStdGen 1) $ replicateM 10 (state next)
        let ys = flip evalState (mkStdGen 2) $ replicateM 10 (state next)
        xs `shouldNotBe` ys
-----------------------------------------------------------------------------
uuidTests :: Test ()
uuidTests = do
    describe "Miso.UUID tests" $ do
      let u = UUID.fromWords64 0x550e8400e29b41d4 0xa716446655440000
          sample = "550e8400-e29b-41d4-a716-446655440000"
      it "Should parse a UUID, normalizing to lowercase" $ do
        UUID.fromString sample `shouldBe` Just u
        UUID.fromString "550E8400-E29B-41D4-A716-446655440000" `shouldBe` Just u
        UUID.toString u `shouldBe` sample
      it "Should reject malformed UUIDs" $ do
        UUID.fromString "" `shouldBe` Nothing
        UUID.fromString "550e8400-e29b-41d4-a716-44665544000" `shouldBe` Nothing
        UUID.fromString "550e8400-e29b-41d4-a716-4466554400000" `shouldBe` Nothing
        UUID.fromString "550e8400xe29b-41d4-a716-446655440000" `shouldBe` Nothing
        UUID.fromString "g50e8400-e29b-41d4-a716-446655440000" `shouldBe` Nothing
      it "Should show and read the unquoted form" $ do
        show u `shouldBe` sample
        show (Just u) `shouldBe` ("Just " <> sample)
        read (" " <> sample) `shouldBe` u
        reads (sample <> " rest") `shouldBe` [(u, " rest")]
        (reads "nope" :: [(UUID, String)]) `shouldBe` []
      it "Should convert to and from words" $ do
        UUID.toWords64 u `shouldBe` (0x550e8400e29b41d4, 0xa716446655440000)
        UUID.toWords u `shouldBe` (0x550e8400, 0xe29b41d4, 0xa7164466, 0x55440000)
        UUID.fromWords 0x550e8400 0xe29b41d4 0xa7164466 0x55440000 `shouldBe` u
      it "Should convert to and from bytes" $ do
        BL.unpack (UUID.toByteString u) `shouldBe`
          [ 0x55, 0x0e, 0x84, 0x00, 0xe2, 0x9b, 0x41, 0xd4
          , 0xa7, 0x16, 0x44, 0x66, 0x55, 0x44, 0x00, 0x00
          ]
        UUID.fromByteString (UUID.toByteString u) `shouldBe` Just u
        UUID.fromByteString (BL.pack [1, 2, 3]) `shouldBe` Nothing
      it "Should convert to and from Text and ASCII bytes" $ do
        UUID.toText u `shouldBe` T.pack sample
        UUID.fromText (UUID.toText u) `shouldBe` Just u
        UUID.fromASCIIBytes (UUID.toASCIIBytes u) `shouldBe` Just u
        UUID.fromLazyASCIIBytes (UUID.toLazyASCIIBytes u) `shouldBe` Just u
      it "Should recognize the nil UUID" $ do
        UUID.fromWords64 0 0 `shouldBe` UUID.nil
        UUID.toString UUID.nil `shouldBe` "00000000-0000-0000-0000-000000000000"
        UUID.toString (UUID.fromWords64 maxBound maxBound) `shouldBe` "ffffffff-ffff-ffff-ffff-ffffffffffff"
        UUID.null UUID.nil `shouldBe` True
        UUID.null u `shouldBe` False
      it "Should convert to and from MisoString" $ do
        toMisoString u `shouldBe` "550e8400-e29b-41d4-a716-446655440000"
        S.fromMisoStringEither "550e8400-e29b-41d4-a716-446655440000" `shouldBe` Right u
      it "Should encode and decode JSON" $ do
        JSON.toJSON u `shouldBe` JSON.String "550e8400-e29b-41d4-a716-446655440000"
        JSON.fromJSON (JSON.toJSON u) `shouldBe` JSON.Success u
        (JSON.fromJSON (JSON.String "nope") :: JSON.Result UUID) `shouldSatisfy` isError
      it "Should marshal to and from JSVal" $ do
        (`shouldBe` Just u) =<< liftIO (fromJSVal =<< toJSVal u)
      it "Should capture a UUID in a route" $ do
        fromRoute u `shouldBe` [ CaptureOrPathToken "550e8400-e29b-41d4-a716-446655440000" ]
        either (const Nothing) Just (toRoute (prettyRoute u)) `shouldBe` Just u
      it "Should generate distinct v4 UUIDs" $ do
        x <- liftIO UUID.nextRandom
        y <- liftIO UUID.nextRandom
        x `shouldNotBe` y
        UUID.fromString (UUID.toString x) `shouldBe` Just x
        take 1 (drop 14 (UUID.toString x)) `shouldBe` "4"
        take 1 (drop 19 (UUID.toString x)) `shouldSatisfy` (`elem` ["8", "9", "a", "b"])
-----------------------------------------------------------------------------
lensTests :: Test ()
lensTests = do
    describe "Miso.Lens tests" $ do
      it "Should convert between VL and Miso.Lens.Lens" $ do
        (fromVL (toVL this) %~ (+1)) 0 `shouldBe` 1
      it "Should ^." $ do
        (0 ^. this) `shouldBe` 0
      it "Should at on IntMap" $ do
        execState (Miso.Lens.at 0 ?= 10) (mempty :: IntMap Int) `shouldBe`
          IM.singleton 0 10
        execState (Miso.Lens.at 0 .= Nothing) (IM.singleton 0 10 :: IntMap Int) `shouldBe`
          mempty
      it "Should at on Map" $ do
        execState (Miso.Lens.at 'a' ?= 10) (mempty :: Map Char Int) `shouldBe`
          M.singleton 'a' 10
        execState (Miso.Lens.at 'a' .= Nothing) (M.singleton 'a' 10 :: Map Char Int) `shouldBe`
          mempty
      it "Should _1" $ do
        ((1,2) ^. _1) `shouldBe` 1
      it "Should compose" $ do
        ((1,(2, 3)) ^. (_1 `compose` _2)) `shouldBe` 2
      it "Should _2" $ do
        ((1,2) ^. _2) `shouldBe` 2
      it "Should .~" $ do
        (this .~ 0) 1 `shouldBe` 0
      it "Should set" $ do
        (Miso.Lens.set this 0) 1 `shouldBe` 0
      it "Should %~" $ do
        (this %~ (+1)) 0 `shouldBe` 1
      it "Should over" $ do
        (over this (+1)) 0 `shouldBe` 1
      it "Should +~" $ do
        (this +~ 1) 0 `shouldBe` 1
      it "Should *~" $ do
        (this *~ 2) 2 `shouldBe` 4
      it "Should -~" $ do
        (this -~ 1) 0 `shouldBe` (-1)
      it "Should //~" $ do
        (this //~ 2) 4 `shouldBe` 2.0
      it "Should %=" $ do
        (execState (this %= (+1)) 0) `shouldBe` 1
      it "Should modifying" $ do
        (execState (modifying this (+1)) 0) `shouldBe` 1
      it "Should %?=" $ do
        (execState (this %?= (+1)) Nothing) `shouldBe` Nothing
      it "Should +=" $ do
        (execState (this += 1) 0) `shouldBe` 1
      it "Should -=" $ do
        (execState (this -= 1) 0) `shouldBe` (-1)
      it "Should %?=" $ do
        (execState (this %?= (+1)) (Just 0)) `shouldBe` (Just 1)
      it "Should use" $ do
        (execState (use this) 0) `shouldBe` 0
      it "Should view" $ do
        (runReader (Miso.Lens.view this) 0) `shouldBe` 0
      it "Should .=" $ do
        (execState (this .= 1) 0) `shouldBe` 1
      it "Should assign" $ do
        (execState (assign this 1) 0) `shouldBe` 1
      it "Should *=" $ do
        (execState (this *= 2) 2) `shouldBe` 4
      it "Should <~" $ do
        (execState (this <~ pure 10) 0) `shouldBe` 10
      -- here
      it "Should <%=" $ do
        (evalState (this <%= (+1)) 0) `shouldBe` 1
      it "Should <.=" $ do
        (evalState (this <.= 1) 0) `shouldBe` 1
      it "Should <?=" $ do
        (evalState (this <?= 10) Nothing) `shouldBe` 10
      it "Should <<.=" $ do
        (runState (this <<.= 10) 0) `shouldBe` (0,10)
      it "Should <<%=" $ do
        (runState (this <<%= (+1)) 10) `shouldBe` (10,11)
      it "Should <>~" $ do
        (this <>~ ['b']) ['a'] `shouldBe` ['a','b']
      it "Should ?~" $ do
        (this ?~ 0) (Just 1) `shouldBe` (Just 0)
      it "Should At [a]" $ do
        (['a','b','c'] ^. Miso.Lens.at 1) `shouldBe` Just 'b'
        (['a','b','c'] & Miso.Lens.at 1 .~ (Just 'd')) `shouldBe` ['a','d','c']
        (['a','b','c'] & Miso.Lens.at 1 .~ Nothing) `shouldBe` ['a','c']
      it "Should At [a] edge cases" $ do
          ([0..10::Int] ^. Miso.Lens.at 100) `shouldBe` Nothing
          ([0..10::Int] ^. Miso.Lens.at (-100)) `shouldBe` Nothing
          ([0..10::Int] & Miso.Lens.at 100 .~ Just 5) `shouldBe` [0..10]
          ([0..10::Int] & Miso.Lens.at (-100) .~ Just 5) `shouldBe` [0..10]
          ([0..10::Int] & Miso.Lens.at 100 .~ Nothing) `shouldBe` [0..10]
          ([0..10::Int] & Miso.Lens.at (-100) .~ Nothing) `shouldBe` [0..10]
      it "Should review" $ do
        (review _Left 5 :: Either Int String) `shouldBe` Left 5
        (review _Right "x" :: Either Int String) `shouldBe` Right "x"
        (review _Just 5 :: Maybe Int) `shouldBe` Just 5
      it "Should ^?" $ do
        ((Left 5 :: Either Int String) ^? _Left) `shouldBe` Just 5
        ((Right "x" :: Either Int String) ^? _Left) `shouldBe` Nothing
        ((Right "x" :: Either Int String) ^? _Right) `shouldBe` Just "x"
        ((Left 5 :: Either Int String) ^? _Right) `shouldBe` Nothing
        ((Just 5 :: Maybe Int) ^? _Just) `shouldBe` Just 5
        ((Nothing :: Maybe Int) ^? _Nothing) `shouldBe` Just ()
        ((Just 5 :: Maybe Int) ^? _Nothing) `shouldBe` Nothing
      it "Should preview" $ do
        (runReader (preview _Left) (Left 5 :: Either Int String)) `shouldBe` Just 5
        (runReader (preview _Left) (Right "x" :: Either Int String)) `shouldBe` Nothing
        (runReader (preview _Right) (Right "x" :: Either Int String)) `shouldBe` Just "x"
      it "Should preuse" $ do
        (evalState (preuse _Left) (Left 5 :: Either Int String)) `shouldBe` Just 5
        (evalState (preuse _Left) (Right "x" :: Either Int String)) `shouldBe` Nothing
        (evalState (preuse _Right) (Right "x" :: Either Int String)) `shouldBe` Just "x"
-----------------------------------------------------------------------------
inlineJSTests :: Test ()
inlineJSTests = do
    describe "Inline JS tests" $ do
     it "Should use inline js" $ do
       (`shouldBe` 42) =<< liftIO (getAge (Person "larry" 42))
-----------------------------------------------------------------------------
routerTests :: Test ()
routerTests = do
    describe "Router tests" $ do
#ifndef __MHS__
      it "should call fromRoute on Index" $ do
        fromRoute Index `shouldBe` [ IndexToken ]
      it "should call fromRoute on Home" $ do
        fromRoute Home `shouldBe` [ CaptureOrPathToken "home" ]
      it "should call fromRoute on Widget" $ do
        fromRoute (Widget (Capture 10) (Path "foo") (Capture "other") (QueryParam (Just 12)) (QueryParam (Just 11)))
          `shouldBe` [ CaptureOrPathToken "widget"
                     , CaptureOrPathToken "10"
                     , CaptureOrPathToken "foo"
                     , CaptureOrPathToken "other"
                     , QueryParamToken "bar" (Just "12")
                     , QueryParamToken "lol" (Just "11")
                     ]
      it "should call toURI on Index" $ do
        toURI Index `shouldBe` URI "" "" mempty
      it "should call toURI on Home" $ do
        toURI Home `shouldBe` URI "home" "" mempty
      it "should call toURI on Widget" $ do
        toURI (Widget (Capture 10) (Path "foo") (Capture "other") (QueryParam (Just 12)) (QueryParam (Just 11)))
          `shouldBe`
             URI { uriPath = "widget/10/foo/other"
                 , uriFragment = ""
                 , uriQueryString = M.fromList [("bar", Just "12"), ("lol", Just "11")]
                 }
#endif
      it "should call fromMisoString on Int" $ do
        S.fromMisoStringEither "10" `shouldBe` Right (10 :: Int)
#ifndef __MHS__
      it "should call href on Index" $ do
        Miso.Router.href_ Index `shouldBe` Property "href" "/"
      it "should call href on Home" $ do
        Miso.Router.href_ Home `shouldBe` Property "href" "/home"
      it "should call href on Widget" $ do
        Miso.Router.href_ (Widget (Capture 10) (Path "foo") (Capture "other") (QueryParam (Just 12)) (QueryParam (Just 11)))
          `shouldBe` Property "href" "/widget/10/foo/other?bar=12&lol=11"
      it "should call prettyRoute on Index" $ do
        prettyRoute Index `shouldBe` "/"
      it "should call prettyRoute on Home" $ do
        prettyRoute Home `shouldBe` "/home"
      it "should call prettyRoute on Widget" $ do
        prettyRoute (Widget (Capture 10) (Path "foo") (Capture "other") (QueryParam (Just 12)) (QueryParam (Just 11)))
          `shouldBe` "/widget/10/foo/other?bar=12&lol=11"
      it "should call dumpURI on Index" $ do
        dumpURI Index `shouldBe` "URI {uriPath = \"\", uriFragment = \"\", uriQueryString = fromList []}"
      it "should call dumpURI on Home" $ do
        dumpURI Home `shouldBe` "URI {uriPath = \"home\", uriFragment = \"\", uriQueryString = fromList []}"
      it "should call dumpURI on Widget" $ do
        dumpURI (Widget (Capture 10) (Path "foo") (Capture "other") (QueryParam (Just 12)) (QueryParam (Just 11)))
          `shouldBe` "URI {uriPath = \"widget/10/foo/other\", uriFragment = \"\", uriQueryString = fromList [(\"bar\",Just \"12\"),(\"lol\",Just \"11\")]}"
      it "should call toURI on Section without a leading #" $ do
        toURI (Section Fragment) `shouldBe` URI "section" "intro" mempty
      it "should call prettyRoute on Section with a single #" $ do
        prettyRoute (Section Fragment) `shouldBe` "/section#intro"
      it "should call fromRoute on Section with a bare FragmentToken" $ do
        fromRoute (Section Fragment) `shouldBe` [ CaptureOrPathToken "section", FragmentToken "intro" ]
      it "should route a URI that has a fragment" $ do
        route (URI "home" "top" mempty) `shouldBe` Right Home
      it "should ignore a fragment containing / when routing" $ do
        route (URI "home" "a/b" mempty) `shouldBe` Right Home
      -- TODO: the Fragment route parser never matches yet, so this is
      -- pinned as a failure. Flip it once Fragment routes can be parsed.
      it "should not yet toRoute a route with a Fragment field" $ do
        isLeft (toRoute "/section#intro" :: Either RoutingError Route) `shouldBe` True
      it "should keep query params on an Index route" $ do
        fromRoute (IndexPage (QueryParam (Just 2)))
          `shouldBe` [ IndexToken, QueryParamToken "page" (Just "2") ]
        toURI (IndexPage (QueryParam (Just 2)))
          `shouldBe` URI "" "" (M.fromList [("page", Just "2")])
        prettyRoute (IndexPage (QueryParam (Just 2))) `shouldBe` "/?page=2"
        Miso.Router.href_ (IndexPage (QueryParam (Just 2))) `shouldBe` Property "href" "/?page=2"
        toRoute "/?page=2" `shouldBe` Right (IndexPage (QueryParam (Just 2)))
      it "should leave an unset QueryParam out of an Index route" $ do
        fromRoute (IndexPage (QueryParam Nothing)) `shouldBe` [ IndexToken ]
        prettyRoute (IndexPage (QueryParam Nothing)) `shouldBe` "/"
        toRoute "/" `shouldBe` Right (IndexPage (QueryParam Nothing))
      it "should still decode an old link with a bare QueryParam key" $ do
        toRoute "/?page" `shouldBe` Right (IndexPage (QueryParam Nothing))
      it "should keep a QueryFlag on an Index route" $ do
        prettyRoute (IndexFlag (QueryFlag True)) `shouldBe` "/?x"
        prettyRoute (IndexFlag (QueryFlag False)) `shouldBe` "/"
        toRoute "/?x" `shouldBe` Right (IndexFlag (QueryFlag True))
        toRoute "/" `shouldBe` Right (IndexFlag (QueryFlag False))
      it "should leave an unset QueryParam out of a non-index route" $ do
        prettyRoute (Widget (Capture 10) (Path "foo") (Capture "other") (QueryParam Nothing) (QueryParam (Just 11)))
          `shouldBe` "/widget/10/foo/other?lol=11"
        toRoute "/widget/10/foo/other?lol=11"
          `shouldBe` Right (Widget (Capture 10) (Path "foo") (Capture "other") (QueryParam Nothing) (QueryParam (Just 11)))
      it "should call toRoute Index" $ do
        toRoute "/" `shouldBe` Right Index
      it "should call toRoute Home" $ do
        toRoute "/home" `shouldBe` Right Home
      it "should call toRoute Widget" $ do
        toRoute "/widget/10/foo/other?bar=12&lol=11"
          `shouldBe`
            Right (Widget (Capture 10) (Path "foo") (Capture "other") (QueryParam (Just 12)) (QueryParam (Just 11)))
      it "should print a QueryParam and QueryFlag with one ? and &" $ do
        prettyRoute (Search (QueryParam (Just "x")) (QueryFlag True)) `shouldBe` "/search?all&q=x"
        Miso.Router.href_ (Search (QueryParam (Just "x")) (QueryFlag True))
          `shouldBe` Property "href" "/search?all&q=x"
      it "should round-trip a QueryParam and QueryFlag through toRoute and route" $ do
        toRoute "/search?all&q=x" `shouldBe` Right (Search (QueryParam (Just "x")) (QueryFlag True))
        route (toURI (Search (QueryParam (Just "x")) (QueryFlag True)))
          `shouldBe` Right (Search (QueryParam (Just "x")) (QueryFlag True))
      it "should round-trip an empty QueryParam value" $ do
        prettyRoute (Search (QueryParam (Just "")) (QueryFlag False)) `shouldBe` "/search?q="
        toRoute "/search?q=" `shouldBe` Right (Search (QueryParam (Just "")) (QueryFlag False))
      it "should render a single QueryParam as ?key=value" $ do
        S.toMisoString (QueryParam (Just (1 :: Int)) :: QueryParam "q" Int) `shouldBe` "?q=1"
        S.toMisoString (QueryParam Nothing :: QueryParam "q" Int) `shouldBe` ""
#endif

      it "should lexTokens on query params/flags" $ do
        lexTokens "/foo?bar=12" `shouldBe`
          Right [CaptureOrPathToken "foo", QueryParamToken "bar" (Just "12")]
        lexTokens "/foo?bar" `shouldBe`
          Right [CaptureOrPathToken "foo", QueryParamToken "bar" Nothing]

      it "should parseURI a fragment without the leading #" $ do
        (uriFragment <$> parseURI "/foo?bar#cool") `shouldBe` Right "cool"
        (uriFragment <$> parseURI "/foo") `shouldBe` Right ""
        (uriFragment <$> parseURI "/foo#a#b") `shouldBe` Right "a#b"

      it "should prettyURI with a # only when there is a fragment" $ do
        prettyURI (URI "foo" "section-1" mempty) `shouldBe` "/foo#section-1"
        prettyURI (URI "foo" "" mempty) `shouldBe` "/foo"
        (prettyURI <$> parseURI "/foo?bar=1#cool") `shouldBe` Right "/foo?bar=1#cool"
        (prettyURI <$> parseURI "/foo#a#b") `shouldBe` Right "/foo#a#b"
        prettyURI (URI "foo" "#top" mempty) `shouldBe` "/foo#top"
        prettyURI (URI "foo" "#" mempty) `shouldBe` "/foo"

      it "should prettyURI query params and flags with one ? and & separators" $ do
        prettyURI (URI "foo" "" (M.fromList [("a", Just "1"), ("flag", Nothing)]))
          `shouldBe` "/foo?a=1&flag"
        prettyURI (URI "foo" "" (M.fromList [("a", Nothing), ("b", Nothing)]))
          `shouldBe` "/foo?a&b"
        prettyURI (URI "foo" "" mempty) `shouldBe` "/foo"
        (prettyURI <$> parseURI "/foo?a=1&flag") `shouldBe` Right "/foo?a=1&flag"

      it "should prettyURI query entries in key order, not values first" $ do
        prettyURI (URI "foo" "" (M.fromList [("z", Just "1"), ("a", Nothing)]))
          `shouldBe` "/foo?a&z=1"

      it "should prettyURI without entries that have an empty key" $ do
        prettyURI (URI "foo" "" (M.fromList [("", Nothing), ("a", Just "1")]))
          `shouldBe` "/foo?a=1"
        prettyURI (URI "foo" "" (M.fromList [("", Just "x")]))
          `shouldBe` "/foo"

      it "should lexTokens params and flags separated by &" $ do
        lexTokens "/foo?a=1&flag" `shouldBe`
          Right [CaptureOrPathToken "foo", QueryParamToken "a" (Just "1"), QueryParamToken "flag" Nothing]

      it "should round-trip flags and a fragment through parseURI and prettyURI" $ do
        (prettyURI <$> parseURI "/foo?a&b") `shouldBe` Right "/foo?a&b"
        (prettyURI <$> parseURI "/foo?a&b#x") `shouldBe` Right "/foo?a&b#x"

      it "should still parseURI the old ?a=1?flag form" $ do
        (uriQueryString <$> parseURI "/foo?a=1?flag")
          `shouldBe` Right (M.fromList [("a", Just "1"), ("flag", Nothing)])

      it "should parseURI an empty query value" $ do
        (uriQueryString <$> parseURI "/foo?a=&b")
          `shouldBe` Right (M.fromList [("a", Just ""), ("b", Nothing)])
        (uriQueryString <$> parseURI "/foo?a=")
          `shouldBe` Right (M.fromList [("a", Just "")])
        (prettyURI <$> parseURI "/foo?a=&b") `shouldBe` Right "/foo?a=&b"

      it "should lexTokens on fragments" $ do
        lexTokens "/foo?bar#cool" `shouldBe`
          Right [CaptureOrPathToken "foo", QueryParamToken "bar" Nothing, FragmentToken "cool"]

      it "should lexTokens /, ?, =, & inside a fragment" $ do
        lexTokens "/foo#a/b?c=1&d=2" `shouldBe`
          Right [CaptureOrPathToken "foo", FragmentToken "a/b?c=1&d=2"]

      it "should lexTokens later # as part of the fragment" $ do
        lexTokens "/foo#a#b" `shouldBe`
          Right [CaptureOrPathToken "foo", FragmentToken "a#b"]

      it "should lexTokens an empty fragment" $ do
        lexTokens "/foo#" `shouldBe`
          Right [CaptureOrPathToken "foo", FragmentToken ""]

      it "should keep characters outside the URI grammar in a fragment" $ do
        (uriFragment <$> parseURI "/foo#a b") `shouldBe` Right "a b"
        (uriFragment <$> parseURI "/foo#q=[1]") `shouldBe` Right "q=[1]"
        (uriFragment <$> parseURI "/foo#100%") `shouldBe` Right "100%"
        (uriFragment <$> parseURI "/foo#a%20b") `shouldBe` Right "a%20b"

      it "should parseURI a query string followed by a fragment" $ do
        (prettyURI <$> parseURI "/foo?x=1#y") `shouldBe` Right "/foo?x=1#y"
        (uriQueryString <$> parseURI "/foo?x=1#y") `shouldBe` Right (M.fromList [("x", Just "1")])

      it "should parseURI a bare fragment" $ do
        parseURI "#frag" `shouldBe` Right (URI "" "frag" mempty)

      -- prettyURI drops one leading # from uriFragment (so a hand-written
      -- "#top" doesn't print as ##top), so a fragment that itself starts
      -- with # loses it when printed back.
      it "should parseURI a fragment that starts with #" $ do
        (uriFragment <$> parseURI "/foo##x") `shouldBe` Right "#x"
        (prettyURI <$> parseURI "/foo##x") `shouldBe` Right "/foo#x"

      it "should parseURI a hash route" $ do
        (uriFragment <$> parseURI "/#/users/1?tab=2") `shouldBe` Right "/users/1?tab=2"
        (uriQueryString <$> parseURI "/#/users/1?tab=2") `shouldBe` Right mempty
        (prettyURI <$> parseURI "/#/users/1?tab=2") `shouldBe` Right "/#/users/1?tab=2"

      it "should join several fragment tokens with #" $ do
        uriFragment (tokensToURI [CaptureOrPathToken "x", FragmentToken "a", FragmentToken "b"])
          `shouldBe` "a#b"
        prettyURI (tokensToURI [CaptureOrPathToken "x", FragmentToken "a", FragmentToken "b"])
          `shouldBe` "/x#a#b"
-----------------------------------------------------------------------------
jsStringTests :: Test ()
jsStringTests = do
#ifndef VANILLA
    describe "Miso.String JSString tests" $ do
      it "Should convert a JSString to and from a MisoString" $ do
        let js = S.textToJSString (T.pack "h\233llo \127757")
        S.fromMisoString (S.toMisoString js) `shouldBe` js
      it "Should convert Text and JSString with textFromJSString and textToJSString" $ do
        let t = T.pack "h\233llo \127757"
        S.textFromJSString (S.textToJSString t) `shouldBe` t
#endif
    pure ()
-----------------------------------------------------------------------------
misoStringTests :: Test ()
misoStringTests = do
    describe "MisoString tests" $ do
      it "Should pack" $ do
        S.unpack (S.pack "foo") `shouldBe`
          T.unpack (T.pack "foo")
      it "Should unpack" $ do
        S.unpack "foo" `shouldBe` T.unpack "foo"
      it "Should make singleton" $ do
        S.unpack (S.singleton 'c') `shouldBe`
          T.unpack (T.singleton 'c')
      it "Should be empty" $ do
        S.unpack S.empty `shouldBe`
          T.unpack T.empty
      it "Should cons" $ do
        S.unpack (S.cons 'c' "foo") `shouldBe`
          T.unpack (T.cons 'c' "foo")
      it "Should snoc" $ do
        S.unpack (S.snoc "foo" 'l') `shouldBe`
          T.unpack (T.snoc "foo" 'l')
      it "Should append" $ do
        S.unpack (S.append "foo" "l") `shouldBe`
          T.unpack (T.append "foo" "l")
      it "Should uncons" $ do
        S.uncons "foo" `shouldBe`
          Just ('f', "oo")
        S.uncons "" `shouldBe`
          Nothing
      it "Should unsnoc" $ do
        S.unsnoc "foo" `shouldBe`
          Just ("fo", 'o')
        S.unsnoc "" `shouldBe`
          Nothing
      it "Should head" $ do
        S.head "foo" `shouldBe`
          'f'
      it "Should last" $ do
        S.last "foo" `shouldBe`
          'o'
      it "Should tail" $ do
        S.tail "foo" `shouldBe`
          "oo"
      it "Should init" $ do
        S.init "foo" `shouldBe`
          "fo"
      it "Should null" $ do
        S.null "" `shouldBe`
          True
        S.null "foo" `shouldBe`
          False
      it "Should length" $ do
        S.length "" `shouldBe` 0
        S.length "foo" `shouldBe` 3

      it "Should compareLength" $ do
        S.compareLength "" (-1) `shouldBe`
          T.compareLength "" (-1)
        S.compareLength "foo" 0 `shouldBe`
          T.compareLength "foo" 0
        S.compareLength "foo" 2 `shouldBe`
          T.compareLength "foo" 2
        S.compareLength "foo" 4 `shouldBe`
          T.compareLength "foo" 4

      it "Should map" $ do
        S.unpack (S.map succ "") `shouldBe`
          T.unpack (T.map succ "")
        S.unpack (S.map succ "aslkjdf9823@#SDF@#") `shouldBe`
          T.unpack (T.map succ "aslkjdf9823@#SDF@#")

      it "Should intercalate" $ do
        S.unpack (S.intercalate "," []) `shouldBe`
          T.unpack (T.intercalate "," [])
        S.unpack (S.intercalate "," ["aslkjdf9823@#SDF@#", "foo"]) `shouldBe`
          T.unpack (T.intercalate "," ["aslkjdf9823@#SDF@#","foo"])

      it "Should intersperse" $ do
        S.unpack (S.intersperse ',' "") `shouldBe`
          T.unpack (T.intersperse ',' "")
        S.unpack (S.intersperse ',' "aslkjdf9823@#SDF@#") `shouldBe`
          T.unpack (T.intersperse ',' "aslkjdf9823@#SDF@#")

      it "Should transpose" $ do
        (S.unpack <$> S.transpose ["a","b","c","d","e","fghi","klmn"])
          `shouldBe`
            (T.unpack <$> T.transpose ["a","b","c","d","e","fghi","klmn"])

      it "Should reverse" $ do
        S.unpack (S.reverse "") `shouldBe`
          T.unpack (T.reverse "")
        S.unpack (S.reverse "reverse") `shouldBe`
          T.unpack (T.reverse "reverse")

      it "Should replace" $ do
        S.unpack (S.replace "s" "k" "str") `shouldBe`
          T.unpack (T.replace "s" "k" "str")

      it "Should case fold" $ do
        S.unpack (S.toCaseFold "foobar") `shouldBe`
          T.unpack (T.toCaseFold "foobar")

      it "Should toLower" $ do
        S.unpack (S.toLower "LOL") `shouldBe`
          T.unpack (T.toLower "LOL")

      it "Should toUpper" $ do
        S.unpack (S.toUpper "lol") `shouldBe`
          T.unpack (T.toUpper "lol")

      it "Should toTitle" $ do
        S.unpack (S.toUpper "lol") `shouldBe`
          T.unpack (T.toUpper "lol")

      it "Should justifyLeft" $ do
        S.unpack (S.justifyLeft 2 'a' "bbb") `shouldBe`
          T.unpack (T.justifyLeft 2 'a' "bbb")

      it "Should justifyRight" $ do
        S.unpack (S.justifyRight 2 'a' "bbb") `shouldBe`
          T.unpack (T.justifyRight 2 'a' "bbb")

      it "Should center" $ do
        S.unpack (S.center 2 'a' "bbb") `shouldBe`
          T.unpack (T.center 2 'a' "bbb")

      it "Should foldl" $ do
        S.unpack (S.foldl S.snoc "x" "abc") `shouldBe`
          T.unpack (T.foldl T.snoc "x" "abc")

      it "Should foldl'" $ do
        S.unpack (S.foldl' S.snoc "x" "abc") `shouldBe`
          T.unpack (T.foldl' T.snoc "x" "abc")

      it "Should foldl1" $ do
        S.foldl1 const "abc" `shouldBe`
          T.foldl1 const "abc"

        S.foldl1 (\_ y -> y) "abc" `shouldBe`
          T.foldl1 (\_ y -> y) "abc"

      it "Should foldr" $ do
        S.unpack (S.foldr S.cons "x" "abc") `shouldBe`
          T.unpack (T.foldr T.cons "x" "abc")

      it "Should foldr1" $ do
        S.foldr1 const "abc" `shouldBe`
          T.foldr1 const "abc"

        S.foldr1 (\_ y -> y) "abc" `shouldBe`
          T.foldr1 (\_ y -> y) "abc"

      it "Should concat" $ do
        S.unpack (S.concat ["foo","bar"])
          `shouldBe`
             T.unpack (T.concat ["foo","bar"])

      it "Should concatMap" $ do
        S.unpack (S.concatMap S.singleton "okedoke")
         `shouldBe`
            T.unpack (T.concatMap T.singleton "okedoke")

      it "Should all" $ do
        S.all (=='a') "aaa" `shouldBe` True
        T.all (=='a') "aaa" `shouldBe` True

      it "Should any" $ do
        S.any (=='a') "aaa" `shouldBe` T.any (=='a') "aaa"

      it "Should maximum" $ do
        S.maximum "abc" `shouldBe` 'c'
        T.maximum "abc" `shouldBe` 'c'

      it "Should minimum" $ do
        S.minimum "abc" `shouldBe` 'a'
        T.minimum "abc" `shouldBe` 'a'

      it "Should scanl" $ do
        S.unpack (S.scanl (flip const) 'a' "foo") `shouldBe`
          T.unpack (T.scanl (flip const) 'a' "foo")

        S.unpack (S.scanl const 'a' "foo") `shouldBe`
          T.unpack (T.scanl const 'a' "foo")

      it "Should scanl1" $ do
        S.unpack (S.scanl1 (flip const) "foo") `shouldBe`
          T.unpack (T.scanl1 (flip const) "foo")

        S.unpack (S.scanl1 const "foo") `shouldBe`
          T.unpack (T.scanl1 const "foo")

      it "Should scanr" $ do
        S.unpack (S.scanr (flip const) 'a' "foo") `shouldBe`
          T.unpack (T.scanr (flip const) 'a' "foo")

        S.unpack (S.scanr const 'a' "foo") `shouldBe`
          T.unpack (T.scanr const 'a' "foo")

      it "Should scanr1" $ do
        S.unpack (S.scanr1 (flip const) "foo") `shouldBe`
          T.unpack (T.scanr1 (flip const) "foo")

        S.unpack (S.scanr1 const "foo") `shouldBe`
          T.unpack (T.scanr1 const "foo")

      it "Should mapAccumL" $ do
        (S.unpack <$> (S.mapAccumL (,) 'a' "foo")) `shouldBe`
          (T.unpack <$> (T.mapAccumL (,) 'a' "foo"))

      it "Should mapAccumR" $ do
        (S.unpack <$> (S.mapAccumR (,) 'a' "foo")) `shouldBe`
          (T.unpack <$> (T.mapAccumR (,) 'a' "foo"))

        (S.unpack <$> (S.mapAccumR (,) 'a' "")) `shouldBe`
          (T.unpack <$> (T.mapAccumR (,) 'a' ""))

      it "Should replicate" $ do
        S.unpack (S.replicate 10 "a") `shouldBe`
          T.unpack (T.replicate 10 "a")

      it "Should unfoldr" $ do
        S.unpack (S.unfoldr (\x -> if x < 10 then Just ('a', x+1) else Nothing) 0) `shouldBe`
          T.unpack (T.unfoldr (\x -> if x < 10 then Just ('a', x+1) else Nothing) 0)

      it "Should unfoldrN" $ do
        S.unpack (S.unfoldrN 5 (\x -> if x < 10 then Just ('a', x+1) else Nothing) 0)
          `shouldBe` T.unpack (T.unfoldrN 5 (\x -> if x < 10 then Just ('a', x+1) else Nothing) 0)

      it "Should take" $ do
        S.unpack (S.take 1 "foo") `shouldBe`
          T.unpack (T.take 1 "foo")

      it "Should takeEnd" $ do
        S.unpack (S.takeEnd 1 "foo") `shouldBe`
          T.unpack (T.takeEnd 1 "foo")

      it "Should drop" $ do
        S.unpack (S.drop 1 "foo") `shouldBe`
          T.unpack (T.drop 1 "foo")

      it "Should dropEnd" $ do
        S.unpack (S.dropEnd 1 "foo") `shouldBe`
          T.unpack (T.dropEnd 1 "foo")

      it "Should takeWhile" $ do
        S.unpack (S.takeWhile (=='f') "foo") `shouldBe`
          T.unpack (T.takeWhile (=='f') "foo")

      it "Should takeWhileEnd" $ do
        S.unpack (S.takeWhileEnd (=='o') "foo") `shouldBe`
          T.unpack (T.takeWhileEnd (=='o') "foo")

      it "Should dropWhile" $ do
        S.unpack (S.dropWhile (=='f') "foo") `shouldBe`
          T.unpack (T.dropWhile (=='f') "foo")

      it "Should dropWhileEnd" $ do
        S.unpack (S.dropWhileEnd (=='o') "foo") `shouldBe`
          T.unpack (T.dropWhileEnd (=='o') "foo")

      it "Should dropAround" $ do
        S.unpack (S.dropAround (=='o') "foo") `shouldBe`
          T.unpack (T.dropAround (=='o') "foo")

      it "Should strip" $ do
        S.unpack (S.strip "  foo  ") `shouldBe`
          T.unpack (T.strip "  foo ")

      it "Should stripStart" $ do
        S.unpack (S.strip "  foo") `shouldBe`
          T.unpack (T.strip "foo")

      it "Should stripEnd" $ do
        S.unpack (S.strip "foo") `shouldBe`
          T.unpack (T.strip "foo  ")

      it "Should splitAt" $ do
        let (x,y) = S.splitAt 3 "foobar"
        let (x',y') = T.splitAt 3 "foobar"
        S.unpack x `shouldBe` T.unpack x'
        S.unpack y `shouldBe` T.unpack y'

      it "Should breakOn" $ do
        let (x,y) = S.breakOn "b" "ababa"
        let (x',y') = T.breakOn "b" "ababa"
        S.unpack x `shouldBe` T.unpack x'
        S.unpack y `shouldBe` T.unpack y'

      it "Should breakOnEnd" $ do
        let (x,y) = S.breakOnEnd "b" "ababa"
        let (x',y') = T.breakOnEnd "b" "ababa"
        S.unpack x `shouldBe` T.unpack x'
        S.unpack y `shouldBe` T.unpack y'

      it "Should break" $ do
        let (x,y) = S.break (=='b') "ababa"
        let (x',y') = T.break (=='b') "ababa"
        S.unpack x `shouldBe` T.unpack x'
        S.unpack y `shouldBe` T.unpack y'

      it "Should span" $ do
        let (x,y) = S.break (=='b') "ababa"
        let (x',y') = T.break (=='b') "ababa"
        S.unpack x `shouldBe` T.unpack x'
        S.unpack y `shouldBe` T.unpack y'

      it "Should group" $ do
        fmap S.unpack (S.group "aabbcc") `shouldBe`
          fmap T.unpack (T.group "aabbcc")

      it "Should groupBy" $ do
        fmap S.unpack (S.groupBy (==) "aabbcc") `shouldBe`
          fmap T.unpack (T.groupBy (==) "aabbcc")

      it "Should inits" $ do
        fmap S.unpack (S.inits "foo bar") `shouldBe`
          fmap T.unpack (T.inits "foo bar")

      it "Should tails" $ do
        fmap S.unpack (S.tails "foo bar") `shouldBe`
          fmap T.unpack (T.tails "foo bar")

      it "Should splitOn" $ do
        fmap S.unpack (S.splitOn "a" "ababa") `shouldBe`
          fmap T.unpack (T.splitOn "a" "ababa")

      it "Should split" $ do
        fmap S.unpack (S.split (=='a') "aabbaca") `shouldBe`
          fmap T.unpack (T.split (=='a') "aabbaca")

      it "Should chunksOf" $ do
        fmap S.unpack (S.chunksOf 3 "foofoo") `shouldBe`
          fmap T.unpack (T.chunksOf 3 "foofoo")

      it "Should lines" $ do
        fmap S.unpack (S.lines "foo\nbar") `shouldBe`
          fmap T.unpack (T.lines "foo\nbar")

      it "Should unlines" $ do
        S.unpack (S.unlines ["foo", "bar"]) `shouldBe`
          T.unpack (T.unlines ["foo", "bar"])

      it "Should words" $ do
        fmap S.unpack (S.words "foo bar") `shouldBe`
          fmap T.unpack (T.words "foo bar")

      it "Should unwords" $ do
        S.unpack (S.unwords ["foo", "bar"]) `shouldBe`
          T.unpack (T.unwords ["foo", "bar"])

      it "Should isPrefixOf" $ do
        S.isPrefixOf "f" "foo" `shouldBe`
          T.isPrefixOf "f" "foo"

      it "Should isSuffixOf" $ do
        S.isSuffixOf "o" "foo" `shouldBe`
          T.isSuffixOf "o" "foo"

      it "Should isInfixOf" $ do
        S.isInfixOf "o" "foo" `shouldBe`
          T.isInfixOf "o" "foo"

      it "Should stripPrefix" $ do
        fmap S.unpack (S.stripPrefix "f" "foo") `shouldBe`
          fmap T.unpack (T.stripPrefix "f" "foo")

      it "Should stripSuffix" $ do
        fmap S.unpack (S.stripSuffix "o" "foo") `shouldBe`
          fmap T.unpack (T.stripSuffix "o" "foo")

      it "Should filter" $ do
        S.unpack (S.filter (=='a') "aba") `shouldBe`
          T.unpack (T.filter (=='a') "aba")

      it "Should find" $ do
        S.find (=='a') "aba" `shouldBe`
          T.find (=='a') "aba"

      it "Should index" $ do
        S.index "aba" 0 `shouldBe`
          T.index "aba" 0

      it "Should findIndex" $ do
        S.findIndex (=='a') "aba" `shouldBe`
          T.findIndex (=='a') "aba"

      it "Should lines like Data.Text (trailing and blank lines)" $
        forM_ ["", "\n", "foo\n", "foo\n\nbar\n", "\nfoo", "a\r\nb"] $ \s ->
          fmap S.unpack (S.lines (S.pack s)) `shouldBe` fmap T.unpack (T.lines (T.pack s))

      it "Should words like Data.Text (any isSpace separator)" $
        forM_ ["", "   ", "foo\tbar\nbaz", "  foo  bar  ", "a\160b", "a\12288b", "a\8232b", "a\65279b"] $ \s ->
          fmap S.unpack (S.words (S.pack s)) `shouldBe` fmap T.unpack (T.words (T.pack s))

      it "Should split like Data.Text (no separator, empty, separators only)" $
        forM_ ["b", "", "a", "aa", "bab"] $ \s ->
          fmap S.unpack (S.split (=='a') (S.pack s)) `shouldBe` fmap T.unpack (T.split (=='a') (T.pack s))

      it "Should splitOn, breakOn and breakOnEnd like Data.Text (overlaps, misses)" $
        forM_ [("aa", "aaa"), ("ab", ""), (",", "a,,b,"), ("::", "a::b::c"), ("x", "abc"), ("\128512", "x\128512y")] $ \(n, h) -> do
          fmap S.unpack (S.splitOn (S.pack n) (S.pack h)) `shouldBe` fmap T.unpack (T.splitOn (T.pack n) (T.pack h))
          let (a, b) = S.breakOn (S.pack n) (S.pack h)
              (a', b') = T.breakOn (T.pack n) (T.pack h)
          (S.unpack a, S.unpack b) `shouldBe` (T.unpack a', T.unpack b')
          let (c, d) = S.breakOnEnd (S.pack n) (S.pack h)
              (c', d') = T.breakOnEnd (T.pack n) (T.pack h)
          (S.unpack c, S.unpack d) `shouldBe` (T.unpack c', T.unpack d')

      it "Should stripSuffix like Data.Text (empty and astral suffixes)" $
        forM_ [("", "foo"), ("o", "foo"), ("\128512", "a\128512"), ("x", "foo")] $ \(p, s) ->
          fmap S.unpack (S.stripSuffix (S.pack p) (S.pack s)) `shouldBe` fmap T.unpack (T.stripSuffix (T.pack p) (T.pack s))

      it "Should count code points in length, take, drop and findIndex" $ do
        let s = "a\128512b"
        S.length (S.pack s) `shouldBe` T.length (T.pack s)
        S.unpack (S.take 2 (S.pack s)) `shouldBe` T.unpack (T.take 2 (T.pack s))
        S.unpack (S.drop 2 (S.pack s)) `shouldBe` T.unpack (T.drop 2 (T.pack s))
        S.findIndex (=='b') (S.pack s) `shouldBe` T.findIndex (=='b') (T.pack s)

      it "Should work on code points in head, last, tail, init, index and friends" $ do
        let s = "\128512a\128513"
            str f g = S.unpack (f (S.pack s)) `shouldBe` T.unpack (g (T.pack s))
        S.head (S.pack s) `shouldBe` T.head (T.pack s)
        S.last (S.pack s) `shouldBe` T.last (T.pack s)
        S.index (S.pack s) 2 `shouldBe` T.index (T.pack s) 2
        S.maximum (S.pack s) `shouldBe` T.maximum (T.pack s)
        str S.tail T.tail
        str S.init T.init
        str (S.takeEnd 1) (T.takeEnd 1)
        str (S.dropEnd 1) (T.dropEnd 1)
        str (S.intersperse '-') (T.intersperse '-')
        str (S.cons '\128514') (T.cons '\128514')
        str (S.justifyLeft 5 '.') (T.justifyLeft 5 '.')
        fmap (\(c, r) -> (c, S.unpack r)) (S.uncons (S.pack s)) `shouldBe` fmap (\(c, r) -> (c, T.unpack r)) (T.uncons (T.pack s))

#ifndef GHCJS_BOTH
      -- The JS backend's JSString (ghcjs-base) compares UTF-16 code units.
      it "Should compare in code point order, like Data.Text" $
        forM_ [("\128512", "\65279"), ("\128512", "\57344"), ("a", "b"), ("\128512a", "\128512b"), ("", "a")] $ \(a, b) ->
          compare (S.pack a) (S.pack b) `shouldBe` compare (T.pack a) (T.pack b)
#endif

      it "Should keep a leading U+FEFF in pack and string literals" $ do
        S.unpack (S.pack "\65279x") `shouldBe` "\65279x"
        S.unpack ("\65279x" :: MisoString) `shouldBe` "\65279x"

      it "Should toLower character by character, like Data.Text (no final sigma)" $
        forM_ ["\931\927\931", "ABC \931", "plain"] $ \x ->
          S.unpack (S.toLower (S.pack x)) `shouldBe` T.unpack (T.toLower (T.pack x))

      it "Should replace every occurrence, literally" $
        forM_ [("s", "k", "sassy"), ("$&", "X", "a$&b$&"), ("aa", "b", "aaa")] $ \(n, r, h) ->
          S.unpack (S.replace (S.pack n) (S.pack r) (S.pack h)) `shouldBe` T.unpack (T.replace (T.pack n) (T.pack r) (T.pack h))

      it "Should commonPrefixes, chunksOf, dropEnd, strip and unfoldrN like Data.Text" $ do
        let three f (a, b, c) = (f a, f b, f c) :: (String, String, String)
        -- Literal expectations: MicroHs's Data.Text has no commonPrefixes.
        fmap (three S.unpack) (S.commonPrefixes "foo" "foobar") `shouldBe` Just ("foo", "", "bar")
        fmap (three S.unpack) (S.commonPrefixes "foo" "bar") `shouldBe` Nothing
        fmap S.unpack (S.chunksOf 3 "") `shouldBe` fmap T.unpack (T.chunksOf 3 "")
        fmap S.unpack (S.chunksOf (-1) "abc") `shouldBe` fmap T.unpack (T.chunksOf (-1) "abc")
        S.unpack (S.dropEnd 0 "abc") `shouldBe` T.unpack (T.dropEnd 0 "abc")
        S.unpack (S.takeEnd 0 "abc") `shouldBe` T.unpack (T.takeEnd 0 "abc")
        S.unpack (S.strip "\65279 a \8232") `shouldBe` T.unpack (T.strip "\65279 a \8232")
        let upTo3 i = if i < (3 :: Int) then Just (toEnum (97 + i), i + 1) else Nothing
        S.unpack (S.unfoldrN 10 upTo3 0) `shouldBe` T.unpack (T.unfoldrN 10 upTo3 0)
        S.unpack (S.unfoldrN 2 upTo3 0) `shouldBe` T.unpack (T.unfoldrN 2 upTo3 0)

      -- Splitting used to walk the string a character at a time, calling the
      -- O(n) 'S.length' at every step: this took minutes.
      it "Should split a large string into lines quickly" $ do
        let big = S.replicate 10000 "a line of text\n"
        length (S.lines big) `shouldBe` 10000
        length (S.words big) `shouldBe` 40000

      it "Should count" $ do
        S.count "a" "aba" `shouldBe`
          T.count "a" "aba"

      it "Should partition" $ do
        let (l,r) = S.partition (=='o') "foobar"
        let (l',r') = T.partition (=='o') "foobar"
        S.unpack l `shouldBe` T.unpack l'
        S.unpack r `shouldBe` T.unpack r'

      it "Should zip" $ do
        S.zip "aaa" "bbb" `shouldBe`
          T.zip "aaa" "bbb"

      it "Should zipWith" $ do
        S.unpack (S.zipWith const "aaa" "bbb") `shouldBe`
          T.unpack (T.zipWith const "aaa" "bbb")

        S.unpack (S.zipWith (\_ y -> y)  "aaa" "bbb") `shouldBe`
          T.unpack (T.zipWith (\_ y -> y) "aaa" "bbb")

      it "Should perform Real / Integral conversions on MisoString" $ do
        S.fromMisoStringEither "3.14" `shouldBe` Right (3.14 :: Double)
        S.fromMisoStringEither @Double "foo" `shouldSatisfy` isLeft
        S.fromMisoStringEither "3.14" `shouldBe` Right (3.14 :: Float)
        S.fromMisoStringEither @Float "foo" `shouldSatisfy` isLeft
        S.fromMisoStringEither "3" `shouldBe` Right (3 :: Int)
        S.fromMisoStringEither @Int "foo" `shouldSatisfy` isLeft
        S.fromMisoStringEither "3" `shouldBe` Right (3 :: Word)
        S.fromMisoStringEither @Word "foo" `shouldSatisfy` isLeft

      -- Regression test: parseInt used to check for a "0x"/"0X" prefix
      -- before stripping a leading sign, so a negative hex literal never
      -- matched the hex branch and fell through to decimal parsing, which
      -- read only the leading "0" and silently returned 0 instead of -26.
      it "Should parse signed hexadecimal integers via parseInt" $ do
        S.fromMisoStringEither "-0x1A" `shouldBe` Right (-26 :: Int)
        S.fromMisoStringEither "+0x1A" `shouldBe` Right (26 :: Int)
        S.fromMisoStringEither "0x1A"  `shouldBe` Right (26 :: Int)
        S.fromMisoStringEither "-0X1A" `shouldBe` Right (-26 :: Int)
-----------------------------------------------------------------------------
jsDSLTests :: Test ()
jsDSLTests = do
    describe "JS DSL tests" $ do
      it "Should get an set a property on an Object" $ do
        c <- liftIO create
        liftIO $ flip (setProp "foo") c =<< toJSVal True
        (`shouldBe` True) =<< liftIO (fromJSValUnchecked =<< getProp "foo" c)
      it "Should call eval" $ do
        (`shouldBe` (4 :: Int)) =<< liftIO (fromJSValUnchecked =<< eval "2+2")
      it "Should call a constructor with no arguments via new_" $ do
        arr <- liftIO (new_ (jsg "Array"))
        (`shouldBe` (0 :: Int)) =<< liftIO (fromJSValUnchecked =<< arr ! "length")
-----------------------------------------------------------------------------
marshalTests :: Test ()
marshalTests = do
    describe "Marshal tests" $ do
      it "Should marshal a Double to JSString" $ do
        toMisoString (3.14 :: Double) `shouldBe` "3.14"
      it "Should marshal a Float to JSString" $ do
        toMisoString (3.14 :: Float) `shouldBe` "3.14"
      it "Should marshal a Word to JSString" $ do
        toMisoString (3 :: Word) `shouldBe` "3"
      it "Should marshal a Int to JSString" $ do
        toMisoString ((-5) :: Int) `shouldBe` "-5"
      it "Should marshal a Value(Object)" $ do
        (`shouldBe` Just (JSON.object [ "foo" JSON..= True ])) =<< liftIO (fromJSVal =<< toJSVal (JSON.object [ "foo" JSON..= True ]))
      it "Should marshal a Value(Array)" $ do
        (`shouldBe` Just (jsonArray [ JSON.Number 1.0, JSON.Number 2.0 ])) =<<
          liftIO (fromJSVal =<< toJSVal (jsonArray [ JSON.Number 1.0, JSON.Number 2.0 ]))
      it "Should marshal a Value(Number)" $ do
        (`shouldBe` Just (JSON.toJSON (pi :: Double))) =<< liftIO (fromJSVal =<< toJSVal (JSON.toJSON (pi :: Double)))
      it "Should marshal a Value(Bool(False))" $ do
        (`shouldBe` Just (JSON.Bool False)) =<< liftIO (fromJSVal =<< toJSVal (JSON.Bool False))
      it "Should marshal a Value(Bool(True))" $ do
        (`shouldBe` Just (JSON.Bool True)) =<< liftIO (fromJSVal =<< toJSVal (JSON.Bool True))
      it "Should marshal a Value(String)" $ do
        (`shouldBe` Just (JSON.String "foo")) =<< liftIO (fromJSVal =<< toJSVal (JSON.String "foo"))
      it "Should marshal a Value(Null)" $ do
        (`shouldBe` Just JSON.Null) =<< liftIO (fromJSVal =<< toJSVal JSON.Null)
      it "Should marshal a Bool(True)" $ do
        (`shouldBe` Just True) =<< liftIO (fromJSVal =<< toJSVal True)
      it "Should marshal a ()" $ do
        (`shouldBe` Just ()) =<< liftIO (fromJSVal =<< toJSVal ())
      it "Should marshal a Bool(False)" $ do
        (`shouldBe` Just False) =<< liftIO (fromJSVal =<< toJSVal False)
      it "Should marshal a Float" $ do
        (`shouldBe` Just (pi :: Float)) =<< liftIO (fromJSVal =<< toJSVal (pi :: Float))
        (`shouldBe` Just (-99.99 :: Float)) =<< liftIO (fromJSVal =<< toJSVal (-99.99 :: Float))
        (`shouldBe` Just (-0 :: Float)) =<< liftIO (fromJSVal =<< toJSVal (-0 :: Float))
      it "Should marshal a Double" $ do
        (`shouldBe` Just (pi :: Double)) =<< liftIO (fromJSVal =<< toJSVal (pi :: Double))
        (`shouldBe` Just (-99.99 :: Double)) =<< liftIO (fromJSVal =<< toJSVal (-99.99 :: Double))
        (`shouldBe` Just (-0 :: Double)) =<< liftIO (fromJSVal =<< toJSVal (-0 :: Double))
      it "Should marshal a Int" $ do
        (`shouldBe` Just (99 :: Int)) =<< liftIO (fromJSVal =<< toJSVal (99 :: Int))
        (`shouldBe` Just (-99 :: Int)) =<< liftIO (fromJSVal =<< toJSVal (-99 :: Int))
        (`shouldBe` Just (0 :: Int)) =<< liftIO (fromJSVal =<< toJSVal (0 :: Int))
      it "Should marshal a Natural" $ do
        JSON.fromJSON (JSON.toJSON (99 :: Natural)) `shouldBe` (JSON.Success (99 :: Natural))
        JSON.fromJSON (JSON.toJSON (0 :: Natural)) `shouldBe` (JSON.Success (0 :: Natural))
        (JSON.fromJSON (JSON.Number $ -99.00) :: JSON.Result Natural) `shouldSatisfy` isError
        ((JSON.fromJSON (JSON.toJSON (0/0 :: Double))) :: JSON.Result Natural) `shouldSatisfy` isError
        (JSON.fromJSON (JSON.Number 15) :: JSON.Result Natural) `shouldBe` JSON.Success 15
      it "Should marshal a MisoString" $ do
        (`shouldBe` Just ("foo" :: MisoString)) =<< liftIO (fromJSVal =<< toJSVal ("foo" :: MisoString))
      it "Should marshal a (Maybe Bool)" $ do
        -- dmj: js backend bug
        -- (`shouldBe` (Nothing :: Maybe Bool)) =<< liftIO (fromJSVal =<< toJSVal (Nothing :: Maybe Bool))
        (`shouldBe` (Just True :: Maybe Bool)) =<< liftIO (fromJSVal =<< toJSVal (Just True :: Maybe Bool))
        (`shouldBe` (Just False :: Maybe Bool)) =<< liftIO (fromJSVal =<< toJSVal (Just False :: Maybe Bool))
      it "Should marshal a (Bool,Double)" $ do
        (`shouldBe` Just (True, pi :: Double)) =<< liftIO (fromJSVal =<< toJSVal (True, pi :: Double))
      it "Should marshal a [Double]" $ do
        (`shouldBe` Just [pi,pi :: Double]) =<< liftIO (fromJSVal =<< toJSVal [pi,pi :: Double])
        (`shouldBe` Just ([] :: [Bool])) =<< liftIO (fromJSVal =<< toJSVal ([] :: [Bool]))
      it "Should marshal a Char" $ do
        (`shouldBe` Just ('o' :: Char)) =<< liftIO (fromJSVal =<< toJSVal ('o' :: Char))
      it "Should marshal a String" $ do
        (`shouldBe` Just ("foo" :: String)) =<< liftIO (fromJSVal =<< toJSVal ("foo" :: String))
      it "Should marshal a Text" $ do
        (`shouldBe` Just ("foo" :: Text)) =<< liftIO (fromJSVal =<< toJSVal ("foo" :: Text))
      it "Should marshal a URI (toJSVal and toObject)" $ do
        let uri = URI "a/b" "frag" (M.fromList [("q", Just "1")])
            field o k = liftIO (fromJSValUnchecked =<< o ! k)
            check o = do
              (`shouldBe` ("a/b" :: MisoString)) =<< field o "uriPath"
              (`shouldBe` ("frag" :: MisoString)) =<< field o "uriFragment"
              qs <- liftIO (o ! "uriQueryString")
              (`shouldBe` ("1" :: MisoString)) =<< field qs "q"
        check =<< liftIO (toJSVal uri)
        check =<< liftIO (unObject <$> toObject uri)
-----------------------------------------------------------------------------
staticKeyFingerprintTests :: Test ()
staticKeyFingerprintTests = do
    describe "StaticKey / Fingerprint tests" $ do
      it "serializes Fingerprint 0 0 as 32 zero hex chars" $ do
        toMisoString (Fingerprint 0 0) `shouldBe` "00000000000000000000000000000000"
      it "serializes Fingerprint with known values" $ do
        toMisoString (Fingerprint 1 1) `shouldBe` "00000000000000010000000000000001"
        toMisoString (Fingerprint 0xdeadbeef 0xcafebabe)
          `shouldBe` "00000000deadbeef00000000cafebabe"
      it "fingerprint0 equals Fingerprint 0 0" $ do
        fingerprint0 `shouldBe` Fingerprint 0 0
      it "round-trips fingerprint0 through toMisoString / fromMisoString" $ do
        (fromMisoString (toMisoString fingerprint0) :: Fingerprint) `shouldBe` fingerprint0
      it "round-trips Fingerprint 0 0 through toMisoString / fromMisoString" $ do
        (fromMisoString (toMisoString (Fingerprint 0 0)) :: Fingerprint) `shouldBe` Fingerprint 0 0
      it "round-trips arbitrary Fingerprint through toMisoString / fromMisoString" $ do
        let fp = Fingerprint 0xdeadbeefcafebabe 0x0123456789abcdef
        (fromMisoString (toMisoString fp) :: Fingerprint) `shouldBe` fp
      it "returns Left on non-hex input" $ do
        (S.fromMisoStringEither "zzzzzzzzzzzzzzzzzzzzzzzzzzzzzzzz" :: Either String Fingerprint)
          `shouldSatisfy` isLeft
      it "returns Left on too-short input" $ do
        (S.fromMisoStringEither "deadbeef" :: Either String Fingerprint)
          `shouldSatisfy` isLeft
      it "returns Left on empty input" $ do
        (S.fromMisoStringEither "" :: Either String Fingerprint)
          `shouldSatisfy` isLeft
-----------------------------------------------------------------------------
domTests :: Test ()
domTests = do
    describe "DOM tests" $ do
      it "Should have access to document.body" $ do
        nodeLength >>= (`shouldBe` (0 :: Int))
      it "Should append a single node to document.body" $ do
          _ <- liftIO $ eval ("document.body.appendChild (document.createElement('div'));" :: MisoString)
          nodeLength >>= (`shouldBe` (1 :: Int))
-----------------------------------------------------------------------------
componentTests :: Test ()
componentTests = do
    describe "Component tests" $ do
      it "Should mount one component" $ do
        liftIO (startApp mempty testComponent)
        mountedComponents >>= (`shouldBe` 1)

      it "Should keep globalThis.miso when mounting after withJS" $ do
        -- startApp must not evaluate miso.js again: that would replace
        -- globalThis.miso and drop anything set on it in between.
        _ <- liftIO $ eval ("globalThis.miso.sentinel = true;" :: MisoString)
        liftIO (startApp mempty testComponent)
        kept <- liftIO $ fromJSValUnchecked =<< eval ("globalThis.miso.sentinel === true" :: MisoString)
        _ <- liftIO $ eval ("delete globalThis.miso.sentinel;" :: MisoString)
        kept `shouldBe` True

      it "Should have parent field present on VDOM nodes" $ do
        _ <- liftIO (startApp mempty testComponent)
        ComponentState {..} <- liftIO $ (IM.! 1) <$> readIORef components
        VTree (Object ref) <- liftIO (readIORef _componentVTree)
        parentDomRef <- liftIO (ref ! "domRef")
        childParentField <- liftIO (ref ! "children" !! 0 ! "parent")
        childParentFieldDOMRef <- liftIO (childParentField ! "domRef")
        parentFieldNull <- liftIO (isNull childParentField)
        parentFieldNull `shouldBe` False
        parentFieldUndefined <- liftIO (isUndefined childParentField)
        parentFieldUndefined `shouldBe` False

      it "Should mount 1000 components" $ do
        liftIO $ startApp mempty $
          ((component (0 :: Int) noop $ \_ ->
            div_ [] (replicate 999 (mount_ testComponent))) :: Component () () Int ())
        mountedComponents >>= (`shouldBe` 1000)

      it "Should free mount/unmount lifecycle hooks on unmount, not silently skip them" $ do
        -- Regression for fc321053: freeLifecycleHooks used to read "mount"/
        -- "unmount" off a Component's own rendered content root, which never
        -- carries those fields -- only the VComp wrapper node built by
        -- buildComp does, reachable one hop up via the content root's
        -- "parent" link. The lookup silently found nothing (fromJSVal on
        -- undefined), so freeFunction was never called and every non-root
        -- Component unmount leaked the mount/unmount closures.
        liftIO $ startApp mempty $
          ((component (0 :: Int) noop $ \_ ->
            div_ [] [ mount_ testComponent ]) :: Component () () Int ())
        mountedComponents >>= (`shouldBe` 2)
        childState@ComponentState {..} <-
          liftIO $ ((IM.! 2) <$> readIORef components :: IO (ComponentState () () Int ()))
        VTree (Object contentRoot) <- liftIO (readIORef _componentVTree)
        -- The content root itself has no "mount"/"unmount" fields ...
        (`shouldBe` True) =<< liftIO (isUndefined =<< contentRoot ! "mount")
        -- ... only the wrapper reachable via "parent" does, and it's real
        -- callbacks that freeLifecycleHooks must find and free.
        wrapper <- liftIO (fromJSValUnchecked =<< contentRoot ! "parent")
        (`shouldBe` False) =<< liftIO (isUndefined =<< (wrapper :: Object) ! "mount")
        (`shouldBe` False) =<< liftIO (isUndefined =<< wrapper ! "unmount")
        -- Unmounting must reach freeLifecycleHooks via the correct object and
        -- run to completion (no silent skip, no crash), removing the child.
        liftIO (unmountComponent childState)
        mountedComponents >>= (`shouldBe` 1)

      it "Should free lifecycle hooks on the root component without crashing" $ do
        -- The root Component's VTree never gets a "parent" link (only
        -- buildComp sets one, for a mounted child's content root), so
        -- freeLifecycleHooks must not blindly dereference "mount"/"unmount"
        -- off whatever "parent" resolves to -- doing so throws on undefined.
        liftIO (startApp mempty testComponent)
        mountedComponents >>= (`shouldBe` 1)
        rootState <- liftIO $ ((IM.! 1) <$> readIORef components :: IO (ComponentState () () Int Action))
        liftIO (unmountComponent rootState)
        mountedComponents >>= (`shouldBe` 0)

#ifndef __MHS__
      it "On after OnStatic on the same node must not inherit a stale staticKey" $ do
        -- Regression for: an 'OnStatic' handler stashes 'pendingStaticKey' /
        -- 'pendingMainThread' on the shared vnode object so 'onWithOptions'
        -- can read them back; a later plain 'On' handler on the *same* node
        -- used to inherit those leftovers instead of getting its own fresh
        -- (unset) values.
        liftIO $ startApp mempty $
          component (0 :: Int) noop $ \_ ->
            div_
              [ event (static (onMain "click" emptyDecoder (\() _ _ -> AddOne)))
              , on "mouseover" emptyDecoder (\() _ _ -> AddOne)
              ]
              []
        ComponentState {..} <- liftIO $ (IM.! 1) <$> readIORef components
        VTree (Object ref) <- liftIO (readIORef _componentVTree)
        -- Both handlers live on the root 'div_', which has no children, so
        -- inspect the root node's events directly.
        eventsObj <- liftIO (ref ! "events")
        bubbles <- liftIO (eventsObj ! "bubbles")
        mouseoverHandler <- liftIO (bubbles ! "mouseover")
        mouseoverStaticKey <- liftIO (mouseoverHandler ! "staticKey")
        mouseoverStaticKeyUndefined <- liftIO (isUndefined mouseoverStaticKey)
        mouseoverStaticKeyUndefined `shouldBe` True
        clickHandler <- liftIO (bubbles ! "click")
        clickStaticKey <- liftIO (clickHandler ! "staticKey")
        clickStaticKeyUndefined <- liftIO (isUndefined clickStaticKey)
#ifdef NATIVE
        clickStaticKeyUndefined `shouldBe` False
#else
        -- Without @native@ there is no 'OnStatic': 'event' builds a plain 'On',
        -- so no handler carries a staticKey (the web runtime never reads one).
        -- See Note [Functor View] in "Miso.Types".
        clickStaticKeyUndefined `shouldBe` True
#endif
#endif
-----------------------------------------------------------------------------
staticMountIdentityTests :: Test ()
staticMountIdentityTests = do
#ifndef __MHS__
    describe "Static mount identity tests" $ do
      it "swapping two static mounts at one position replaces the child" $ do
        liftIO $ startApp mempty staticSwapRoot
        ComponentState {..} <- liftIO $
          ((IM.! 1) <$> readIORef components :: IO (ComponentState () () Bool Action))
        let childIds = filter (/= 1) . IM.keys <$> readIORef components
        before <- liftIO childIds
        length before `shouldBe` 1
        liftIO (_componentSink AddOne)
        replaced <- liftIO $ pollFor propagationAttempts $ do
          ids <- childIds
          pure (length ids == 1 && ids /= before)
        replaced `shouldBe` True
        hasB <- liftIO $ fromJSValUnchecked =<< eval
          ("document.getElementById('static-b') !== null" :: MisoString)
        hasB `shouldBe` True
        hasA <- liftIO $ fromJSValUnchecked =<< eval
          ("document.getElementById('static-a') !== null" :: MisoString)
        hasA `shouldBe` False

#endif
    pure ()
-----------------------------------------------------------------------------
vContextTests :: Test ()
vContextTests = do
    describe "VContext tests" $ do
      let contextProbe :: Component Int () () Action
          contextProbe = component () noop $ \_ ->
            div_ [ id_ "ctx-probe" ] [ vcontext (text . ms) ]

          contextRoot :: Bool -> Component Int () () ContextAction
          contextRoot useContext = component () (\BumpContext -> modifyContext (+1)) $ \_ ->
            div_ [] [ mount_ contextProbe { useContext } ]

          readProbe = readText "ctx-probe"

      it "vcontext resolves the app-global context at initial mount" $ do
        liftIO $ startAppWithContext mempty (100 :: Int) contextProbe
        txt <- liftIO readProbe
        txt `shouldBe` ("100" :: MisoString)

      it "vcontext re-resolves against an updated context when the component redraws" $ do
        liftIO $ startAppWithContext mempty (1 :: Int) contextProbe
        ComponentState {..} <- liftIO $
          ((IM.! 1) <$> readIORef components :: IO (ComponentState Int () () Action))
        -- Write the shared cell directly rather than going through an API
        -- that might also schedule propagation: this test is about the draw
        -- re-resolving 'vcontext', which the redraw below triggers by hand.
        liftIO (atomicWriteIORef _componentContext 2)
        liftIO (_componentDraw _componentModel)
        txt <- liftIO readProbe
        txt `shouldBe` ("2" :: MisoString)

      it "useContext = True redraws vcontext when the context changes" $ do
        liftIO $ startAppWithContext mempty (1 :: Int) (contextRoot True)
        ComponentState {..} <- liftIO $
          ((IM.! 1) <$> readIORef components :: IO (ComponentState Int () () ContextAction))
        liftIO (_componentSink BumpContext)
        updated <- liftIO $ pollFor propagationAttempts ((== ("2" :: MisoString)) <$> readProbe)
        updated `shouldBe` True

      it "modifyContext is visible to every mounted component" $ do
        liftIO $ startAppWithContext mempty (1 :: Int) (contextRoot False)
        root <- liftIO $
          ((IM.! 1) <$> readIORef components :: IO (ComponentState Int () () ContextAction))
        liftIO (_componentSink root BumpContext)
        synced <- liftIO $ pollFor propagationAttempts $ do
          vcomps <- readIORef components
          -- Every component shares one context cell, so this reads the same
          -- ref once per component; it stays a whole-tree check.
          and <$> traverse (fmap (== (2 :: Int)) . readIORef . _componentContext) (IM.elems vcomps)
        synced `shouldBe` True
        count <- liftIO (IM.size <$> readIORef components)
        count `shouldBe` 2

      it "toHtmlWith resolves vcontext against the supplied context" $ do
        toHtmlWith (3 :: Int) () () (div_ [] [ vcontext (text . ms) ])
          `shouldBe` "<div>3</div>"

      it "useContext = False does not redraw vcontext when the context changes" $ do
        liftIO $ startAppWithContext mempty (1 :: Int) (contextRoot False)
        ComponentState {..} <- liftIO $
          ((IM.! 1) <$> readIORef components :: IO (ComponentState Int () () ContextAction))
        liftIO (_componentSink BumpContext)
        -- Same total budget as the positive test above, so a non-change here
        -- isn't just "didn't wait long enough".
        _ <- liftIO $ pollFor propagationAttempts (pure False)
        txt <- liftIO readProbe
        txt `shouldBe` ("1" :: MisoString)
-----------------------------------------------------------------------------
vPropsTests :: Test ()
vPropsTests = do
    describe "VProps tests" $ do
      let -- A child whose @props@ is an 'Int', displayed via 'vprops'.
          propsProbe :: Component () Int () Action
          propsProbe = component () noop $ \_ ->
            div_ [ id_ "props-probe" ] [ vprops (text . ms) ]

          -- A root that forwards its own 'Int' model to 'propsProbe' as @props@.
          propsRoot :: Component () () Int Action
          propsRoot = component (1 :: Int) (\AddOne -> this += 1) $ \m ->
            div_ [] [ mountWithProps m propsProbe ]

      it "vprops resolves the mounting component's props at initial mount" $ do
        let root :: App () Action
            root = component () noop $ \_ ->
              div_ [] [ mountWithProps (100 :: Int) propsProbe ]
        liftIO $ startApp mempty root
        txt <- liftIO (readText "props-probe")
        txt `shouldBe` ("100" :: MisoString)

      it "vprops re-resolves when the parent redraws with new props" $ do
        liftIO $ startApp mempty propsRoot
        ComponentState {..} <- liftIO $
          ((IM.! 1) <$> readIORef components :: IO (ComponentState () () Int Action))
        liftIO (_componentSink AddOne)
        updated <- liftIO $ pollFor propagationAttempts ((== ("2" :: MisoString)) <$> readText "props-probe")
        updated `shouldBe` True

      it "nested components each see their own props type" $ do
        -- The mount boundary forgets the child's @props@, so an 'Int'-props
        -- parent can host a 'MisoString'-props child and each 'vprops' /
        -- 'withProps' resolves against its own component.
        let inner :: Component () MisoString () Action
            inner = component () noop $ \_ ->
              span_ [ id_ "props-inner" ] [ withProps text ]
            outer :: Component () Int () Action
            outer = component () noop $ \_ ->
              div_ [ id_ "props-outer" ]
                [ span_ [] [ vprops (text . ms) ]
                , mountWithProps ("inner" :: MisoString) inner
                ]
            root :: App () Action
            root = component () noop $ \_ ->
              div_ [] [ mountWithProps (7 :: Int) outer ]
        liftIO $ startApp mempty root
        outerTxt <- liftIO (readText "props-outer")
        innerTxt <- liftIO (readText "props-inner")
        outerTxt `shouldBe` ("7inner" :: MisoString)
        innerTxt `shouldBe` ("inner" :: MisoString)

      it "toHtml resolves vprops against the mounted component's props" $ do
        toHtml (div_ [] [ mountWithProps (7 :: Int) propsProbe ])
          `shouldBe` "<div><div id=\"props-probe\">7</div></div>"

      it "toHtml resolves a bare view's vprops against ()" $ do
        -- 'const' leaves @props@ polymorphic, so this only compiles because
        -- the ToHtml instance's @props ~ ()@ context pins it.
        toHtml (div_ [] [ vprops (const "unit") ])
          `shouldBe` "<div>unit</div>"

      it "a vprops resolving to an empty fragment contributes no child" $ do
        let root :: App () Action
            root = component () noop $ \_ ->
              div_ [ id_ "props-wrap" ] [ "a", vprops (\() -> vfrag []), "b" ]
        liftIO $ startApp mempty root
        count <- liftIO $ fromJSValUnchecked =<< eval
          ("document.getElementById('props-wrap').childNodes.length" :: MisoString)
        count `shouldBe` (2 :: Int)

      it "toHtmlWith resolves vprops against the supplied props" $ do
        toHtmlWith () (7 :: Int) () (div_ [] [ vprops (text . ms) ])
          `shouldBe` "<div>7</div>"
-----------------------------------------------------------------------------
vModelTests :: Test ()
vModelTests = do
    describe "VModel tests" $ do
      let -- A root whose 'Int' model is displayed via 'vmodel' rather than
          -- through the 'view' argument.
          modelRoot :: App Int Action
          modelRoot = component (1 :: Int) (\AddOne -> this += 1) $ \_ ->
            div_ [ id_ "model-probe" ] [ vmodel (text . ms) ]

      it "vmodel resolves the component's model at initial mount" $ do
        liftIO $ startApp mempty modelRoot
        txt <- liftIO (readText "model-probe")
        txt `shouldBe` ("1" :: MisoString)

      it "vmodel re-resolves when the model changes" $ do
        liftIO $ startApp mempty modelRoot
        ComponentState {..} <- liftIO $
          ((IM.! 1) <$> readIORef components :: IO (ComponentState () () Int Action))
        liftIO (_componentSink AddOne)
        updated <- liftIO $ pollFor propagationAttempts ((== ("2" :: MisoString)) <$> readText "model-probe")
        updated `shouldBe` True

      it "nested components each see their own model type" $ do
        -- The mount boundary forgets the child's @model@, so an 'Int'-model
        -- parent can host a 'MisoString'-model child and each 'vmodel' /
        -- 'withModel' resolves against its own component.
        let inner :: Component () () MisoString Action
            inner = component ("inner" :: MisoString) noop $ \_ ->
              span_ [ id_ "model-inner" ] [ withModel text ]
            outer :: Component () () Int Action
            outer = component (7 :: Int) noop $ \_ ->
              div_ [ id_ "model-outer" ]
                [ span_ [] [ vmodel (text . ms) ]
                , mount_ inner
                ]
        liftIO $ startApp mempty outer
        outerTxt <- liftIO (readText "model-outer")
        innerTxt <- liftIO (readText "model-inner")
        outerTxt `shouldBe` ("7inner" :: MisoString)
        innerTxt `shouldBe` ("inner" :: MisoString)

      it "toHtml resolves vmodel against the mounted component's initial model" $ do
        toHtml (div_ [] [ mount_ modelRoot ])
          `shouldBe` "<div><div id=\"model-probe\">1</div></div>"

      it "a vmodel resolving to an empty fragment contributes no child" $ do
        let root :: App () Action
            root = component () noop $ \_ ->
              div_ [ id_ "model-wrap" ] [ "a", vmodel (\() -> vfrag []), "b" ]
        liftIO $ startApp mempty root
        count <- liftIO $ fromJSValUnchecked =<< eval
          ("document.getElementById('model-wrap').childNodes.length" :: MisoString)
        count `shouldBe` (2 :: Int)

      it "toHtmlWith resolves vmodel against the supplied model" $ do
        toHtmlWith () () (7 :: Int) (div_ [] [ vmodel (text . ms) ])
          `shouldBe` "<div>7</div>"

      it "toHtmlWith collapses a vmodel text node with its neighbours" $ do
        toHtmlWith () () ("b" :: MisoString) (div_ [] [ "a", withModel text, "c" ])
          `shouldBe` "<div>abc</div>"

      it "toHtmlWith collapses text nodes inside a fragment, matching the client" $ do
        -- An empty model string behind 'withModel' must not become a lone
        -- space: hydrate.ts recurses into fragments before comparing text.
        toHtmlWith () () ("" :: MisoString) (div_ [] [ vfrag [ "a", withModel text, "c" ] ])
          `shouldBe` "<div>ac</div>"

      it "toHtml collapses text nodes across a [View]" $ do
        toHtml ([ "a", "", "c" ] :: [View () () () Action])
          `shouldBe` "ac"

      it "toHtmlWith collapses a literal text node with a wrapper that resolves to empty text right after it" $ do
        -- Regression: a literal 'VText' followed by a 'VModel' \/ 'VProps' \/
        -- 'VContext' resolving to "" must not leave the empty text stranded —
        -- it renders as a lone space (see the comment on 'renderBuilder'\'s
        -- @VText _ ""@ case), producing a stray trailing space.
        toHtmlWith () () ("" :: MisoString) (div_ [] [ "a", withModel text ])
          `shouldBe` "<div>a</div>"

      it "toHtmlWith fully collapses a run of text interleaved with empty-resolving wrappers" $ do
        -- Regression: with two wrappers resolving to "" between two literal
        -- texts, a partial collapse left an un-merged empty node in the
        -- middle, rendering as an internal stray space ("x y" instead of "xy").
        toHtmlWith () () ("" :: MisoString) (div_ [] [ "x", withModel text, withModel text, "y" ])
          `shouldBe` "<div>xy</div>"
-----------------------------------------------------------------------------
nonNativeTests :: Test ()
nonNativeTests = do
#ifndef NATIVE
    describe "Functor View tests" $ do
      let -- Simulate a user click on the element with the given @id@.
          clickOn :: MisoString -> IO ()
          clickOn elemId = void $ eval
            ("document.getElementById('" <> elemId <> "').click()")
          -- A root counter whose view embeds a sub-view built against a
          -- different @action@ type, mapped into 'Action' with 'fmap'.
          mappedRoot :: View () () Int () -> App Int Action
          mappedRoot sub = component (0 :: Int) (\AddOne -> this += 1) $ \n ->
            div_ []
              [ span_ [ id_ "fmap-count" ] [ text (ms n) ]
              , (\() -> AddOne) <$> sub
              ]
          countIs :: MisoString -> IO Bool
          countIs n = pollFor propagationAttempts ((== n) <$> readText "fmap-count")

      it "fmap maps the action of an 'On' handler" $ do
        liftIO $ startApp defaultEvents $
          mappedRoot (button_ [ id_ "fmap-on", onClick () ] [ "+" ])
        liftIO (clickOn "fmap-on")
        (`shouldBe` True) =<< liftIO (countIs "1")

#ifndef __MHS__
      it "fmap maps the action of a static 'event' handler" $ do
        -- Without @native@, 'event' builds an 'On', so a @static@ handler is
        -- mapped like any other.
        liftIO $ startApp defaultEvents $
          mappedRoot $ button_
            [ id_ "fmap-static"
            , event (static (onMain "click" emptyDecoder (\() _ _ -> ())))
            ]
            [ "+" ]
        liftIO (clickOn "fmap-static")
        (`shouldBe` True) =<< liftIO (countIs "1")

      it "event builds a plain 'On' without native" $ do
        let isOn :: Attribute Int Action -> Bool
            isOn = \case
              On {} -> True
              _ -> False
        isOn (event (static (onMain "click" emptyDecoder (\() _ _ -> AddOne))))
          `shouldBe` True
#endif

      it "fmap maps handlers under ambient accessors" $ do
        liftIO $ startApp defaultEvents $
          mappedRoot $ vmodel $ \_ ->
            vfrag [ button_ [ id_ "fmap-vmodel", onClick () ] [ "+" ] ]
        liftIO (clickOn "fmap-vmodel")
        (`shouldBe` True) =<< liftIO (countIs "1")

      it "fmap composes" $ do
        -- fmap (g . f) == fmap g . fmap f, observed through dispatch: the
        -- clicked 2 must arrive as (2 + 1) * 10.
        let sub :: View () () Int Int
            sub = button_ [ id_ "fmap-compose", onClick 2 ] [ "+" ]
            root :: App Int Int
            root = component (0 :: Int) (\k -> this += k) $ \n ->
              div_ []
                [ span_ [ id_ "fmap-count" ] [ text (ms n) ]
                , fmap (* 10) (fmap (+ 1) sub)
                ]
        liftIO $ startApp defaultEvents root
        liftIO (clickOn "fmap-compose")
        (`shouldBe` True) =<< liftIO (countIs "30")

      it "fmap stops at component boundaries" $ do
        -- The mounted child keeps its own @action@ type and sink: clicking
        -- its button increments the /child's/ model, untouched by the
        -- parent's mapping.
        let parent :: App () ()
            parent = component () noop $ \_ ->
              const () <$> div_ [] [ mount_ testComponent ]
        liftIO $ startApp defaultEvents parent
        mountedComponents >>= (`shouldBe` 2)
        liftIO (clickOn "foo")
        bumped <- liftIO $ pollFor propagationAttempts $ do
          ComponentState {..} <-
            (IM.! 2) <$> readIORef components :: IO (ComponentState () () Int Action)
          pure (_componentModel == 1)
        bumped `shouldBe` True

      it "fmap preserves rendered markup" $ do
        let v :: View () () Int Bool
            v = div_ [ id_ "x", class_ "y", onClick True ]
                  [ "a", vmodel (text . ms), vfrag [ span_ [] [ "b" ] ] ]
        toHtmlWith () () (3 :: Int) (fmap not v)
          `shouldBe` toHtmlWith () () (3 :: Int) v

    describe "Event callback tests" $ do
      it "arrowsSub receives window keydown events" $ do
        -- 'arrowsSub' listens with a synchronous 'addEventListener' callback.
        -- The sub thread installs it asynchronously after mount, so keep
        -- dispatching until the view shows the key.
        _ <- liftIO (startApp defaultEvents arrowsComponent)
        up <- liftIO $ pollFor propagationAttempts $ do
          _ <- eval $ mconcat
            [ "(() => { const ev = new KeyboardEvent('keydown');"
            , " Object.defineProperty(ev, 'keyCode', { value: 38 });"
            , " window.dispatchEvent(ev); })()"
            :: MisoString
            ]
          (== "0,1") <$> readText "arrows-out"
        up `shouldBe` True

      it "an addEventListener callback can fire delegated events re-entrantly" $ do
        _ <- liftIO (startApp defaultEvents blurOnKeyComponent)
        blurred <- liftIO $ pollFor propagationAttempts $ do
          _ <- eval $ mconcat
            [ "(() => { document.getElementById('blur-input').focus();"
            , " window.dispatchEvent(new KeyboardEvent('keydown')); })()"
            :: MisoString
            ]
          (== "blurred") <$> readText "blur-out"
        blurred `shouldBe` True

      it "an event from the browser's event loop updates the view without help" $ do
        -- Other tests dispatch from inside 'eval', on a Haskell thread whose
        -- scheduler loop then runs whatever the handler woke. A real event
        -- comes from the browser's event loop instead: click from a
        -- 'setTimeout', and wait on a single Promise (no Haskell timers that
        -- would run the scheduler loop) that reads the view 200ms later.
        -- See Note [Running the scheduler after a sync callback].
        _ <- liftIO (startApp defaultEvents bumpComponent)
        mounted <- liftIO $ pollFor propagationAttempts $
          fromJSValUnchecked =<< eval ("document.getElementById('bump-btn') !== null" :: MisoString)
        mounted `shouldBe` True
        shown <- liftIO $ fromJSValUnchecked =<< await =<< eval
          ( mconcat
            [ "new Promise(res => setTimeout(() => {"
            , " document.getElementById('bump-btn').click();"
            , " setTimeout(() => res(document.getElementById('bump-out').textContent), 200);"
            , " }, 0))"
            ] :: MisoString )
        shown `shouldBe` ("1" :: MisoString)

    describe "Miso.Subscription.RAF tests" $ do
      it "stopSub from an rAFSub action stops the loop without a crash" $ do
        -- Releasing the 'Sub' while its frame callback was in flight used to
        -- free the callback, which then re-scheduled itself on its freed
        -- handle (getJSVal on WASM), an uncaught error. See
        -- Note [rAFLoop teardown] in Miso.Subscription.Util.
        _ <- liftIO $ eval $ mconcat
          [ "window.__rafErrors = [];"
          , " if (!window.__rafErrorHook) {"
          , "   window.__rafErrorHook = true;"
          , "   window.addEventListener('error', e => window.__rafErrors.push(String(e.message)));"
          , " }"
          :: MisoString
          ]
        _ <- liftIO (startApp defaultEvents rAFStopComponent)
        ticked <- liftIO $ pollFor propagationAttempts $
          (/= "0") <$> readText "raf-ticks"
        ticked `shouldBe` True
        -- A frame can fire between the first tick and the stopSub, so the
        -- count may be past 1; it must not move once the loop is stopped.
        let frames n = liftIO $ void $ await =<< eval
              ( mconcat
                [ "new Promise(res => { let n = 0;"
                , " const f = () => (++n >= " <> ms (n :: Int) <> " ? res(null) : requestAnimationFrame(f));"
                , " requestAnimationFrame(f); })"
                ] :: MisoString )
        frames 5
        settled <- liftIO (readText "raf-ticks")
        frames 10
        after <- liftIO (readText "raf-ticks")
        after `shouldBe` settled
        errors <- liftIO $ fromJSValUnchecked =<< eval ("window.__rafErrors.length" :: MisoString)
        errors `shouldBe` (0 :: Int)
#endif
    pure ()
-----------------------------------------------------------------------------
nativeTests :: Test ()
nativeTests = do
#ifdef NATIVE
    describe "Native input and textarea decoder tests" $ do
      let decodesTo :: [JSON.Pair] -> Bool -> Test ()
          decodesTo composing expected = do
            let detail = JSON.object (("value" JSON..= ("hi" :: MisoString)) : composing)
            JSON.parseEither (decoder inputDecoder) detail
              `shouldBe` Right (InputEvent "hi" 0 0 expected)
            JSON.parseEither (decoder textareaDecoder) detail
              `shouldBe` Right (TextareaEvent "hi" 0 0 expected)

      it "Should decode isComposing sent as a number" $ do
        ["isComposing" JSON..= (0 :: Int)] `decodesTo` False
        ["isComposing" JSON..= (1 :: Int)] `decodesTo` True
      it "Should decode isComposing sent as a boolean" $ do
        ["isComposing" JSON..= False] `decodesTo` False
        ["isComposing" JSON..= True] `decodesTo` True
      it "Should decode a null or absent isComposing as False" $ do
        ["isComposing" JSON..= JSON.Null] `decodesTo` False
        [] `decodesTo` False
#endif
    pure ()
-----------------------------------------------------------------------------
dslAwaitTests :: Test ()
dslAwaitTests = do
    describe "Miso.DSL `await` tests" $ do
      it "Successful Promise resolution should result in a value" $ do
        -- Create a Promise and immediately resolve it with `42`
        val <- liftIO $ do
          promise <- jsg ("Promise" :: MisoString)
          p <- promise # ("resolve" :: MisoString) $ (42 :: Int)
          result <- await p
          fromJSValUnchecked result

        val `shouldBe` (42 :: Int)

      it "A rejected Promise will throw an error we can catch" $ do
        result <- liftIO $ do
          promise <- jsg ("Promise" :: MisoString)
          p <- promise # ("reject" :: MisoString) $ ("TEST_ERROR" :: MisoString)

          -- await p returns a thunk, without evaluate here the exception would
          -- only be thrown when the result is evaluated, so we force its evaluation here
          try @JSException (await p >>= evaluate)

        Data.Either.isLeft result `shouldBe` True
