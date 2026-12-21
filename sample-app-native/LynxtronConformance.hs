{-# LANGUAGE CPP                #-}
{-# LANGUAGE DeriveAnyClass     #-}
{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase         #-}
{-# LANGUAGE OverloadedStrings  #-}
{-# LANGUAGE StaticPointers     #-}
-- | Self-checking fixture for "Miso.Native.Lynxtron". On mount it calls every
-- function of the bridge against the host in @desktop/conformance.js@ and
-- reports each outcome to that host, which exits 0 when every probe it
-- expects has passed. Nothing has to be tapped, so it runs unattended:
--
-- > cd sample-app-native/desktop && npm install && npm run conformance
--
-- The probes cover the failure paths as well as the working ones: a handler
-- that throws, a channel nobody handles, a rejected Promise, a name that was
-- never exposed, a native module that does not exist.
module Main where

import           Data.IORef (newIORef, readIORef, writeIORef)
import           GHC.Generics (Generic)
import           Miso hiding (text_)
import qualified Miso.CSS as CSS
#ifdef __MHS__
import           Miso.JSON (FromJSON (..), ToJSON (..), Value(..), object, withObject, (.:), (.=))
#else
import           Miso.JSON (FromJSON, ToJSON, Value(..), object, toJSON, (.=))
#endif
import           Miso.Native
import           Miso.Native.Lynxtron
import           Miso.Native.Module (callNativeModuleWith)

data Action
  = Boot
  | Probed MisoString Bool MisoString
  -- ^ Probe name, whether it passed, and what the bridge said
  deriving stock (Generic)
#ifndef __MHS__
  deriving anyclass (ToJSON, FromJSON)
#endif

newtype Model = Model { probes :: [(MisoString, Bool, MisoString)] }
  deriving stock (Eq, Generic)
#ifndef __MHS__
  deriving anyclass (ToJSON, FromJSON)
#endif

#ifdef __MHS__
-- MicroHs has no Generic metadata, so the generic ToJSON/FromJSON defaults do
-- not work there; these give the same information by hand.
instance ToJSON Action where
  toJSON Boot            = object [ "tag" .= ("Boot" :: MisoString) ]
  toJSON (Probed n ok d) = object [ "tag" .= ("Probed" :: MisoString), "name" .= n, "ok" .= ok, "detail" .= d ]
instance FromJSON Action where
  parseJSON = withObject "Action" $ \o -> do
    tag <- o .: "tag"
    case (tag :: MisoString) of
      "Boot"   -> pure Boot
      "Probed" -> Probed <$> o .: "name" <*> o .: "ok" <*> o .: "detail"
      _        -> fail "Action: unknown tag"
instance ToJSON Model where
  toJSON (Model ps) = object [ "probes" .= [ toJSON (Probed n ok d) | (n, ok, d) <- ps ] ]
instance FromJSON Model where
  parseJSON = withObject "Model" $ \o -> do
    ps <- o .: "probes"
    pure (Model [ (n, ok, d) | Probed n ok d <- ps ])
#endif

main :: IO ()
main = nativeWithContext nativeEvents () (static (mountStatic app))

app :: Component () () Model Action
app = (component (Model []) updateModel viewModel)
  { subs =
      [ nodeEventSub "ping" (expect "nodeEventSub" (7 :: Int))
      , nodeEventSubArgs "pair" (expect "nodeEventSubArgs" (7 :: Int, "seven" :: MisoString))
      ]
  , mount = Just Boot
  }

-- | Passes when the bridge answered with exactly this value.
expect :: Eq a => MisoString -> a -> Either MisoString a -> Action
expect name want = \case
  Right got
    | got == want -> Probed name True ""
    | otherwise   -> Probed name False "unexpected value"
  Left err        -> Probed name False err

-- | Passes when the bridge reported a failure, which is what these probes ask for.
expectLeft :: MisoString -> Either MisoString Value -> Action
expectLeft name = \case
  Left err -> Probed name True err
  Right _  -> Probed name False "expected a failure"

updateModel :: Action -> Effect () () Model Action
updateModel = \case
  Probed name ok detail -> do
    modify $ \m -> m { probes = probes m ++ [(name, ok, detail)] }
    io_ $ sendNode "probe" (object [ "name" .= name, "ok" .= ok, "detail" .= detail ])
  Boot -> withSink $ \sink -> do
    sink . expect "isLynxtron" True . Right =<< isLynxtron

    -- card -> node, request/reply
    invokeNode "echo" ("hello" :: MisoString) $
      sink . expect "invokeNode" ("hello" :: MisoString)
    invokeNode "later" (object []) $
      sink . expect "invokeNode (Promise)" ("later" :: MisoString)
    invokeNodeTimeout 5000 "echo" ("in time" :: MisoString) $
      sink . expect "invokeNodeTimeout (reply)" ("in time" :: MisoString)
    -- an hour is more microseconds than fit in 32 bits
    invokeNodeTimeout 3600000 "echo" ("an hour" :: MisoString) $
      sink . expect "invokeNodeTimeout (long limit)" ("an hour" :: MisoString)
    invokeNodeTimeout 1500 "no-such-handler" (object []) $
      sink . expectLeft "invokeNodeTimeout (no handler)"
    invokeNodeTimeout 1500 "throws" (object []) $
      sink . expectLeft "invokeNodeTimeout (handler throws)"
    callNativeModuleWith "no-such-module" "call" [] $
      sink . expectLeft "callNativeModuleWith (no module)"
    callNativeModuleWith "bridge" "no-such-method" [] $
      sink . expectLeft "callNativeModuleWith (no method)"

    -- preload API, as JSON
    sink . expect "callExposed" (5 :: Int)
      =<< callExposed "add" [toJSON (2 :: Int), toJSON (3 :: Int)]
    sink . expect "callExposed (Promise)" ("hello, miso" :: MisoString)
      =<< callExposed "greet" [String "miso"]
    sink . expect "callExposed (nested)" ("ABC" :: MisoString)
      =<< callExposed "text.upper" [String "abc"]
    sink . expectLeft "callExposed (not exposed)" =<< callExposed "not-exposed" []
    sink . expectLeft "callExposed (rejected Promise)" =<< callExposed "rejects" []
    sink . expectLeft "callExposed (function throws)" =<< callExposed "throws" []
    sink . expectLeft "callExposed (not a function)" =<< callExposed "version" []

    -- preload API, as JavaScript values
    version <- traverse fromJSVal =<< getExposed "version"
    sink (expect "getExposed" (Just (42 :: Int)) version)

    -- a Haskell function passed to Node, which calls it
    seen     <- newIORef Nothing
    callback <- syncCallback1 (\v -> writeIORef seen =<< fromJSVal v)
    word     <- toJSVal ("called back" :: MisoString)
    _        <- callExposedRaw "applyTo" [word, callback]
    got      <- readIORef seen
    sink (expect "callExposedRaw (callback)" (Just ("called back" :: MisoString)) (Right got))

    -- an object returned by Node, kept and used
    start <- toJSVal (10 :: Int)
    callExposedRaw "createCounter" [start] >>= \case
      Left err      -> sink (Probed "callExposedRaw (returned object)" False err)
      Right counter -> do
        _ <- counter # ("next" :: MisoString) $ ()
        n <- fromJSVal =<< (counter # ("next" :: MisoString) $ ())
        sink (expect "callExposedRaw (returned object)" (Just (12 :: Int)) (Right n))

    -- the host answers this with the "ping" and "pair" events
    sendNode "ready" (object [])

viewModel :: Model -> View () () Model Action
viewModel (Model results) =
  view_
    [ CSS.style_
      [ CSS.width "100%", CSS.height "100vh", CSS.display "flex", CSS.flexDirection "column"
      , CSS.padding "20px", CSS.backgroundColor (CSS.RGB 15 23 42) ]
    ]
    (line CSS.white "Miso.Native.Lynxtron conformance" : map result results)
  where
    result (name, ok, detail)
      | ok        = line CSS.lime ("pass  " <> name)
      | otherwise = line CSS.tomato ("FAIL  " <> name <> ": " <> detail)
    line colour s =
      text_
        [ CSS.style_ [ CSS.fontSize "14px", CSS.lineHeight "1.5", CSS.color colour ] ]
        [ text s ]
