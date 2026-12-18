-----------------------------------------------------------------------------
{-# LANGUAGE CPP                #-}
{-# LANGUAGE DeriveAnyClass     #-}
{-# LANGUAGE DeriveGeneric      #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE LambdaCase         #-}
{-# LANGUAGE OverloadedStrings  #-}
{-# LANGUAGE RecordWildCards    #-}
{-# LANGUAGE StaticPointers     #-}
-----------------------------------------------------------------------------
-- | Deterministic dual-thread conformance fixture using only Lynx core
-- @<view>@ and @<text>@ elements. Optional gallery behaviors must not be able
-- to truncate the tree before IFR, BTS, MTS, churn, or lifecycle probes run.
--
-- Every probe also writes a @conformance: ...@ line with @console.log@, which
-- Lynx copies to the device log, so that @android/conformance-test.sh@ can
-- check the state after each tap.
module Main where
-----------------------------------------------------------------------------
import           GHC.Generics (Generic)
import           Miso hiding (text_)
import qualified Miso.CSS as CSS
import           Miso.Html.Property (id_)
#ifdef __MHS__
import           Miso.JSON (FromJSON (..), ToJSON (..), object, withObject, (.:), (.=))
#else
import           Miso.JSON (FromJSON, ToJSON)
#endif
import           Miso.Native
import qualified Miso.Native.Element.View.Event as VE
import           Miso.Native.MainThread (setStyleProperty)
-----------------------------------------------------------------------------
data Action
  = Boot
  | IncrementBTS
  | ToggleDynamic
  | PaintMTS DOMRef
  | ReadMTS DOMRef Int
  deriving stock (Generic)
#ifndef __MHS__
  deriving anyclass (ToJSON, FromJSON)
#endif

data Model = Model
  { probeCount     :: Int
  , dynamicVisible :: Bool
  , lastEvent      :: MisoString
  } deriving stock (Eq, Generic)
#ifndef __MHS__
    deriving anyclass (ToJSON, FromJSON)
#endif
#ifdef __MHS__
-- MicroHs has no Generic metadata (field and constructor names), so the
-- generic ToJSON/FromJSON defaults do not work there; these give the same
-- information by hand.
instance ToJSON Action where
  toJSON Boot          = object [ "tag" .= ("Boot" :: MisoString) ]
  toJSON IncrementBTS  = object [ "tag" .= ("IncrementBTS" :: MisoString) ]
  toJSON ToggleDynamic = object [ "tag" .= ("ToggleDynamic" :: MisoString) ]
  toJSON (PaintMTS r)  = object [ "tag" .= ("PaintMTS" :: MisoString), "ref" .= r ]
  toJSON (ReadMTS r n) = object [ "tag" .= ("ReadMTS" :: MisoString), "ref" .= r, "n" .= n ]
instance FromJSON Action where
  parseJSON = withObject "Action" $ \o -> do
    tag <- o .: "tag"
    case (tag :: MisoString) of
      "Boot"          -> pure Boot
      "IncrementBTS"  -> pure IncrementBTS
      "ToggleDynamic" -> pure ToggleDynamic
      "PaintMTS"      -> PaintMTS <$> o .: "ref"
      "ReadMTS"       -> ReadMTS <$> o .: "ref" <*> o .: "n"
      _               -> fail "Action: unknown tag"
instance ToJSON Model where
  toJSON Model {..} = object
    [ "probeCount" .= probeCount, "dynamicVisible" .= dynamicVisible, "lastEvent" .= lastEvent ]
instance FromJSON Model where
  parseJSON = withObject "Model" $ \o ->
    Model <$> o .: "probeCount" <*> o .: "dynamicVisible" <*> o .: "lastEvent"
#endif
-----------------------------------------------------------------------------
main :: IO ()
main =
  nativeWithContext nativeEvents ()
    (static (mountStatic probeComponent))

probeComponent :: Component () () Model Action
probeComponent = (component initialModel updateModel viewModel) { mount = Just Boot }
  where
    initialModel = Model
      { probeCount = 0
      , dynamicVisible = True
      , lastEvent = "boot"
      }

updateModel :: Action -> Effect () () Model Action
updateModel = \case
  Boot ->
    logStatus
  IncrementBTS -> do
    modify $ \m -> m
      { probeCount = probeCount m + 1
      , lastEvent = "bts: increment"
      }
    logStatus
  ToggleDynamic -> do
    modify $ \m -> m
      { dynamicVisible = not (dynamicVisible m)
      , lastEvent = "bts: toggle dynamic"
      }
    logStatus
  PaintMTS domRef -> do
    io_ (setStyleProperty domRef "background-color" "#f59e0b")
    io_ (consoleLog "conformance: mts paint")
  ReadMTS domRef n -> do
    io_ (setStyleProperty domRef "opacity" (opacityForCount n))
    io_ (consoleLog ("conformance: mts read count=" <> ms (show n)))

logStatus :: Effect () () Model Action
logStatus = do
  m <- get
  io_ (consoleLog ("conformance: " <> statusLine m))

statusLine :: Model -> MisoString
statusLine Model{..} = ms
  ( "count=" <> show probeCount
 <> " dynamic=" <> show dynamicVisible
 <> " last=" <> fromMisoString lastEvent
  )

viewModel :: Model -> View () () Model Action
viewModel m@Model{..} =
  view_
    [ id_ "probe-root"
    , CSS.style_
      [ CSS.width "100%"
      , CSS.height "100vh"
      , CSS.display "flex"
      , CSS.flexDirection "column"
      , CSS.padding "24px"
      , CSS.backgroundColor (CSS.RGB 15 23 42)
      ]
    ]
    [ text_
      [ id_ "probe-title"
      , CSS.style_
        [ CSS.fontSize "24px"
        , CSS.fontWeight "700"
        , CSS.color CSS.white
        , lineHeight
        , CSS.marginBottom "12px"
        ]
      ]
      [ text "Miso Lynx dual-thread conformance" ]
    , text_
      [ id_ "probe-status"
      , CSS.style_
        [ CSS.fontSize "15px"
        , CSS.color CSS.lime
        , lineHeight
        , CSS.marginBottom "12px"
        ]
      ]
      [ text (statusLine m) ]
    , btsIncrementButton
    , dynamicSection dynamicVisible
    , mtsPaintSection
    , mtsReadSection
    , childSection probeCount
    ]

lineHeight :: CSS.Style
lineHeight = CSS.lineHeight "1.4"

panelStyle :: [CSS.Style]
panelStyle =
  [ CSS.width "100%"
  , CSS.height "64px"
  , CSS.flexShrink 0
  , CSS.display "flex"
  , CSS.alignItems "center"
  , CSS.justifyContent "center"
  , CSS.marginBottom "10px"
  , CSS.borderRadius "10px"
  ]

btsIncrementButton :: View context props Model Action
btsIncrementButton =
  view_
    [ id_ "bts-increment"
    , VE.onTap IncrementBTS
    , CSS.style_ (panelStyle <> [CSS.backgroundColor CSS.steelblue])
    ]
    [ label "tap: BTS increment + declarative rerender" ]

dynamicSection :: Bool -> View context props Model Action
dynamicSection visible =
  view_
    [ id_ "dynamic-section"
    , CSS.style_
      [ CSS.width "100%"
      , CSS.flexShrink 0
      , CSS.display "flex"
      , CSS.flexDirection "column"
      ]
    ]
    [ view_
      [ id_ "dynamic-toggle"
      , VE.onTap ToggleDynamic
      , CSS.style_ (panelStyle <> [CSS.backgroundColor CSS.seagreen])
      ]
      [ label "tap: BTS remove/insert dynamic child" ]
    , view_
      [ id_ "dynamic-slot"
      , CSS.style_
        [ CSS.width "100%"
        , CSS.height "52px"
        , CSS.flexShrink 0
        , CSS.marginBottom "10px"
        ]
      ]
      [ dynamicChild | visible ]
    ]

dynamicChild :: View context props Model Action
dynamicChild =
  view_
    [ id_ "dynamic-child"
    , CSS.style_
      [ CSS.width "100%"
      , CSS.height "52px"
      , CSS.display "flex"
      , CSS.alignItems "center"
      , CSS.justifyContent "center"
      , CSS.backgroundColor CSS.darkslategray
      , CSS.borderRadius "10px"
      ]
    ]
    [ label "dynamic child is mounted" ]

mtsPaintSection :: View context props Model Action
mtsPaintSection =
  view_
    [ id_ "mts-paint-shell"
    , CSS.style_ (panelStyle <> [CSS.backgroundColor (CSS.RGB 51 65 85)])
    ]
    [ view_
      [ id_ "mts-paint"
      , event (static (VE.onTapMainWith PaintMTS))
      , CSS.style_
        [ CSS.width "94%"
        , CSS.height "48px"
        , CSS.display "flex"
        , CSS.alignItems "center"
        , CSS.justifyContent "center"
        , CSS.borderRadius "8px"
        ]
      ]
      [ label "tap: MTS-only background-color" ]
    ]

mtsReadSection :: View context props Model Action
mtsReadSection =
  view_
    [ id_ "mts-read-shell"
    , CSS.style_ (panelStyle <> [CSS.backgroundColor CSS.mediumpurple])
    ]
    [ view_
      [ id_ "mts-read"
      , event (static
          (onMain "tap" emptyDecoder
            (\() m domRef -> ReadMTS domRef (probeCount m))))
      , CSS.style_
        [ CSS.width "94%"
        , CSS.height "48px"
        , CSS.display "flex"
        , CSS.alignItems "center"
        , CSS.justifyContent "center"
        ]
      ]
      [ label "tap: MTS reads hydrated BTS count" ]
    ]

label :: MisoString -> View context props model action
label value =
  text_
    [ CSS.style_
      [ CSS.fontSize "15px"
      , CSS.fontWeight "600"
      , CSS.color CSS.white
      , lineHeight
      ]
    ]
    [ text value ]
-----------------------------------------------------------------------------
data ChildProps = ChildProps
  { parentCount :: Int
  } deriving stock (Eq, Generic)
#ifndef __MHS__
    deriving anyclass (ToJSON, FromJSON)
#endif

data ChildModel = ChildModel
  { childCount :: Int
  } deriving stock (Eq, Generic)
#ifndef __MHS__
    deriving anyclass (ToJSON, FromJSON)
#endif

data ChildAction = IncrementChild
  deriving stock (Generic)
#ifndef __MHS__
  deriving anyclass (ToJSON, FromJSON)
#endif

#ifdef __MHS__
instance ToJSON ChildProps where
  toJSON ChildProps {..} = object [ "parentCount" .= parentCount ]
instance FromJSON ChildProps where
  parseJSON = withObject "ChildProps" $ \o -> ChildProps <$> o .: "parentCount"
instance ToJSON ChildModel where
  toJSON ChildModel {..} = object [ "childCount" .= childCount ]
instance FromJSON ChildModel where
  parseJSON = withObject "ChildModel" $ \o -> ChildModel <$> o .: "childCount"
instance ToJSON ChildAction where
  toJSON IncrementChild = object [ "tag" .= ("IncrementChild" :: MisoString) ]
instance FromJSON ChildAction where
  parseJSON = withObject "ChildAction" $ \o -> do
    tag <- o .: "tag"
    case (tag :: MisoString) of
      "IncrementChild" -> pure IncrementChild
      _                -> fail "ChildAction: unknown tag"
#endif

childComponent :: Component () ChildProps ChildModel ChildAction
childComponent = component (ChildModel 0) childUpdate childView

childUpdate :: ChildAction -> Effect () ChildProps ChildModel ChildAction
childUpdate IncrementChild = do
  modify $ \m -> m { childCount = childCount m + 1 }
  m <- get
  p <- getProps
  io_ (consoleLog ("conformance: child " <> childStatus p m))

childStatus :: ChildProps -> ChildModel -> MisoString
childStatus ChildProps{..} ChildModel{..} = ms
  ( "parentCount=" <> show parentCount
 <> " childCount=" <> show childCount
  )

childView :: ChildModel -> View () ChildProps ChildModel ChildAction
childView m =
  withProps $ \p ->
  view_
    [ id_ "child-button"
    , VE.onTap IncrementChild
    , CSS.style_ (panelStyle <> [CSS.backgroundColor CSS.indigo])
    ]
    [ text_
      [ id_ "child-status"
      , CSS.style_
        [ CSS.fontSize "15px"
        , CSS.fontWeight "600"
        , CSS.color CSS.white
        , lineHeight
        ]
      ]
      [ text ("tap child: " <> childStatus p m) ]
    ]

childSection :: Int -> View () () Model Action
childSection count =
  view_
    [ id_ "child-slot"
    , CSS.style_
      [ CSS.width "100%"
      , CSS.flexShrink 0
      ]
    ]
    [ vcomp (ChildProps count) (static (mountStatic childComponent)) ]

opacityForCount :: Int -> MisoString
opacityForCount n =
  ms (show (max 0.35 (min 1 (0.35 + fromIntegral n * 0.13)) :: Double))
-----------------------------------------------------------------------------
