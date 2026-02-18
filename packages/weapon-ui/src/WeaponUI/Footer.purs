module WeaponUI.Footer where

import Prelude

import Data.Int (floor)
import Data.Maybe (Maybe(..))
import Data.Number.Format (fixed, toStringWith)
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.Subscription as HS
import WeaponUI.Timer as Timer

type Input =
  { connection :: String
  , version :: String
  , status :: String
  , cost :: Number
  , turnCost :: Number
  , mode :: String
  , permissions :: Int
  , directory :: String
  }

type State =
  { connection :: String
  , version :: String
  , status :: String
  , cost :: Number
  , turnCost :: Number
  , mode :: String
  , permissions :: Int
  , directory :: String
  , startTime :: Maybe Number
  , elapsed :: Int
  , tickSub :: Maybe H.SubscriptionId
  , intervalId :: Maybe Int
  }

data Action = Receive Input | Tick

component :: forall q o m. MonadAff m => H.Component q Input o m
component = H.mkComponent
  { initialState: \i ->
      { connection: i.connection
      , version: i.version
      , status: i.status
      , cost: i.cost
      , turnCost: i.turnCost
      , mode: i.mode
      , permissions: i.permissions
      , directory: i.directory
      , startTime: Nothing
      , elapsed: 0
      , tickSub: Nothing
      , intervalId: Nothing
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.div [ HP.class_ (H.ClassName "footer") ]
    [ HH.div [ HP.class_ (H.ClassName "footer-left") ]
        [ HH.div [ HP.class_ (H.ClassName "connection-indicator") ]
            [ HH.span [ HP.classes [ H.ClassName "connection-dot", H.ClassName state.connection ] ] []
            , HH.text state.connection
            ]
        , if state.version /= ""
            then HH.span [ HP.class_ (H.ClassName "footer-version") ] [ HH.text ("v" <> state.version) ]
            else HH.text ""
        , if state.directory /= ""
            then HH.span [ HP.class_ (H.ClassName "footer-dir") ] [ HH.text state.directory ]
            else HH.text ""
        ]
    , HH.div [ HP.class_ (H.ClassName "footer-center") ]
        [ HH.span [ HP.classes [ H.ClassName "status-label", H.ClassName statusClass ] ]
            [ HH.text statusLabel ]
        , if busy && state.elapsed > 0
            then HH.span [ HP.class_ (H.ClassName "footer-elapsed") ] [ HH.text (formatElapsed state.elapsed) ]
            else HH.text ""
        , if busy && state.turnCost > 0.0
            then HH.span [ HP.class_ (H.ClassName "footer-cost") ] [ HH.text ("$" <> toStringWith (fixed 4) state.turnCost) ]
            else HH.text ""
        ]
    , HH.div [ HP.class_ (H.ClassName "footer-right") ]
        [ if state.permissions > 0
            then HH.span [ HP.class_ (H.ClassName "permission-badge") ]
              [ HH.text (show state.permissions <> " pending") ]
            else HH.text ""
        , HH.span [ HP.classes [ H.ClassName "mode-badge", H.ClassName modeClass ] ]
            [ HH.text state.mode ]
        ]
    ]
  where
  busy = state.status /= "idle"
  modeClass = if state.mode == "LOCKED" then "locked" else "armed"
  statusClass = case state.status of
    "idle" -> "idle"
    _ -> "busy"
  statusLabel = case state.status of
    "idle" -> "idle"
    "busy" -> "working"
    "retry" -> "retrying"
    s -> s

handleAction :: forall o m. MonadAff m => Action -> H.HalogenM State Action () o m Unit
handleAction = case _ of
  Receive input -> do
    old <- H.get
    H.modify_ _
      { connection = input.connection
      , version = input.version
      , status = input.status
      , cost = input.cost
      , turnCost = input.turnCost
      , mode = input.mode
      , permissions = input.permissions
      , directory = input.directory
      }
    let wasBusy = old.status /= "idle"
    let nowBusy = input.status /= "idle"
    case wasBusy, nowBusy of
      false, true -> do
        t <- liftEffect Timer.now
        H.modify_ _ { startTime = Just t, elapsed = 0 }
        startTicker
      true, false -> do
        stopTicker
        H.modify_ _ { startTime = Nothing, elapsed = 0 }
      _, _ -> pure unit

  Tick -> do
    state <- H.get
    case state.startTime of
      Nothing -> pure unit
      Just t0 -> do
        t <- liftEffect Timer.now
        H.modify_ _ { elapsed = floor ((t - t0) / 1000.0) }

startTicker :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
startTicker = do
  stopTicker
  { emitter, listener } <- liftEffect HS.create
  iid <- liftEffect $ Timer.setInterval 1000 (HS.notify listener Tick)
  subId <- H.subscribe emitter
  H.modify_ _ { tickSub = Just subId, intervalId = Just iid }

stopTicker :: forall o m. MonadAff m => H.HalogenM State Action () o m Unit
stopTicker = do
  state <- H.get
  case state.intervalId of
    Nothing -> pure unit
    Just iid -> liftEffect $ Timer.clearInterval iid
  case state.tickSub of
    Nothing -> pure unit
    Just subId -> H.unsubscribe subId
  H.modify_ _ { tickSub = Nothing, intervalId = Nothing }

formatElapsed :: Int -> String
formatElapsed s
  | s < 60 = show s <> "s"
  | otherwise = show (s `div` 60) <> "m " <> show (s `mod` 60) <> "s"
