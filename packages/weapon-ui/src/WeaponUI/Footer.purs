module WeaponUI.Footer where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Number.Format (fixed, toStringWith)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Weapon.Types (TokenUsage)

type Input =
  { connection :: String
  , version :: String
  , status :: String
  , cost :: Number
  , mode :: String
  , permissions :: Int
  , tokens :: Maybe TokenUsage
  }

data Action = Receive Input

type State = Input

component :: forall q o m. H.Component q Input o m
component = H.mkComponent
  { initialState: identity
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
        ]
    , HH.div [ HP.class_ (H.ClassName "footer-center") ]
        [ HH.span [ HP.classes [ H.ClassName "status-label", H.ClassName statusClass ] ]
            [ HH.text statusLabel ]
        , case state.tokens of
            Just t -> HH.span [ HP.class_ (H.ClassName "footer-tokens") ]
              [ HH.text (show t.input <> "/" <> show t.output <> " tokens") ]
            Nothing -> HH.text ""
        ]
    , HH.div [ HP.class_ (H.ClassName "footer-right") ]
        [ if state.permissions > 0
            then HH.span [ HP.class_ (H.ClassName "permission-badge") ]
              [ HH.text (show state.permissions <> " pending") ]
            else HH.text ""
        , HH.span [ HP.classes [ H.ClassName "mode-badge", H.ClassName modeClass ] ]
            [ HH.text state.mode ]
        , HH.span [ HP.class_ (H.ClassName "cost") ]
            [ HH.text ("$" <> toStringWith (fixed 4) state.cost) ]
        ]
    ]
  where
  modeClass = if state.mode == "LOCKED" then "locked" else "armed"
  statusClass = case state.status of
    "idle" -> "idle"
    _ -> "busy"
  statusLabel = case state.status of
    "idle" -> "idle"
    "busy" -> "working"
    "retry" -> "retrying"
    s -> s

handleAction :: forall o m. Action -> H.HalogenM State Action () o m Unit
handleAction = case _ of
  Receive input -> H.put input
