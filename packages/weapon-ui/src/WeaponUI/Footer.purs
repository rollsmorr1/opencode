module WeaponUI.Footer where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Number.Format (fixed, toStringWith)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP

type Input =
  { connection :: String
  , version :: String
  , status :: String
  , cost :: Number
  , tokens :: Int
  , mode :: String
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
            then HH.text ("v" <> state.version)
            else HH.text ""
        ]
    , HH.div [ HP.class_ (H.ClassName "footer-center") ]
        [ HH.text state.status ]
    , HH.div [ HP.class_ (H.ClassName "footer-right") ]
        [ HH.span [ HP.classes [ H.ClassName "mode-badge", H.ClassName modeClass ] ]
            [ HH.text state.mode ]
        , HH.span [ HP.class_ (H.ClassName "cost") ]
            [ HH.text ("$" <> toStringWith (fixed 4) state.cost) ]
        ]
    ]
  where
  modeClass = if state.mode == "LOCKED" then "locked" else "armed"

handleAction :: forall o m. Action -> H.HalogenM State Action () o m Unit
handleAction = case _ of
  Receive input -> H.put input
