module WeaponUI.InfoPanel where

import Prelude

import Data.Maybe (Maybe(..))
import Data.String as String
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Weapon.Types (TokenUsage)

type Input =
  { tokens :: Maybe TokenUsage
  , directory :: String
  , model :: String
  , agent :: String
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
  HH.div [ HP.class_ (H.ClassName "info-panel") ]
    [ case state.tokens of
        Just t ->
          HH.div [ HP.class_ (H.ClassName "info-section") ]
            [ HH.div [ HP.class_ (H.ClassName "info-section-title") ] [ HH.text "context" ]
            , metric "input" (show t.input)
            , metric "output" (show t.output)
            , metric "reasoning" (show t.reasoning)
            , metric "cache read" (show t.cache.read)
            , metric "cache write" (show t.cache.write)
            , metric "total" (show t.total)
            ]
        Nothing -> HH.text ""
    , if state.model /= "" || state.agent /= ""
        then HH.div [ HP.class_ (H.ClassName "info-section") ]
          [ HH.div [ HP.class_ (H.ClassName "info-section-title") ] [ HH.text "session" ]
          , if state.model /= "" then metric "model" state.model else HH.text ""
          , if state.agent /= "" then metric "agent" state.agent else HH.text ""
          , if state.directory /= "" then metric "dir" state.directory else HH.text ""
          ]
        else HH.text ""
    ]

metric :: forall w i. String -> String -> HH.HTML w i
metric label value =
  HH.div [ HP.class_ (H.ClassName "sidebar-metric") ]
    [ HH.span [ HP.class_ (H.ClassName "metric-label") ] [ HH.text label ]
    , HH.span [ HP.class_ (H.ClassName "metric-value") ] [ HH.text value ]
    ]

handleAction :: forall o m. Action -> H.HalogenM State Action () o m Unit
handleAction = case _ of
  Receive input -> H.put input
