module WeaponUI.Prompt where

import Prelude

import Data.Maybe (Maybe(..))
import Effect.Class (class MonadEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.UIEvent.KeyboardEvent as KE
import Weapon.Types (SessionId)

type Input =
  { active :: Maybe SessionId
  , busy :: Boolean
  }

data Output = Send String

data Action
  = Receive Input
  | UpdateText String
  | HandleKey KE.KeyboardEvent
  | ClickSend

type State =
  { text :: String
  , active :: Maybe SessionId
  , busy :: Boolean
  }

component :: forall q m. MonadEffect m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { text: ""
      , active: input.active
      , busy: input.busy
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.div [ HP.class_ (H.ClassName "prompt") ]
    [ HH.textarea
        [ HP.class_ (H.ClassName "prompt-input")
        , HP.placeholder placeholder
        , HP.value state.text
        , HP.rows 1
        , HP.disabled disabled
        , HE.onValueInput UpdateText
        , HE.onKeyDown HandleKey
        ]
    , HH.button
        [ HP.classes [ H.ClassName "btn-send" ]
        , HP.disabled disabled
        , HE.onClick \_ -> ClickSend
        ]
        [ HH.text "send" ]
    ]
  where
  disabled = state.busy || state.active == Nothing
  placeholder = case state.active of
    Nothing -> "select a session"
    Just _ -> if state.busy then "waiting..." else "send a message"

handleAction :: forall m. MonadEffect m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> H.modify_ _ { active = input.active, busy = input.busy }
  UpdateText text -> H.modify_ _ { text = text }
  HandleKey ev ->
    if KE.key ev == "Enter" && not (KE.shiftKey ev) then do
      state <- H.get
      if state.text /= "" && not state.busy
        then do
          H.raise (Send state.text)
          H.modify_ _ { text = "" }
        else pure unit
    else pure unit
  ClickSend -> do
    state <- H.get
    if state.text /= "" && not state.busy
      then do
        H.raise (Send state.text)
        H.modify_ _ { text = "" }
      else pure unit
