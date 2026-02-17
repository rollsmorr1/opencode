module WeaponUI.Prompt where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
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
  , model :: String
  , agent :: String
  }

data Output
  = Send String
  | Shell String
  | SlashCommand String
  | OpenModelSelector
  | OpenAgentSelector

data Action
  = Receive Input
  | UpdateText String
  | HandleKey KE.KeyboardEvent
  | ClickSend
  | ClickModel
  | ClickAgent

type State =
  { text :: String
  , active :: Maybe SessionId
  , busy :: Boolean
  , model :: String
  , agent :: String
  , history :: Array String
  , historyIdx :: Int
  }

component :: forall q m. MonadEffect m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { text: ""
      , active: input.active
      , busy: input.busy
      , model: input.model
      , agent: input.agent
      , history: []
      , historyIdx: -1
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
    [ HH.div [ HP.class_ (H.ClassName "prompt-box") ]
        [ HH.textarea
            [ HP.class_ (H.ClassName "prompt-input")
            , HP.placeholder placeholder
            , HP.value state.text
            , HP.rows 1
            , HP.disabled disabled
            , HE.onValueInput UpdateText
            , HE.onKeyDown HandleKey
            ]
        , HH.div [ HP.class_ (H.ClassName "prompt-toolbar") ]
            [ HH.div [ HP.class_ (H.ClassName "prompt-toolbar-left") ]
                [ HH.button
                    [ HP.class_ (H.ClassName "prompt-chip agent-chip")
                    , HE.onClick \_ -> ClickAgent
                    ]
                    [ HH.text state.agent ]
                , HH.button
                    [ HP.class_ (H.ClassName "prompt-chip model-chip")
                    , HE.onClick \_ -> ClickModel
                    ]
                    [ HH.text (truncate 30 state.model) ]
                ]
            , HH.div [ HP.class_ (H.ClassName "prompt-toolbar-right") ]
                [ HH.button
                    [ HP.class_ (H.ClassName "prompt-send")
                    , HP.disabled disabled
                    , HE.onClick \_ -> ClickSend
                    ]
                    [ HH.text "\x2191" ]
                ]
            ]
        ]
    ]
  where
  disabled = state.busy || state.active == Nothing
  placeholder = case state.active of
    Nothing -> "select a session"
    Just _ -> if state.busy then "working..." else "ask anything..."

truncate :: Int -> String -> String
truncate n s = if String.length s > n then String.take n s <> "..." else s

handleAction :: forall m. MonadEffect m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> H.modify_ _ { active = input.active, busy = input.busy, model = input.model, agent = input.agent }
  UpdateText text -> H.modify_ _ { text = text, historyIdx = -1 }
  HandleKey ev -> do
    state <- H.get
    case KE.key ev of
      "Enter" | not (KE.shiftKey ev) -> submit
      "ArrowUp" | state.text == "" -> do
        let idx = min (state.historyIdx + 1) (Array.length state.history - 1)
        case Array.index state.history idx of
          Just h -> H.modify_ _ { text = h, historyIdx = idx }
          Nothing -> pure unit
      "ArrowDown" | state.historyIdx >= 0 -> do
        let idx = state.historyIdx - 1
        if idx < 0
          then H.modify_ _ { text = "", historyIdx = -1 }
          else case Array.index state.history idx of
            Just h -> H.modify_ _ { text = h, historyIdx = idx }
            Nothing -> pure unit
      _ -> pure unit
  ClickSend -> submit
  ClickModel -> H.raise OpenModelSelector
  ClickAgent -> H.raise OpenAgentSelector

submit :: forall m. MonadEffect m => H.HalogenM State Action () Output m Unit
submit = do
  state <- H.get
  if state.text == "" || state.busy then pure unit
  else do
    let trimmed = state.text
    H.modify_ \s -> s
      { text = ""
      , historyIdx = -1
      , history = Array.cons trimmed (Array.take 99 s.history)
      }
    if isShell trimmed
      then H.raise (Shell (String.drop 1 trimmed))
      else if isSlash trimmed
        then H.raise (SlashCommand trimmed)
        else H.raise (Send trimmed)

isShell :: String -> Boolean
isShell t = String.take 1 t == "!"

isSlash :: String -> Boolean
isSlash t = String.take 1 t == "/"
