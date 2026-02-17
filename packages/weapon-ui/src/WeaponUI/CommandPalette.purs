module WeaponUI.CommandPalette where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect.Class (class MonadEffect, liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event as Event
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.MouseEvent as ME

type Command =
  { id :: String
  , label :: String
  , shortcut :: String
  }

type Input = { open :: Boolean }

data Output
  = Execute String
  | Close

data Action
  = Receive Input
  | UpdateFilter String
  | HandleKey KE.KeyboardEvent
  | ClickCommand String
  | ClickOverlay
  | StopProp ME.MouseEvent

type State =
  { open :: Boolean
  , filter :: String
  , selected :: Int
  }

commands :: Array Command
commands =
  [ { id: "session.new", label: "New Session", shortcut: "Ctrl+N" }
  , { id: "session.list", label: "Session List", shortcut: "Ctrl+L" }
  , { id: "session.share", label: "Share Session", shortcut: "" }
  , { id: "session.rename", label: "Rename Session", shortcut: "" }
  , { id: "session.abort", label: "Abort", shortcut: "" }
  , { id: "session.delete", label: "Delete Session", shortcut: "" }
  , { id: "model.switch", label: "Switch Model", shortcut: "Ctrl+M" }
  , { id: "agent.switch", label: "Switch Agent", shortcut: "" }
  , { id: "settings", label: "Settings", shortcut: "" }
  , { id: "display.thinking", label: "Toggle Thinking", shortcut: "Ctrl+T" }
  , { id: "display.sidebar", label: "Toggle Sidebar", shortcut: "Ctrl+B" }
  ]

component :: forall q m. MonadEffect m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input -> { open: input.open, filter: "", selected: 0 }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state
  | not state.open = HH.text ""
  | otherwise =
      HH.div
        [ HP.class_ (H.ClassName "dialog-overlay")
        , HE.onClick \_ -> ClickOverlay
        ]
        [ HH.div
            [ HP.class_ (H.ClassName "palette-content")
            , HE.onClick \e -> StopProp e
            ]
            [ HH.input
                [ HP.class_ (H.ClassName "palette-input")
                , HP.placeholder "Type a command..."
                , HP.value state.filter
                , HE.onValueInput UpdateFilter
                , HE.onKeyDown HandleKey
                , HP.autofocus true
                ]
            , HH.div [ HP.class_ (H.ClassName "palette-list") ]
                (Array.mapWithIndex renderCmd filtered)
            ]
        ]
  where
  filtered = Array.filter (\c -> cmdMatches state.filter c.label) commands
  cmdMatches f label = f == "" || String.contains (String.Pattern (String.toLower f)) (String.toLower label)
  renderCmd idx cmd =
    HH.button
      [ HP.classes (map H.ClassName $ [ "palette-item" ] <> if idx == state.selected then [ "selected" ] else [])
      , HE.onClick \_ -> ClickCommand cmd.id
      ]
      [ HH.span [ HP.class_ (H.ClassName "palette-label") ] [ HH.text cmd.label ]
      , if cmd.shortcut /= ""
          then HH.span [ HP.class_ (H.ClassName "palette-shortcut") ] [ HH.text cmd.shortcut ]
          else HH.text ""
      ]

handleAction :: forall m. MonadEffect m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> H.modify_ _ { open = input.open }
  UpdateFilter f -> H.modify_ _ { filter = f, selected = 0 }
  HandleKey ev
    | KE.key ev == "Escape" -> H.raise Close
    | KE.key ev == "Enter" -> do
        state <- H.get
        let filtered = Array.filter (\c -> matches state.filter c.label) commands
        case Array.index filtered state.selected of
          Just cmd -> H.raise (Execute cmd.id)
          Nothing -> pure unit
    | KE.key ev == "ArrowDown" -> H.modify_ \s -> s { selected = min (s.selected + 1) (Array.length commands - 1) }
    | KE.key ev == "ArrowUp" -> H.modify_ \s -> s { selected = max (s.selected - 1) 0 }
    | otherwise -> pure unit
  ClickCommand id -> H.raise (Execute id)
  ClickOverlay -> H.raise Close
  StopProp me -> liftEffect $ Event.stopPropagation (ME.toEvent me)

matches :: String -> String -> Boolean
matches f label = f == "" || String.contains (String.Pattern (String.toLower f)) (String.toLower label)
