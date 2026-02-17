module WeaponUI.Sidebar where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event (EventType(..))
import Web.UIEvent.MouseEvent as ME
import Weapon.Types (Session, SessionId, Todo)

type Input =
  { sessions :: Array Session
  , active :: Maybe SessionId
  , status :: Map.Map SessionId String
  , todos :: Array Todo
  }

data Output
  = SelectSession SessionId
  | CreateSession
  | RenameSession SessionId
  | DeleteSession SessionId
  | ShareSession SessionId
  | AbortSession SessionId
  | CompactSession SessionId
  | ExportSession SessionId

data Action
  = Receive Input
  | ClickSession SessionId
  | ClickCreate
  | ToggleSection String
  | OpenMenu SessionId Int Int
  | CloseMenu
  | MenuAction String

type State =
  { sessions :: Array Session
  , active :: Maybe SessionId
  , status :: Map.Map SessionId String
  , todos :: Array Todo
  , expanded :: Map.Map String Boolean
  , menu :: Maybe { sid :: SessionId, x :: Int, y :: Int }
  }

component :: forall q m. H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { sessions: input.sessions
      , active: input.active
      , status: input.status
      , todos: input.todos
      , expanded: Map.fromFoldable
          [ Tuple "sessions" true
          , Tuple "progress" true
          ]
      , menu: Nothing
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.div
    [ HP.class_ (H.ClassName "sidebar")
    , HE.onClick \_ -> CloseMenu
    ]
    [ HH.div [ HP.class_ (H.ClassName "sidebar-header") ]
        [ HH.h1_ [ HH.text "weapon" ]
        , HH.button
            [ HP.class_ (H.ClassName "btn btn-accent")
            , HE.onClick \_ -> ClickCreate
            ]
            [ HH.text "+ new" ]
        ]
    , section "sessions" "sessions" $
        HH.div [ HP.class_ (H.ClassName "sidebar-sessions") ]
          (map renderSession state.sessions)
    , if state.todos /= []
        then section "progress" ("progress (" <> show (countDone state.todos) <> "/" <> show (Array.length state.todos) <> ")") $
          HH.div [ HP.class_ (H.ClassName "sidebar-todos") ]
            (map renderTodo state.todos)
        else HH.text ""
    , case state.menu of
        Nothing -> HH.text ""
        Just m -> renderMenu m
    ]
  where
  isExpanded key = fromMaybe false (Map.lookup key state.expanded)

  section key label content =
    HH.div [ HP.class_ (H.ClassName "sidebar-section") ]
      [ HH.button
          [ HP.class_ (H.ClassName "section-header")
          , HE.onClick \_ -> ToggleSection key
          ]
          [ HH.span [ HP.class_ (H.ClassName "section-chevron") ]
              [ HH.text (if isExpanded key then "v" else ">") ]
          , HH.text label
          ]
      , if isExpanded key then content else HH.text ""
      ]

  renderSession session =
    HH.div
      [ HP.classes classes
      , HE.onClick \_ -> ClickSession session.id
      , HE.handler' (EventType "contextmenu") (\e ->
          ME.fromEvent e <#> \me -> OpenMenu session.id (ME.clientX me) (ME.clientY me)
        )
      ]
      [ HH.span [ HP.class_ (H.ClassName statusClass) ] []
      , HH.span [ HP.class_ (H.ClassName "session-title") ]
          [ HH.text title ]
      ]
    where
    active = state.active == Just session.id
    classes = map H.ClassName $
      [ "session-item" ] <> if active then [ "active" ] else []
    title = if session.title == "" then "untitled" else session.title
    status = fromMaybe "idle" (Map.lookup session.id state.status)
    statusClass = "status-dot " <> case status of
      "busy" -> "busy"
      "error" -> "error"
      _ -> "idle"

  renderMenu m =
    HH.div
      [ HP.class_ (H.ClassName "context-menu")
      , HP.style ("top:" <> show m.y <> "px;left:" <> show m.x <> "px")
      ]
      [ menuItem "rename" "Rename"
      , menuItem "share" "Share"
      , menuItem "compact" "Compact"
      , menuItem "export" "Export"
      , menuItem "abort" "Abort"
      , HH.div [ HP.class_ (H.ClassName "context-menu-divider") ] []
      , menuItem "delete" "Delete"
      ]

  menuItem id label =
    HH.button
      [ HP.classes [ H.ClassName "context-menu-item", H.ClassName (if id == "delete" then "danger" else "") ]
      , HE.onClick \_ -> MenuAction id
      ]
      [ HH.text label ]

  renderTodo todo =
    HH.div [ HP.classes [ H.ClassName "todo-item", H.ClassName ("todo-" <> todo.status) ] ]
      [ HH.span [ HP.class_ (H.ClassName "todo-check") ]
          [ HH.text (case todo.status of
              "completed" -> "x"
              "in_progress" -> ">"
              _ -> " ")
          ]
      , HH.span [ HP.class_ (H.ClassName "todo-content") ] [ HH.text todo.content ]
      ]

  countDone todos = Array.length (Array.filter (\t -> t.status == "completed") todos)

handleAction :: forall m. Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> H.modify_ _
    { sessions = input.sessions
    , active = input.active
    , status = input.status
    , todos = input.todos
    }
  ClickSession sid -> do
    H.modify_ _ { menu = Nothing }
    H.raise (SelectSession sid)
  ClickCreate -> H.raise CreateSession
  ToggleSection key -> H.modify_ \s -> s
    { expanded = Map.alter (\v -> Just $ not $ fromMaybe false v) key s.expanded }
  OpenMenu sid x y ->
    H.modify_ _ { menu = Just { sid, x, y } }
  CloseMenu -> H.modify_ _ { menu = Nothing }
  MenuAction action -> do
    state <- H.get
    case state.menu of
      Nothing -> pure unit
      Just m -> do
        H.modify_ _ { menu = Nothing }
        case action of
          "rename" -> H.raise (RenameSession m.sid)
          "delete" -> H.raise (DeleteSession m.sid)
          "share" -> H.raise (ShareSession m.sid)
          "abort" -> H.raise (AbortSession m.sid)
          "compact" -> H.raise (CompactSession m.sid)
          "export" -> H.raise (ExportSession m.sid)
          _ -> pure unit