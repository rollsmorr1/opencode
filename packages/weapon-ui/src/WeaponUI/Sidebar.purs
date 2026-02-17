module WeaponUI.Sidebar where

import Prelude

import Data.Array as Array
import Data.Int as Int
import Data.Nullable (Nullable, toMaybe)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as Data.String
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Effect.Unsafe (unsafePerformEffect)
import Effect (Effect)
import Web.Event.Event (EventType(..))
import Web.UIEvent.MouseEvent as ME
import Weapon.Types (Session, SessionId, Todo)
import WeaponUI.Icon as Icon

foreign import now :: Effect Number
foreign import confirm_ :: String -> Effect Boolean
foreign import prompt_ :: String -> String -> Effect (Nullable String)

type Input =
  { sessions :: Array Session
  , active :: Maybe SessionId
  , status :: Map.Map SessionId String
  , todos :: Array Todo
  }

data Output
  = SelectSession SessionId
  | CreateSession
  | RenameSession SessionId String
  | DeleteSession SessionId
  | ShareSession SessionId
  | AbortSession SessionId
  | CompactSession SessionId
  | ExportSession SessionId
  | OpenSettings

data Action
  = Receive Input
  | ClickSession SessionId
  | ClickCreate
  | ClickSettings
  | ToggleDir String
  | OpenMenu SessionId Int Int
  | CloseMenu
  | MenuAction String

type State =
  { sessions :: Array Session
  , active :: Maybe SessionId
  , status :: Map.Map SessionId String
  , todos :: Array Todo
  , collapsed :: Map.Map String Boolean
  , menu :: Maybe { sid :: SessionId, x :: Int, y :: Int }
  }

component :: forall q m. H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { sessions: input.sessions
      , active: input.active
      , status: input.status
      , todos: input.todos
      , collapsed: Map.empty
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
    [ HH.button
        [ HP.class_ (H.ClassName "new-session-btn")
        , HE.onClick \_ -> ClickCreate
        ]
        [ Icon.iconSm "plus", HH.text " New session" ]
    , HH.div [ HP.class_ (H.ClassName "sidebar-label") ] [ HH.text "Sessions" ]
    , HH.div [ HP.class_ (H.ClassName "sidebar-sessions") ]
        (if Array.null state.sessions
          then [ HH.div [ HP.class_ (H.ClassName "sidebar-empty") ] [ HH.text "No sessions yet" ] ]
          else renderGrouped state)
    , case state.menu of
        Nothing -> HH.text ""
        Just m -> renderMenu m
    ]
  where
  renderGrouped st =
    let groups = groupByDir st.sessions
    in Array.concatMap (\g -> renderGroup st g) groups

  renderGroup st { dir, sessions } =
    let isCollapsed = fromMaybe false (Map.lookup dir st.collapsed)
    in [ HH.button
          [ HP.class_ (H.ClassName "dir-header")
          , HE.onClick \_ -> ToggleDir dir
          ]
          [ HH.span [ HP.class_ (H.ClassName "dir-chevron") ]
              [ if isCollapsed then Icon.iconSm "chevron-right" else Icon.iconSm "chevron-down" ]
          , HH.span [ HP.class_ (H.ClassName "dir-name") ] [ HH.text dir ]
          ]
       ] <> if isCollapsed then [] else map (renderSession st) sessions

  renderSession st session =
    HH.div
      [ HP.classes classes
      , HE.onClick \_ -> ClickSession session.id
      , HE.handler' (EventType "contextmenu") (\e ->
          ME.fromEvent e <#> \me -> OpenMenu session.id (ME.clientX me) (ME.clientY me)
        )
      ]
      [ HH.span [ HP.class_ (H.ClassName "session-title") ] [ HH.text title ]
      , HH.span [ HP.class_ (H.ClassName "session-time") ] [ HH.text (timeAgo session.time.updated) ]
      ]
    where
    active = st.active == Just session.id
    classes = map H.ClassName $
      [ "session-item" ] <> if active then [ "active" ] else []
    title = if session.title == "" || Data.String.contains (Data.String.Pattern "New session") session.title
              then "New Session"
              else session.title

  renderMenu m =
    HH.div
      [ HP.class_ (H.ClassName "context-menu")
      , HP.style ("top:" <> show m.y <> "px;left:" <> show m.x <> "px")
      ]
      [ menuItem "rename" "Rename"
      , menuItem "share" "Share"
      , menuItem "compact" "Compact"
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

type DirGroup = { dir :: String, sessions :: Array Session }

groupByDir :: Array Session -> Array DirGroup
groupByDir sessions =
  let dirs = Array.nub (map (\s -> lastSegment s.directory) sessions)
  in map (\dir -> { dir, sessions: Array.filter (\s -> lastSegment s.directory == dir) sessions }) dirs

lastSegment :: String -> String
lastSegment s = go s
  where
  go str = case Data.String.indexOf (Data.String.Pattern "/") str of
    Just i -> go (Data.String.drop (i + 1) str)
    Nothing -> str

timeAgo :: Number -> String
timeAgo ts =
  let current = unsafePerformEffect now
      diff = Int.floor ((current - ts) / 1000.0)
  in if diff < 5 then "now"
     else if diff < 60 then show diff <> "s"
     else if diff < 3600 then show (diff / 60) <> "m"
     else if diff < 86400 then show (diff / 3600) <> "h"
     else show (diff / 86400) <> "d"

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
  ClickSettings -> H.raise OpenSettings
  ToggleDir dir -> H.modify_ \s -> s
    { collapsed = Map.alter (\v -> Just $ not $ fromMaybe false v) dir s.collapsed }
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
          "rename" -> do
            let result = unsafePerformEffect (prompt_ "Rename session" "")
            case toMaybe result of
              Just title | title /= "" -> H.raise (RenameSession m.sid title)
              _ -> pure unit
          "delete" -> do
            let confirmed = unsafePerformEffect (confirm_ "Delete this session?")
            if confirmed then H.raise (DeleteSession m.sid) else pure unit
          "share" -> H.raise (ShareSession m.sid)
          "abort" -> H.raise (AbortSession m.sid)
          "compact" -> H.raise (CompactSession m.sid)
          _ -> pure unit
