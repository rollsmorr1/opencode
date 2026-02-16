module WeaponUI.Sidebar where

import Prelude

import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Weapon.Types (Session, SessionId)

type Input =
  { sessions :: Array Session
  , active :: Maybe SessionId
  , status :: Map.Map SessionId String
  }

data Output
  = SelectSession SessionId
  | CreateSession

data Action
  = Receive Input
  | ClickSession SessionId
  | ClickCreate

type State = Input

component :: forall q m. H.Component q Input Output m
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
  HH.div [ HP.class_ (H.ClassName "sidebar") ]
    [ HH.div [ HP.class_ (H.ClassName "sidebar-header") ]
        [ HH.h1_ [ HH.text "sessions" ]
        , HH.button
            [ HP.class_ (H.ClassName "btn btn-accent")
            , HE.onClick \_ -> ClickCreate
            ]
            [ HH.text "+ new" ]
        ]
    , HH.div [ HP.class_ (H.ClassName "sidebar-sessions") ]
        (map renderSession state.sessions)
    ]
  where
  renderSession session =
    HH.button
      [ HP.classes classes
      , HE.onClick \_ -> ClickSession session.id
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

handleAction :: forall m. Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> H.put input
  ClickSession sid -> H.raise (SelectSession sid)
  ClickCreate -> H.raise CreateSession
