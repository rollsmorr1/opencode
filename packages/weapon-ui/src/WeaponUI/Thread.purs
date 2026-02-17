module WeaponUI.Thread where

import Prelude

import Data.Maybe (Maybe(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Weapon.Types (Message, Part, SessionId)
import WeaponUI.Message as Message

type PartEntry = { id :: String, part :: Part }

type MessageWithParts =
  { info :: Message
  , parts :: Array PartEntry
  }

type Input =
  { messages :: Array MessageWithParts
  , active :: Maybe SessionId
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
render state = case state.active of
  Nothing ->
    HH.div [ HP.class_ (H.ClassName "messages") ]
      [ HH.div [ HP.class_ (H.ClassName "empty-state") ]
          [ HH.text "no session selected" ]
      ]
  Just _ ->
    HH.div [ HP.class_ (H.ClassName "messages") ]
      (map Message.render state.messages)

handleAction :: forall o m. Action -> H.HalogenM State Action () o m Unit
handleAction = case _ of
  Receive input -> H.put input
