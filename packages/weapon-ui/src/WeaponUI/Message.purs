module WeaponUI.Message where

import Prelude

import Data.Maybe (Maybe(..), fromMaybe)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H
import Weapon.Types (Message, Part(..), Role(..), ToolState(..))
import WeaponUI.Part as Part

type MessageWithParts =
  { info :: Message
  , parts :: Array Part
  }

render :: forall w i. MessageWithParts -> HH.HTML w i
render msg =
  HH.div [ HP.classes [ H.ClassName "message", H.ClassName roleClass ] ]
    [ HH.div [ HP.class_ (H.ClassName "message-header") ]
        [ HH.span [ HP.classes [ H.ClassName "message-role", H.ClassName roleClass ] ]
            [ HH.text roleName ]
        , case msg.info.modelID of
            Just model -> HH.span [ HP.class_ (H.ClassName "message-model") ] [ HH.text model ]
            Nothing -> HH.text ""
        ]
    , HH.div [ HP.class_ (H.ClassName "message-parts") ]
        (map Part.render msg.parts)
    ]
  where
  roleClass = case msg.info.role of
    User -> "user"
    Assistant -> "assistant"
  roleName = case msg.info.role of
    User -> "you"
    Assistant -> "weapon"
