module WeaponUI.Message where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Number.Format (fixed, toStringWith)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H
import Weapon.Types (Message, Part(..), Role(..))
import WeaponUI.Part as Part

type PartEntry = { id :: String, part :: Part }

type MessageWithParts =
  { info :: Message
  , parts :: Array PartEntry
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
        , case msg.info.cost of
            Just c | c > 0.0 -> HH.span [ HP.class_ (H.ClassName "message-cost") ]
              [ HH.text ("$" <> toStringWith (fixed 4) c) ]
            _ -> HH.text ""
        , case msg.info.mode of
            Just m -> HH.span [ HP.classes [ H.ClassName "mode-badge", H.ClassName (if m == "LOCKED" then "locked" else "armed") ] ]
              [ HH.text m ]
            Nothing -> HH.text ""
        ]
    , HH.div [ HP.class_ (H.ClassName "message-parts") ]
        (renderParts msg.parts)
    ]
  where
  roleClass = case msg.info.role of
    User -> "user"
    Assistant -> "assistant"
  roleName = case msg.info.role of
    User -> "you"
    Assistant -> "weapon"

renderParts :: forall w i. Array PartEntry -> Array (HH.HTML w i)
renderParts entries =
  let visible = Array.filter (\e -> not (isHiddenPart e.part)) entries
  in map (\e -> Part.render e.part) visible

isHiddenPart :: Part -> Boolean
isHiddenPart (StepStartPart _) = true
isHiddenPart (SnapshotPart _) = true
isHiddenPart (UnknownPart _) = true
isHiddenPart _ = false
