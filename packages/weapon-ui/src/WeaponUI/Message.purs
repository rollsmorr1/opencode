module WeaponUI.Message (render) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Number.Format (fixed, toStringWith)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H
import Weapon.Types (Message, Part(..), Role(..))
import WeaponUI.Part (RenderContext)
import WeaponUI.Part as Part

hidden :: forall w i. HH.HTML w i
hidden = HH.span [ HP.class_ (H.ClassName "sr-only") ] []

type PartEntry = { id :: String, part :: Part }

type MessageWithParts =
  { info :: Message
  , parts :: Array PartEntry
  }

type RenderConfig = { showHeader :: Boolean }

render :: forall w i. RenderContext -> RenderConfig -> MessageWithParts -> HH.HTML w i
render ctx cfg msg = case msg.info.role of
  User -> renderUser ctx msg
  Assistant -> renderAssistant ctx cfg msg

renderUser :: forall w i. RenderContext -> MessageWithParts -> HH.HTML w i
renderUser ctx msg =
  HH.div [ HP.class_ (H.ClassName "msg-user") ]
    (map (\e -> Part.renderWithContext ctx e.id e.part) visible)
  where
  visible = Array.filter (\e -> not (isHidden e.part)) msg.parts

renderAssistant :: forall w i. RenderContext -> RenderConfig -> MessageWithParts -> HH.HTML w i
renderAssistant ctx cfg msg =
  HH.div [ HP.class_ (H.ClassName "msg-assistant") ]
    (header <> groupParts ctx visible)
  where
  visible = Array.filter (\e -> not (isHidden e.part)) msg.parts
  header = if cfg.showHeader
    then [ HH.div [ HP.class_ (H.ClassName "msg-meta") ]
        ([ case msg.info.modelID of
            Just model -> HH.span [ HP.class_ (H.ClassName "msg-model") ] [ HH.text model ]
            Nothing -> hidden
        , case msg.info.cost of
            Just c | c > 0.0 -> HH.span [ HP.class_ (H.ClassName "msg-cost") ]
              [ HH.text ("$" <> toStringWith (fixed 4) c) ]
            _ -> hidden
        ] <> case msg.info.mode of
            Just m -> [ HH.span [ HP.classes [ H.ClassName "mode-badge", H.ClassName (if m == "LOCKED" then "locked" else "armed") ] ]
              [ HH.text m ] ]
            Nothing -> [])
      ]
    else []

groupParts :: forall w i. RenderContext -> Array PartEntry -> Array (HH.HTML w i)
groupParts ctx parts = go parts []
  where
  go arr acc = case Array.uncons arr of
    Nothing -> acc
    Just { head, tail }
      | isInline head.part ->
          let badges = Array.cons head (Array.takeWhile (\e -> isInline e.part) tail)
              rest = Array.drop (Array.length badges - 1) tail
          in go rest (acc <> [ HH.div [ HP.class_ (H.ClassName "badge-group") ]
              (map (\e -> Part.renderWithContext ctx e.id e.part) badges) ])
      | otherwise ->
          go tail (acc <> [ Part.renderWithContext ctx head.id head.part ])

isInline :: Part -> Boolean
isInline (ToolPart r) = r.tool == "glob" || r.tool == "list"
isInline _ = false

isHidden :: Part -> Boolean
isHidden (StepStartPart _) = true
isHidden (StepFinishPart _) = true
isHidden (SnapshotPart _) = true
isHidden (UnknownPart _) = true
isHidden (PatchPart _) = true
isHidden _ = false
