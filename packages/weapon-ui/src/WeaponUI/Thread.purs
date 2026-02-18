module WeaponUI.Thread where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Weapon.Types (Message, Part(..), Role(..), SessionId)
import WeaponUI.Message as Message
import WeaponUI.Part as Part

type PartEntry = { id :: String, part :: Part }

type MessageWithParts =
  { info :: Message
  , parts :: Array PartEntry
  }

type Input =
  { messages :: Array MessageWithParts
  , active :: Maybe SessionId
  , status :: String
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

data Segment
  = MsgSegment { showHeader :: Boolean, msg :: MessageWithParts }
  | ActivitySegment (Array MessageWithParts)

render :: forall m. State -> H.ComponentHTML Action () m
render state = case state.active of
  Nothing ->
    HH.div [ HP.class_ (H.ClassName "messages") ]
      [ HH.div [ HP.class_ (H.ClassName "empty-state") ]
          [ HH.text "No session selected" ]
      ]
  Just _ ->
    HH.div [ HP.class_ (H.ClassName "messages") ]
      ([ busy ] <> map renderSegment (buildSegments state.messages) <> activity)
  where
  busy = if state.status /= "idle"
    then HH.div [ HP.class_ (H.ClassName "thread-progress") ]
        [ HH.div [ HP.class_ (H.ClassName "thread-progress-bar") ] [] ]
    else HH.text ""
  activity = if state.status /= "idle"
    then [ HH.div [ HP.class_ (H.ClassName "thread-activity") ]
        [ HH.div [ HP.class_ (H.ClassName "activity-dot") ] []
        , HH.text "Working..."
        ] ]
    else []

buildSegments :: Array MessageWithParts -> Array Segment
buildSegments msgs = go msgs Nothing []
  where
  go arr prevRole acc = case Array.uncons arr of
    Nothing -> acc
    Just { head, tail }
      | hasVisibleContent head ->
          let sameRole = prevRole == Just head.info.role
          in go tail (Just head.info.role) (acc <> [ MsgSegment { showHeader: not sameRole, msg: head } ])
      | otherwise ->
          let span = Array.takeWhile (\m -> not (hasVisibleContent m)) arr
              rest = Array.drop (Array.length span) arr
              lastRole = case Array.last span of
                Just m -> Just m.info.role
                Nothing -> prevRole
          in if Array.null rest
              then go rest prevRole (acc <> map (\m -> MsgSegment { showHeader: false, msg: m }) span)
              else go rest lastRole (acc <> [ ActivitySegment span ])

-- A message has visible content if it has text, tools, files, or patches
-- Only pure reasoning messages get collapsed into Thought groups
hasVisibleContent :: MessageWithParts -> Boolean
hasVisibleContent msg =
  msg.info.role == User || Array.any (\e -> isVisible e.part) msg.parts
  where
  isVisible (TextPart _) = true
  isVisible (ToolPart _) = true
  isVisible (FilePart _) = true
  isVisible (PatchPart _) = false
  isVisible (AgentPart _) = true
  isVisible (ImagePart _) = true
  isVisible _ = false

renderSegment :: forall m. Segment -> H.ComponentHTML Action () m
renderSegment = case _ of
  MsgSegment s -> Message.render { showHeader: s.showHeader } s.msg
  ActivitySegment msgs -> renderThought msgs

renderThought :: forall m. Array MessageWithParts -> H.ComponentHTML Action () m
renderThought msgs =
  let allParts = Array.concatMap (\m -> m.parts) msgs
      lines = Array.mapMaybe reasoningLine allParts
  in HH.details [ HP.class_ (H.ClassName "activity-group") ]
      [ HH.summary [ HP.class_ (H.ClassName "activity-summary") ]
          [ HH.text "Thought" ]
      , HH.div [ HP.class_ (H.ClassName "activity-details") ]
          (map (\t -> HH.div [ HP.class_ (H.ClassName "activity-line") ] [ HH.text t ]) lines)
      ]

reasoningLine :: PartEntry -> Maybe String
reasoningLine entry = case entry.part of
  ReasoningPart r -> Just (String.take 120 r.text <> if String.length r.text > 120 then "..." else "")
  _ -> Nothing

handleAction :: forall o m. Action -> H.HalogenM State Action () o m Unit
handleAction = case _ of
  Receive input -> H.put input
