module WeaponUI.Thread where

import Prelude

import Data.Array as Array
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Effect.Aff.Class (class MonadAff)
import Effect.Class (liftEffect)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.Subscription as HS
import Weapon.Types (Message, MessageId, Part(..), Role(..), SessionId, ToolState(..))
import WeaponUI.Message as Message
import WeaponUI.Part (RenderContext)
import WeaponUI.VirtualScroll as VS

type PartEntry = { id :: String, part :: Part }

type MessageWithParts =
  { info :: Message
  , parts :: Array PartEntry
  }

type Input =
  { messages :: Array MessageWithParts
  , allMessages :: Map.Map MessageId MessageWithParts
  , sessionIndex :: Map.Map SessionId (Array MessageId)
  , sessionStatus :: Map.Map SessionId String
  , active :: Maybe SessionId
  , status :: String
  }

type State =
  { messages :: Array MessageWithParts
  , allMessages :: Map.Map MessageId MessageWithParts
  , sessionIndex :: Map.Map SessionId (Array MessageId)
  , sessionStatus :: Map.Map SessionId String
  , active :: Maybe SessionId
  , status :: String
  , scrollTop :: Number
  , viewportHeight :: Number
  , heights :: Map.Map Int Number
  }

data Action
  = Receive Input
  | Initialize
  | ScrollUpdate Number Number

estimatedH :: Number
estimatedH = 120.0

overscanN :: Int
overscanN = 5

component :: forall q o m. MonadAff m => H.Component q Input o m
component = H.mkComponent
  { initialState: \input ->
      { messages: input.messages
      , allMessages: input.allMessages
      , sessionIndex: input.sessionIndex
      , sessionStatus: input.sessionStatus
      , active: input.active
      , status: input.status
      , scrollTop: 0.0
      , viewportHeight: 800.0
      , heights: Map.empty
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialize
      , receive = Just <<< Receive
      }
  }

data Segment
  = MsgSegment { showHeader :: Boolean, msg :: MessageWithParts }
  | ActivitySegment (Array MessageWithParts)

foreign import buildSegmentsImpl ::
  Array MessageWithParts ->
  (MessageWithParts -> Boolean) ->
  (MessageWithParts -> Role) ->
  (Role -> Role -> Boolean) ->
  (Boolean -> MessageWithParts -> Segment) ->
  (Array MessageWithParts -> Segment) ->
  Array Segment

foreign import computeVisible ::
  (Int -> Number) ->
  Int ->
  Number ->
  Number ->
  Int ->
  { start :: Int, end :: Int, topH :: Number, bottomH :: Number }

render :: forall m. State -> H.ComponentHTML Action () m
render state = case state.active of
  Nothing ->
    HH.div [ HP.class_ (H.ClassName "messages") ]
      [ HH.div [ HP.class_ (H.ClassName "empty-state") ]
          [ HH.text "No session selected" ]
      ]
  Just _ ->
    let ctx = { allMessages: state.allMessages, sessionIndex: state.sessionIndex, sessionStatus: state.sessionStatus }
        segments = buildSegments state.messages
        total = Array.length segments
        vr = computeVisible
          (\i -> fromMaybe estimatedH (Map.lookup i state.heights))
          total state.scrollTop state.viewportHeight overscanN
        visible = Array.slice vr.start (min (vr.end + 1) total) segments
    in HH.div [ HP.class_ (H.ClassName "messages") ]
        ([ busy ]
         <> [ HH.div [ HP.attr (H.AttrName "style") ("height:" <> show vr.topH <> "px") ] [] ]
         <> Array.mapWithIndex (\i seg ->
              HH.div [ HP.attr (H.AttrName "data-virt-idx") (show (vr.start + i)) ]
                [ renderSegment ctx seg ]
            ) visible
         <> [ HH.div [ HP.attr (H.AttrName "style") ("height:" <> show vr.bottomH <> "px") ] [] ]
         <> activity)
  where
  busy = if state.status /= "idle"
    then HH.div [ HP.class_ (H.ClassName "thread-progress") ]
        [ HH.div [ HP.class_ (H.ClassName "thread-progress-bar") ] [] ]
    else HH.text ""
  activity = if state.status /= "idle"
    then [ HH.div [ HP.class_ (H.ClassName "thread-activity") ]
        [ HH.div [ HP.class_ (H.ClassName "activity-dot") ] []
        , HH.text (getActivityMessage state.messages)
        ] ]
    else []

getActivityMessage :: Array MessageWithParts -> String
getActivityMessage messages =
  case findLatestActivity messages of
    Just msg -> msg
    Nothing -> "Working..."
  where
  findLatestActivity msgs =
    case Array.last msgs of
      Nothing -> Nothing
      Just lastMsg ->
        case Array.last lastMsg.parts of
          Nothing -> Just "Thinking..."
          Just lastPart -> activityFromPart lastPart.part

activityFromPart :: Part -> Maybe String
activityFromPart = case _ of
  ToolPart r | r.state == Running || r.state == Pending -> Just (toolActivityMessage r.tool)
  TextPart _ -> Just "Responding..."
  ReasoningPart _ -> Just "Planning next moves..."
  _ -> Nothing

toolActivityMessage :: String -> String
toolActivityMessage = case _ of
  "bash" -> "Running command..."
  "edit" -> "Editing file..."
  "write" -> "Writing file..."
  "read" -> "Reading file..."
  "list" -> "Listing files..."
  "glob" -> "Searching files..."
  "grep" -> "Searching content..."
  "task" -> "Launching agent..."
  "todowrite" -> "Updating tasks..."
  "webfetch" -> "Fetching web content..."
  _ -> "Working..."

buildSegments :: Array MessageWithParts -> Array Segment
buildSegments msgs = buildSegmentsImpl
  msgs
  hasVisibleContent
  (_.info.role)
  (\a b -> a == b)
  (\same msg -> MsgSegment { showHeader: not same, msg })
  ActivitySegment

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

renderSegment :: forall m. RenderContext -> Segment -> H.ComponentHTML Action () m
renderSegment ctx = case _ of
  MsgSegment s -> Message.render ctx { showHeader: s.showHeader } s.msg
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

handleAction :: forall o m. MonadAff m => Action -> H.HalogenM State Action () o m Unit
handleAction = case _ of
  Initialize -> do
    { emitter, listener } <- liftEffect HS.create
    void $ liftEffect $ VS.initVirtualScroll \scrollTop viewportH ->
      HS.notify listener (ScrollUpdate scrollTop viewportH)
    void $ H.subscribe emitter

  ScrollUpdate scrollTop viewportH -> do
    raw <- liftEffect VS.getHeights
    let heights = Array.foldl (\acc e -> Map.insert e.idx e.height acc) Map.empty raw
    H.modify_ \s -> s
      { scrollTop = scrollTop
      , viewportHeight = viewportH
      , heights = Map.union heights s.heights
      }

  Receive input -> do
    state <- H.get
    let sessionChanged = state.active /= input.active
        gotNewContent = Array.length input.messages > Array.length state.messages
    when sessionChanged do
      liftEffect VS.clearHeights
      liftEffect VS.scrollToBottom
    H.modify_ \s -> s
      { messages = input.messages
      , allMessages = input.allMessages
      , sessionIndex = input.sessionIndex
      , sessionStatus = input.sessionStatus
      , active = input.active
      , status = input.status
      , heights = if sessionChanged then Map.empty else s.heights
      }
    when (gotNewContent && input.status /= "idle") $
      liftEffect VS.scrollToBottom
