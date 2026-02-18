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
  , sessionStatus :: Map.Map SessionId String
  , active :: Maybe SessionId
  , status :: String
  }

type State =
  { messages :: Array MessageWithParts
  , allMessages :: Map.Map MessageId MessageWithParts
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

render :: forall m. State -> H.ComponentHTML Action () m
render state = case state.active of
  Nothing ->
    HH.div [ HP.class_ (H.ClassName "messages") ]
      [ HH.div [ HP.class_ (H.ClassName "empty-state") ]
          [ HH.text "No session selected" ]
      ]
  Just _ ->
    let ctx = { allMessages: state.allMessages, sessionStatus: state.sessionStatus }
        segments = buildSegments state.messages
        total = Array.length segments
        range = visibleRange state total
        topH = cumHeight state.heights 0 range.start
        bottomH = cumHeight state.heights range.end total
        visible = Array.slice range.start (min (range.end + 1) total) segments
    in HH.div [ HP.class_ (H.ClassName "messages") ]
        ([ busy ]
         <> [ HH.div [ HP.attr (H.AttrName "style") ("height:" <> show topH <> "px") ] [] ]
         <> Array.mapWithIndex (\i seg ->
              HH.div [ HP.attr (H.AttrName "data-virt-idx") (show (range.start + i)) ]
                [ renderSegment ctx seg ]
            ) visible
         <> [ HH.div [ HP.attr (H.AttrName "style") ("height:" <> show bottomH <> "px") ] [] ]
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

-- Cumulative height of items [from..to)
cumHeight :: Map.Map Int Number -> Int -> Int -> Number
cumHeight heights from to = go from 0.0
  where
  go i acc
    | i >= to = acc
    | otherwise = go (i + 1) (acc + fromMaybe estimatedH (Map.lookup i heights))

-- Determine which items are visible given scroll position
visibleRange :: State -> Int -> { start :: Int, end :: Int }
visibleRange _ 0 = { start: 0, end: 0 }
visibleRange state total =
  let h i = fromMaybe estimatedH (Map.lookup i state.heights)
      findStart i offset
        | i >= total = max 0 (total - 1)
        | offset + h i > state.scrollTop = i
        | otherwise = findStart (i + 1) (offset + h i)
      rawStart = findStart 0 0.0
      startOffset = cumHeight state.heights 0 rawStart
      findEnd i offset
        | i >= total = total - 1
        | offset >= state.scrollTop + state.viewportHeight = max 0 (i - 1)
        | otherwise = findEnd (i + 1) (offset + h i)
      rawEnd = findEnd rawStart startOffset
      start = max 0 (rawStart - overscanN)
      end = min (total - 1) (rawEnd + overscanN)
  in { start, end: max start end }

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
    when sessionChanged $ liftEffect VS.clearHeights
    H.modify_ \s -> s
      { messages = input.messages
      , allMessages = input.allMessages
      , sessionStatus = input.sessionStatus
      , active = input.active
      , status = input.status
      , heights = if sessionChanged then Map.empty else s.heights
      }
