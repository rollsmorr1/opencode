module WeaponUI.RightPanel where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String as Data.String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))
import Weapon.Types (Part(..), Role(..), TokenUsage)
import WeaponUI.Client (Config)
import WeaponUI.FileTree as FileTree
import WeaponUI.Icon as Icon

data Tab = FilesTab | ChangesTab | MetricsTab

derive instance eqTab :: Eq Tab

type FileDiff =
  { file :: String
  , before :: String
  , after :: String
  , additions :: Int
  , deletions :: Int
  , status :: String
  }

type MessageInfo =
  { role :: Role
  , parts :: Array { part :: Part }
  }

type Input =
  { open :: Boolean
  , config :: Config
  , diffs :: Array FileDiff
  , tokens :: Maybe TokenUsage
  , cost :: Number
  , turnCost :: Number
  , model :: String
  , agent :: String
  , directory :: String
  , messages :: Array MessageInfo
  }

data Output
  = Close

data Action
  = Receive Input
  | SelectTab Tab
  | ClickClose
  | HandleFileTree FileTree.Output

type State =
  { open :: Boolean
  , config :: Config
  , diffs :: Array FileDiff
  , activeTab :: Tab
  , tokens :: Maybe TokenUsage
  , cost :: Number
  , turnCost :: Number
  , model :: String
  , agent :: String
  , directory :: String
  , messages :: Array MessageInfo
  }

type Slots =
  ( fileTree :: forall q. H.Slot q FileTree.Output Unit
  )

_fileTree = Proxy :: Proxy "fileTree"

component :: forall q m. MonadAff m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { open: input.open
      , config: input.config
      , diffs: input.diffs
      , activeTab: FilesTab
      , tokens: input.tokens
      , cost: input.cost
      , turnCost: input.turnCost
      , model: input.model
      , agent: input.agent
      , directory: input.directory
      , messages: input.messages
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state
  | not state.open = HH.text ""
  | otherwise =
      HH.div [ HP.class_ (H.ClassName "right-panel") ]
        [ HH.div [ HP.class_ (H.ClassName "rp-header") ]
            [ HH.div [ HP.class_ (H.ClassName "rp-tabs") ]
                [ HH.button
                    [ HP.classes [ H.ClassName "rp-tab-icon", H.ClassName (if state.activeTab == FilesTab then "active" else "") ]
                    , HE.onClick \_ -> SelectTab FilesTab
                    , HP.title "Files"
                    ]
                    [ Icon.icon "folder" ]
                , HH.button
                    [ HP.classes [ H.ClassName "rp-tab-icon", H.ClassName (if state.activeTab == ChangesTab then "active" else "") ]
                    , HE.onClick \_ -> SelectTab ChangesTab
                    , HP.title "Changes"
                    ]
                    [ Icon.icon "git-compare" ]
                , HH.button
                    [ HP.classes [ H.ClassName "rp-tab-icon", H.ClassName (if state.activeTab == MetricsTab then "active" else "") ]
                    , HE.onClick \_ -> SelectTab MetricsTab
                    , HP.title "Metrics"
                    ]
                    [ Icon.icon "gauge" ]
                ]
            ]
        , HH.div [ HP.class_ (H.ClassName "rp-body") ]
            (renderTabContent state)
        ]

renderTabContent :: forall m. MonadAff m => State -> Array (H.ComponentHTML Action Slots m)
renderTabContent state = case state.activeTab of
  FilesTab ->
    [ HH.slot _fileTree unit FileTree.component { open: true, config: state.config, showHeader: false } HandleFileTree ]
  ChangesTab ->
    if state.diffs == []
      then [ HH.div [ HP.class_ (H.ClassName "rp-empty") ] [ HH.text "No changes yet" ] ]
      else renderChanges state.diffs
  MetricsTab ->
    [ renderMetrics state ]

renderChanges :: forall w i. Array FileDiff -> Array (HH.HTML w i)
renderChanges diffs =
  diffs # map \diff ->
    let
      statusColor = case diff.status of
        "added" -> "change-added"
        "deleted" -> "change-deleted"
        _ -> "change-modified"
    in HH.div [ HP.class_ (H.ClassName "change-item") ]
      [ HH.div [ HP.class_ (H.ClassName "change-header") ]
          [ HH.span [ HP.classes [ H.ClassName "change-status", H.ClassName statusColor ] ]
              [ HH.text (statusLabel diff.status) ]
          , HH.span [ HP.class_ (H.ClassName "change-file") ] [ HH.text diff.file ]
          ]
      , HH.div [ HP.class_ (H.ClassName "change-stats") ]
          [ if diff.additions > 0
              then HH.span [ HP.class_ (H.ClassName "change-additions") ]
                [ HH.text ("+" <> show diff.additions) ]
              else HH.text ""
          , if diff.deletions > 0
              then HH.span [ HP.class_ (H.ClassName "change-deletions") ]
                [ HH.text ("-" <> show diff.deletions) ]
              else HH.text ""
          ]
      ]

statusLabel :: String -> String
statusLabel = case _ of
  "added" -> "A"
  "deleted" -> "D"
  "modified" -> "M"
  _ -> "M"

renderMetrics :: forall w i. State -> HH.HTML w i
renderMetrics state =
  let
    stats = computeStats state.messages
  in
    HH.div [ HP.class_ (H.ClassName "metrics-content") ]
      [ renderContextSection state.tokens
      , renderCostSection state.cost state.turnCost
      , renderSessionSection stats
      , renderToolSection stats.tools
      , renderInfoSection "Model" state.model
      , renderInfoSection "Agent" state.agent
      , renderInfoSection "Directory" state.directory
      ]

type Stats =
  { turns :: Int
  , messages :: Int
  , tools :: Array (Tuple String Int)
  }

computeStats :: Array MessageInfo -> Stats
computeStats msgs =
  let
    turns = Array.length (Array.filter (\m -> m.role == Assistant) msgs)
    messages = Array.length msgs
    toolMap = foldl countTools Map.empty msgs
    tools = Map.toUnfoldable toolMap # Array.sortBy (\(Tuple _ a) (Tuple _ b) -> compare b a)
  in
    { turns, messages, tools }

countTools :: Map.Map String Int -> MessageInfo -> Map.Map String Int
countTools acc msg = foldl countPart acc msg.parts
  where
    countPart m entry = case entry.part of
      ToolPart t -> Map.insertWith (+) t.tool 1 m
      _ -> m

renderContextSection :: forall w i. Maybe TokenUsage -> HH.HTML w i
renderContextSection Nothing =
  HH.div [ HP.class_ (H.ClassName "metrics-section") ]
    [ HH.div [ HP.class_ (H.ClassName "metrics-label") ] [ HH.text "CONTEXT" ]
    , HH.div [ HP.class_ (H.ClassName "metrics-row") ]
        [ HH.span [ HP.class_ (H.ClassName "metric-label") ] [ HH.text "no data" ] ]
    ]
renderContextSection (Just t) =
  let
    total = t.input + t.output
    pct = if total > 0 then toNumber t.input / toNumber total * 100.0 else 0.0
    widthStr = show (min 100.0 pct) <> "%"
    barClass = if pct > 90.0 then "critical" else if pct > 75.0 then "warning" else ""
  in
    HH.div [ HP.class_ (H.ClassName "metrics-section") ]
      [ HH.div [ HP.class_ (H.ClassName "metrics-label") ] [ HH.text "CONTEXT" ]
      , HH.div [ HP.class_ (H.ClassName "metrics-bar") ]
          [ HH.div [ HP.classes [ H.ClassName "metrics-bar-fill", H.ClassName barClass ]
                    , HP.attr (H.AttrName "style") ("width:" <> widthStr)
                    ] []
          ]
      , metricRow "total" (formatNumber t.total)
      , metricRow "input" (formatNumber t.input)
      , metricRow "output" (formatNumber t.output)
      , metricRow "reasoning" (formatNumber t.reasoning)
      , metricRow "cache read" (formatNumber t.cache.read)
      , metricRow "cache write" (formatNumber t.cache.write)
      ]

renderCostSection :: forall w i. Number -> Number -> HH.HTML w i
renderCostSection cost turnCost =
  HH.div [ HP.class_ (H.ClassName "metrics-section") ]
    [ HH.div [ HP.class_ (H.ClassName "metrics-label") ] [ HH.text "COST" ]
    , metricRow "session" ("$" <> formatCost cost)
    , metricRow "turn" ("$" <> formatCost turnCost)
    ]

renderSessionSection :: forall w i. Stats -> HH.HTML w i
renderSessionSection stats =
  HH.div [ HP.class_ (H.ClassName "metrics-section") ]
    [ HH.div [ HP.class_ (H.ClassName "metrics-label") ] [ HH.text "SESSION" ]
    , metricRow "messages" (show stats.messages)
    , metricRow "turns" (show stats.turns)
    ]

renderToolSection :: forall w i. Array (Tuple String Int) -> HH.HTML w i
renderToolSection tools =
  if Array.null tools then HH.text ""
  else
    HH.div [ HP.class_ (H.ClassName "metrics-section") ]
      ([ HH.div [ HP.class_ (H.ClassName "metrics-label") ] [ HH.text "TOOLS" ] ]
        <> map (\(Tuple name count) -> metricRow name (show count)) tools
      )

renderInfoSection :: forall w i. String -> String -> HH.HTML w i
renderInfoSection label value =
  HH.div [ HP.class_ (H.ClassName "metrics-section") ]
    [ HH.div [ HP.class_ (H.ClassName "metrics-label") ] [ HH.text label ]
    , HH.div [ HP.class_ (H.ClassName "metrics-value-block") ]
        [ HH.text (if value == "" then "—" else value) ]
    ]

metricRow :: forall w i. String -> String -> HH.HTML w i
metricRow label value =
  HH.div [ HP.class_ (H.ClassName "metrics-row") ]
    [ HH.span [ HP.class_ (H.ClassName "metric-label") ] [ HH.text label ]
    , HH.span [ HP.class_ (H.ClassName "metric-value") ] [ HH.text value ]
    ]

formatNumber :: Int -> String
formatNumber n =
  if n >= 1000 then show (n / 1000) <> "," <> padLeft (show (n `mod` 1000))
  else show n
  where
    padLeft s
      | Data.String.length s == 1 = "00" <> s
      | Data.String.length s == 2 = "0" <> s
      | otherwise = s

formatCost :: Number -> String
formatCost n = show n

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action Slots Output m Unit
handleAction = case _ of
  Receive input -> H.modify_ _
    { open = input.open
    , config = input.config
    , diffs = input.diffs
    , tokens = input.tokens
    , cost = input.cost
    , turnCost = input.turnCost
    , model = input.model
    , agent = input.agent
    , directory = input.directory
    , messages = input.messages
    }
  SelectTab tab -> H.modify_ _ { activeTab = tab }
  ClickClose -> H.raise Close
  HandleFileTree FileTree.Close -> H.raise Close
