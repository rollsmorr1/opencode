module WeaponUI.RightPanel where

import Prelude

import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Type.Proxy (Proxy(..))
import WeaponUI.Client (Config)
import WeaponUI.FileTree as FileTree

data Tab = FilesTab | ChangesTab

derive instance eqTab :: Eq Tab

type FileDiff =
  { file :: String
  , before :: String
  , after :: String
  , additions :: Int
  , deletions :: Int
  , status :: String
  }

type Input =
  { open :: Boolean
  , config :: Config
  , diffs :: Array FileDiff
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
                    [ HP.classes [ H.ClassName "rp-tab", H.ClassName (if state.activeTab == FilesTab then "active" else "") ]
                    , HE.onClick \_ -> SelectTab FilesTab
                    ]
                    [ HH.text "Files" ]
                , HH.button
                    [ HP.classes [ H.ClassName "rp-tab", H.ClassName (if state.activeTab == ChangesTab then "active" else "") ]
                    , HE.onClick \_ -> SelectTab ChangesTab
                    ]
                    [ HH.text "Changes" ]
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

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action Slots Output m Unit
handleAction = case _ of
  Receive input -> H.modify_ _ { open = input.open, config = input.config, diffs = input.diffs }
  SelectTab tab -> H.modify_ _ { activeTab = tab }
  ClickClose -> H.raise Close
  HandleFileTree FileTree.Close -> H.raise Close
