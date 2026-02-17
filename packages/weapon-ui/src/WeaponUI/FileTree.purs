module WeaponUI.FileTree where

import Prelude

import Data.Argonaut (Json)
import Data.Argonaut.Core (toArray, toObject)
import Data.Argonaut.Decode.Decoders (decodeString)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String as String
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import WeaponUI.Client as Client
import WeaponUI.Client (Config)
import WeaponUI.Icon as Icon

type FileNode =
  { name :: String
  , path :: String
  , nodeType :: String
  }

type Input =
  { open :: Boolean
  , config :: Config
  }

data Output = Close

data Action
  = Receive Input
  | Load
  | ToggleDir String
  | ClickClose

type State =
  { open :: Boolean
  , config :: Config
  , nodes :: Map.Map String (Array FileNode)
  , expanded :: Set.Set String
  , loading :: Set.Set String
  }

component :: forall q m. MonadAff m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { open: input.open
      , config: input.config
      , nodes: Map.empty
      , expanded: Set.empty
      , loading: Set.empty
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state
  | not state.open = HH.text ""
  | otherwise =
      HH.div [ HP.class_ (H.ClassName "filetree") ]
        [ HH.div [ HP.class_ (H.ClassName "ft-header") ]
            [ HH.span [ HP.class_ (H.ClassName "ft-title") ] [ HH.text "Files" ]
            , HH.button [ HP.class_ (H.ClassName "ft-close"), HE.onClick \_ -> ClickClose ]
                [ Icon.iconSm "x" ]
            ]
        , HH.div [ HP.class_ (H.ClassName "ft-body") ]
            (renderNodes state "" 0)
        ]

renderNodes :: forall m. State -> String -> Int -> Array (H.ComponentHTML Action () m)
renderNodes state parentPath depth =
  case Map.lookup parentPath state.nodes of
    Nothing -> if Set.member parentPath state.loading
      then [ HH.div [ HP.class_ (H.ClassName "ft-loading"), HP.style ("padding-left:" <> show (12 + depth * 16) <> "px") ] [ HH.text "..." ] ]
      else []
    Just nodes -> Array.concatMap (renderNode state depth) nodes

renderNode :: forall m. State -> Int -> FileNode -> Array (H.ComponentHTML Action () m)
renderNode state depth node =
  let isDir = node.nodeType == "directory"
      isExpanded = Set.member node.path state.expanded
      ext = fileExt node.name
      pad = show (12 + depth * 16) <> "px"
  in [ HH.div
        [ HP.class_ (H.ClassName "ft-node")
        , HP.style ("padding-left:" <> pad)
        , if isDir then HE.onClick \_ -> ToggleDir node.path else HE.onClick \_ -> ToggleDir ""
        ]
        (if isDir
          then
            [ HH.span [ HP.class_ (H.ClassName "ft-chevron") ]
                [ HH.text (if isExpanded then "▾" else "▸") ]
            , HH.span [ HP.class_ (H.ClassName "ft-icon ft-dir") ] []
            , HH.span [ HP.class_ (H.ClassName "ft-name ft-name-dir") ] [ HH.text node.name ]
            ]
          else
            [ HH.span [ HP.classes [ H.ClassName "ft-icon", H.ClassName ("ft-ext-" <> ext) ] ] []
            , HH.span [ HP.class_ (H.ClassName "ft-name") ] [ HH.text node.name ]
            ])
     ] <> if isDir && isExpanded then renderNodes state node.path (depth + 1) else []

fileExt :: String -> String
fileExt name =
  let parts = String.split (String.Pattern ".") name
  in if Array.length parts > 1 then fromMaybe "" (Array.last parts) else ""

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> do
    H.modify_ _ { open = input.open, config = input.config }
    if input.open then do
      state <- H.get
      if Map.isEmpty state.nodes then handleAction Load else pure unit
    else pure unit
  Load -> do
    H.modify_ \s -> s { loading = Set.insert "" s.loading }
    state <- H.get
    result <- liftAff $ Client.listFiles state.config ""
    case result of
      Left _ -> H.modify_ \s -> s { loading = Set.delete "" s.loading }
      Right json -> H.modify_ \s -> s
        { nodes = Map.insert "" (parseNodes json) s.nodes
        , loading = Set.delete "" s.loading
        }
  ToggleDir path -> do
    if path == "" then pure unit
    else do
      state <- H.get
      if Set.member path state.expanded
        then H.modify_ \s -> s { expanded = Set.delete path s.expanded }
        else do
          H.modify_ \s -> s { expanded = Set.insert path s.expanded, loading = Set.insert path s.loading }
          result <- liftAff $ Client.listFiles state.config path
          case result of
            Left _ -> H.modify_ \s -> s { loading = Set.delete path s.loading }
            Right json -> H.modify_ \s -> s
              { nodes = Map.insert path (parseNodes json) s.nodes
              , loading = Set.delete path s.loading
              }
  ClickClose -> H.raise Close

parseNodes :: Json -> Array FileNode
parseNodes json = case toArray json of
  Nothing -> []
  Just items -> Array.mapMaybe parseNode items

parseNode :: Json -> Maybe FileNode
parseNode json = case toObject json of
  Nothing -> Nothing
  Just obj -> do
    name <- getString "name" obj
    path <- getString "path" obj
    nodeType <- getString "type" obj
    Just { name, path, nodeType }

getString :: String -> Object.Object Json -> Maybe String
getString key obj = case Object.lookup key obj of
  Just j -> case decodeString j of
    Right s -> Just s
    Left _ -> Nothing
  Nothing -> Nothing
