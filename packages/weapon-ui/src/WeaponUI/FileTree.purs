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
import Data.String.Common (toLower)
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
  , showHeader :: Boolean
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
  , showHeader :: Boolean
  , nodes :: Map.Map String (Array FileNode)
  , expanded :: Set.Set String
  , loading :: Set.Set String
  }

component :: forall q m. MonadAff m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { open: input.open
      , config: input.config
      , showHeader: input.showHeader
      , nodes: Map.empty
      , expanded: Set.empty
      , loading: Set.empty
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      , initialize = Just Load
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state
  | not state.open = HH.text ""
  | otherwise =
      HH.div [ HP.class_ (H.ClassName "filetree") ]
        (if state.showHeader
          then [ HH.div [ HP.class_ (H.ClassName "ft-header") ]
                   [ HH.span [ HP.class_ (H.ClassName "ft-title") ] [ HH.text "Files" ]
                   , HH.button [ HP.class_ (H.ClassName "ft-close"), HE.onClick \_ -> ClickClose ]
                       [ Icon.iconSm "x" ]
                   ]
               , HH.div [ HP.class_ (H.ClassName "ft-body") ]
                   (renderNodes state "" 0)
               ]
          else [ HH.div [ HP.class_ (H.ClassName "ft-body") ]
                   (renderNodes state "" 0)
               ])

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
      pad = show (12 + depth * 16) <> "px"
  in [ HH.div
        [ HP.class_ (H.ClassName "ft-node")
        , HP.style ("padding-left:" <> pad)
        , if isDir then HE.onClick \_ -> ToggleDir node.path else HE.onClick \_ -> ToggleDir ""
        ]
        (if isDir
          then
            [ HH.span [ HP.class_ (H.ClassName "ft-chevron") ]
                [ Icon.iconSm (if isExpanded then "chevron-down" else "chevron-right") ]
            , HH.span [ HP.class_ (H.ClassName "ft-name ft-name-dir") ] [ HH.text node.name ]
            ]
          else
            [ HH.span [ HP.class_ (H.ClassName "ft-icon-wrap") ] [ Icon.fileIcon (fileIconName node.name) ]
            , HH.span [ HP.class_ (H.ClassName "ft-name") ] [ HH.text node.name ]
            ])
     ] <> if isDir && isExpanded then renderNodes state node.path (depth + 1) else []

fileExt :: String -> String
fileExt name =
  let parts = String.split (String.Pattern ".") name
  in if Array.length parts > 1 then fromMaybe "" (Array.last parts) else ""

fileIconName :: String -> String
fileIconName name =
  let lower = toLower name
  in case filenameIcon lower of
    Just ic -> ic
    Nothing -> extIcon (fileExt lower)

filenameIcon :: String -> Maybe String
filenameIcon = case _ of
  "package.json"       -> Just "npm"
  "package-lock.json"  -> Just "npm"
  "tsconfig.json"      -> Just "tsconfig"
  "tsconfig.base.json" -> Just "tsconfig"
  ".eslintrc"          -> Just "eslint"
  ".eslintrc.js"       -> Just "eslint"
  ".eslintrc.json"     -> Just "eslint"
  ".eslintrc.cjs"      -> Just "eslint"
  "eslint.config.js"   -> Just "eslint"
  "eslint.config.mjs"  -> Just "eslint"
  "eslint.config.ts"   -> Just "eslint"
  ".prettierrc"        -> Just "config"
  ".prettierrc.json"   -> Just "config"
  ".prettierrc.js"     -> Just "config"
  ".prettierignore"    -> Just "npm_ignored"
  ".gitignore"         -> Just "git_ignore"
  ".gitattributes"     -> Just "git"
  ".gitmodules"        -> Just "git"
  ".editorconfig"      -> Just "editorconfig"
  "dockerfile"         -> Just "docker"
  "docker-compose.yml" -> Just "docker"
  "docker-compose.yaml" -> Just "docker"
  ".dockerignore"      -> Just "docker"
  "makefile"           -> Just "makefile"
  "license"            -> Just "license"
  "license.md"         -> Just "license"
  "license.txt"        -> Just "license"
  "licence"            -> Just "license"
  "licence.md"         -> Just "license"
  "readme.md"          -> Just "markdown"
  "readme"             -> Just "default"
  "readme.txt"         -> Just "default"
  "changelog.md"       -> Just "markdown"
  "contributing.md"    -> Just "markdown"
  "vite.config.ts"     -> Just "vite"
  "vite.config.js"     -> Just "vite"
  "webpack.config.js"  -> Just "webpack"
  "webpack.config.ts"  -> Just "webpack"
  "rollup.config.js"   -> Just "rollup"
  "rollup.config.ts"   -> Just "rollup"
  "babel.config.js"    -> Just "babel"
  "babel.config.json"  -> Just "babel"
  ".babelrc"           -> Just "babel"
  ".babelrc.json"      -> Just "babel"
  "yarn.lock"          -> Just "yarn"
  ".yarnrc"            -> Just "yarn"
  ".yarnrc.yml"        -> Just "yarn"
  ".npmrc"             -> Just "npm"
  ".npmignore"         -> Just "npm_ignored"
  ".env"               -> Just "settings"
  ".env.local"         -> Just "settings"
  ".env.development"   -> Just "settings"
  ".env.production"    -> Just "settings"
  ".env.example"       -> Just "settings"
  "todo"               -> Just "todo"
  "todo.md"            -> Just "todo"
  "todo.txt"           -> Just "todo"
  ".stylelintrc"       -> Just "stylelint"
  ".stylelintrc.json"  -> Just "stylelint"
  "stylelint.config.js" -> Just "stylelint"
  _                    -> Nothing

extIcon :: String -> String
extIcon = case _ of
  "ts"       -> "typescript"
  "tsx"      -> "react"
  "js"       -> "javascript"
  "jsx"      -> "react"
  "mjs"      -> "javascript"
  "cjs"      -> "javascript"
  "css"      -> "css"
  "scss"     -> "sass"
  "sass"     -> "sass"
  "less"     -> "less"
  "styl"     -> "stylus"
  "json"     -> "json"
  "jsonc"    -> "json"
  "yaml"     -> "yml"
  "yml"      -> "yml"
  "toml"     -> "config"
  "md"       -> "markdown"
  "mdx"      -> "markdown"
  "txt"      -> "default"
  "html"     -> "html"
  "htm"      -> "html"
  "xml"      -> "xml"
  "svg"      -> "svg"
  "png"      -> "image"
  "jpg"      -> "image"
  "jpeg"     -> "image"
  "gif"      -> "image"
  "webp"     -> "image"
  "ico"      -> "image"
  "bmp"      -> "image"
  "rs"       -> "rust"
  "go"       -> "go"
  "py"       -> "python"
  "pyw"      -> "python"
  "rb"       -> "ruby"
  "sh"       -> "shell"
  "bash"     -> "shell"
  "zsh"      -> "shell"
  "fish"     -> "shell"
  "ps1"      -> "powershell"
  "bat"      -> "shell"
  "cmd"      -> "shell"
  "c"        -> "c"
  "h"        -> "c"
  "cpp"      -> "cpp"
  "cc"       -> "cpp"
  "cxx"      -> "cpp"
  "hpp"      -> "cpp"
  "hh"       -> "cpp"
  "cs"       -> "c-sharp"
  "java"     -> "java"
  "kt"       -> "kotlin"
  "kts"      -> "kotlin"
  "swift"    -> "swift"
  "dart"     -> "dart"
  "ex"       -> "elixir"
  "exs"      -> "elixir"
  "erl"      -> "erlang"
  "hs"       -> "haskell"
  "lhs"      -> "haskell"
  "purs"     -> "purescript"
  "ml"       -> "ocaml"
  "mli"      -> "ocaml"
  "fs"       -> "f-sharp"
  "fsx"      -> "f-sharp"
  "elm"      -> "elm"
  "clj"      -> "clojure"
  "cljs"     -> "clojure"
  "cljc"     -> "clojure"
  "lua"      -> "lua"
  "pl"       -> "perl"
  "pm"       -> "perl"
  "php"      -> "php"
  "r"        -> "R"
  "scala"    -> "scala"
  "zig"      -> "zig"
  "sql"      -> "db"
  "graphql"  -> "graphql"
  "gql"      -> "graphql"
  "proto"    -> "config"
  "tf"       -> "terraform"
  "hcl"      -> "terraform"
  "nix"      -> "config"
  "vue"      -> "vue"
  "svelte"   -> "svelte"
  "prisma"   -> "prisma"
  "wasm"     -> "wasm"
  "pdf"      -> "pdf"
  "zip"      -> "zip"
  "tar"      -> "zip"
  "gz"       -> "zip"
  "rar"      -> "zip"
  "7z"       -> "zip"
  "mp4"      -> "video"
  "webm"     -> "video"
  "mkv"      -> "video"
  "avi"      -> "video"
  "mov"      -> "video"
  "mp3"      -> "audio"
  "wav"      -> "audio"
  "ogg"      -> "audio"
  "flac"     -> "audio"
  "ttf"      -> "font"
  "otf"      -> "font"
  "woff"     -> "font"
  "woff2"    -> "font"
  "eot"      -> "font"
  "lock"     -> "lock"
  "env"      -> "settings"
  "log"      -> "default"
  "cfg"      -> "config"
  "ini"      -> "config"
  "conf"     -> "config"
  "csv"      -> "csv"
  "doc"      -> "word"
  "docx"     -> "word"
  "jl"       -> "julia"
  "nim"      -> "nim"
  _          -> "default"

folderIcon :: String -> Boolean -> String
folderIcon name _ =
  let lower = toLower name
  in case lower of
    ".git"    -> "git_folder"
    ".github" -> "github"
    _         -> "folder"

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> do
    H.modify_ _ { open = input.open, config = input.config, showHeader = input.showHeader }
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
