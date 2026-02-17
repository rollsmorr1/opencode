module WeaponUI.Part (render, renderWithId, toolSubtitle, stateClass) where

import Prelude

import Data.Array as Array
import Data.Argonaut (Json, stringify)
import Data.Argonaut.Core (toObject)
import Data.Maybe (Maybe(..))
import Data.String as String
import Foreign.Object as Object
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H
import Weapon.Types (Part(..), ToolState(..))
import WeaponUI.Markdown (renderMarkdown, renderStreamingMarkdown)

render :: forall w i. Part -> HH.HTML w i
render = renderWithId ""

renderWithId :: forall w i. String -> Part -> HH.HTML w i
renderWithId partId = case _ of
  TextPart r ->
    HH.div [ HP.class_ (H.ClassName "part-text") ]
      [ if partId == "" then renderMarkdown r.text else renderStreamingMarkdown partId r.text ]

  ToolPart r -> renderTool r

  ReasoningPart r ->
    HH.div [ HP.class_ (H.ClassName "part-reasoning") ]
      [ HH.text r.text ]

  FilePart r ->
    HH.div [ HP.class_ (H.ClassName "part-file") ]
      [ HH.div [ HP.class_ (H.ClassName "file-header") ]
          [ HH.span [ HP.class_ (H.ClassName "file-path") ] [ HH.text r.path ] ]
      , case r.content of
          Just c | c /= "" -> HH.pre [ HP.class_ (H.ClassName "file-code") ]
            [ HH.code_ [ HH.text c ] ]
          _ -> HH.text ""
      ]

  PatchPart r ->
    if Array.null r.files then HH.text ""
    else HH.div [ HP.class_ (H.ClassName "tool-diff") ]
      [ HH.div [ HP.class_ (H.ClassName "tool-diff-header") ]
          [ HH.span [ HP.class_ (H.ClassName "tool-dot-sm completed") ] []
          , HH.span [ HP.class_ (H.ClassName "tool-diff-path") ]
              [ HH.text (String.joinWith ", " (map lastSegment r.files)) ]
          , HH.span [ HP.class_ (H.ClassName "tool-diff-status") ] [ HH.text "edited" ]
          ]
      ]

  AgentPart r ->
    case r.agent of
      Just a -> HH.div [ HP.class_ (H.ClassName "tool-line") ]
        [ HH.span [ HP.class_ (H.ClassName "tool-dot completed") ] []
        , HH.span [ HP.class_ (H.ClassName "tool-label") ] [ HH.text "agent" ]
        , HH.span [ HP.class_ (H.ClassName "tool-detail") ] [ HH.text a ]
        ]
      Nothing -> HH.text ""

  ImagePart r ->
    HH.div [ HP.class_ (H.ClassName "part-image") ]
      [ HH.img [ HP.src r.image, HP.alt "Image", HP.class_ (H.ClassName "message-image") ] ]

  StepStartPart _ -> HH.text ""
  StepFinishPart _ -> HH.text ""
  SnapshotPart _ -> HH.text ""
  UnknownPart _ -> HH.text ""

-- Tool-specific rendering
renderTool :: forall w i. { id :: String, tool :: String, state :: ToolState, input :: Json, output :: Maybe Json } -> HH.HTML w i
renderTool r = case r.tool of
  "read" -> renderBadge r
  "glob" -> renderBadge r
  "list" -> renderBadge r
  "edit" -> renderDiff r
  "multiedit" -> renderDiff r
  "write" -> renderWrite r
  "bash" -> renderTerminal r
  "grep" -> renderSearch r
  "find" -> renderSearch r
  "codesearch" -> renderSearch r
  _ -> renderDefault r

-- File badge pill for read/glob/list
renderBadge :: forall w i. { id :: String, tool :: String, state :: ToolState, input :: Json, output :: Maybe Json } -> HH.HTML w i
renderBadge r =
  let label = case r.tool of
        "read" -> lastSegment (str "filePath" r.input)
        "glob" -> str "pattern" r.input
        "list" -> lastSegment (str "path" r.input)
        _ -> str "path" r.input
  in HH.span [ HP.class_ (H.ClassName "tool-badge") ]
    [ HH.span [ HP.classes [ H.ClassName "tool-dot-sm", H.ClassName (stateClass r.state) ] ] []
    , HH.text (if label == "" then r.tool else label)
    ]

-- Code diff block for edit/multiedit
renderDiff :: forall w i. { id :: String, tool :: String, state :: ToolState, input :: Json, output :: Maybe Json } -> HH.HTML w i
renderDiff r =
  let path = str "filePath" r.input
      old = str "oldString" r.input
      new = str "newString" r.input
      isOpen = r.state == Running || r.state == Pending
  in HH.details
      ([ HP.class_ (H.ClassName "tool-diff") ] <> if isOpen then [ HP.attr (H.AttrName "open") "" ] else [])
      [ HH.summary [ HP.class_ (H.ClassName "tool-diff-header") ]
          [ HH.span [ HP.classes [ H.ClassName "tool-dot-sm", H.ClassName (stateClass r.state) ] ] []
          , HH.span [ HP.class_ (H.ClassName "tool-diff-path") ] [ HH.text (lastSegment path) ]
          , HH.span [ HP.class_ (H.ClassName "tool-diff-status") ] [ HH.text (stateLabel r.state) ]
          ]
      , HH.div [ HP.class_ (H.ClassName "tool-diff-body") ]
          (if old /= ""
            then
              [ HH.div [ HP.class_ (H.ClassName "diff-removed") ] [ HH.text old ]
              , HH.div [ HP.class_ (H.ClassName "diff-added") ] [ HH.text new ]
              ]
            else
              [ HH.div [ HP.class_ (H.ClassName "diff-added") ] [ HH.text new ] ]
          )
      ]

-- Write file block
renderWrite :: forall w i. { id :: String, tool :: String, state :: ToolState, input :: Json, output :: Maybe Json } -> HH.HTML w i
renderWrite r =
  let path = str "filePath" r.input
      content = str "content" r.input
  in HH.details [ HP.class_ (H.ClassName "tool-diff") ]
      [ HH.summary [ HP.class_ (H.ClassName "tool-diff-header") ]
          [ HH.span [ HP.classes [ H.ClassName "tool-dot-sm", H.ClassName (stateClass r.state) ] ] []
          , HH.span [ HP.class_ (H.ClassName "tool-diff-path") ] [ HH.text (lastSegment path) ]
          , HH.span [ HP.class_ (H.ClassName "tool-diff-label") ] [ HH.text "created" ]
          , HH.span [ HP.class_ (H.ClassName "tool-diff-status") ] [ HH.text (stateLabel r.state) ]
          ]
      , if content /= ""
          then HH.div [ HP.class_ (H.ClassName "tool-diff-body") ]
            [ HH.div [ HP.class_ (H.ClassName "diff-added") ] [ HH.text (String.take 500 content <> if String.length content > 500 then "\n..." else "") ] ]
          else HH.text ""
      ]

-- Terminal block for bash
renderTerminal :: forall w i. { id :: String, tool :: String, state :: ToolState, input :: Json, output :: Maybe Json } -> HH.HTML w i
renderTerminal r =
  let cmd = str "command" r.input
      out = case r.output of
        Just o -> jsonStr o
        Nothing -> ""
  in HH.details [ HP.class_ (H.ClassName "tool-terminal") ]
      [ HH.summary [ HP.class_ (H.ClassName "tool-terminal-header") ]
          [ HH.span [ HP.class_ (H.ClassName "tool-terminal-prompt") ] [ HH.text "$ " ]
          , HH.span [ HP.class_ (H.ClassName "tool-terminal-cmd") ] [ HH.text (String.take 100 cmd) ]
          , HH.span [ HP.classes [ H.ClassName "tool-terminal-status", H.ClassName (stateClass r.state) ] ]
              [ HH.text (terminalStatus r.state) ]
          ]
      , if out /= ""
          then HH.pre [ HP.class_ (H.ClassName "tool-terminal-output") ]
            [ HH.code_ [ HH.text (String.take 2000 out) ] ]
          else HH.text ""
      ]

-- Search result for grep/find
renderSearch :: forall w i. { id :: String, tool :: String, state :: ToolState, input :: Json, output :: Maybe Json } -> HH.HTML w i
renderSearch r =
  HH.div [ HP.class_ (H.ClassName "tool-line") ]
    [ HH.span [ HP.classes [ H.ClassName "tool-dot", H.ClassName (stateClass r.state) ] ] []
    , HH.span [ HP.class_ (H.ClassName "tool-label") ] [ HH.text r.tool ]
    , HH.span [ HP.class_ (H.ClassName "tool-detail") ] [ HH.text (toolSubtitle r.tool r.input) ]
    ]

-- Default one-liner for unknown tools
renderDefault :: forall w i. { id :: String, tool :: String, state :: ToolState, input :: Json, output :: Maybe Json } -> HH.HTML w i
renderDefault r =
  HH.div [ HP.class_ (H.ClassName "tool-line") ]
    [ HH.span [ HP.classes [ H.ClassName "tool-dot", H.ClassName (stateClass r.state) ] ] []
    , HH.span [ HP.class_ (H.ClassName "tool-label") ] [ HH.text r.tool ]
    , HH.span [ HP.class_ (H.ClassName "tool-detail") ] [ HH.text (toolSubtitle r.tool r.input) ]
    ]

-- Helpers
str :: String -> Json -> String
str key input = case toObject input of
  Nothing -> ""
  Just obj -> case Object.lookup key obj of
    Just v -> case stringify v of
      s | String.take 1 s == "\"" -> String.drop 1 (String.take (String.length s - 1) s)
      s -> s
    Nothing -> ""

jsonStr :: Json -> String
jsonStr j =
  let s = stringify j
  in if String.take 1 s == "\"" then String.drop 1 (String.take (String.length s - 1) s) else s

lastSegment :: String -> String
lastSegment s = go s
  where
  go remaining = case String.indexOf (String.Pattern "/") remaining of
    Just i -> go (String.drop (i + 1) remaining)
    Nothing -> remaining

toolSubtitle :: String -> Json -> String
toolSubtitle tool input = case tool of
  "read" -> str "filePath" input
  "edit" -> str "filePath" input
  "write" -> str "filePath" input
  "bash" -> String.take 80 (str "command" input)
  "grep" -> str "pattern" input
  "glob" -> str "glob" input
  "webfetch" -> str "url" input
  "find" -> str "pattern" input
  "list" -> str "path" input
  "todowrite" -> "updating plan"
  "task" -> str "description" input
  _ -> ""

stateClass :: ToolState -> String
stateClass = case _ of
  Pending -> "pending"
  Running -> "running"
  Completed -> "completed"
  Error -> "error"

stateLabel :: ToolState -> String
stateLabel = case _ of
  Pending -> "pending"
  Running -> "running"
  Completed -> "done"
  Error -> "error"

terminalStatus :: ToolState -> String
terminalStatus = case _ of
  Pending -> "..."
  Running -> "Running"
  Completed -> "Success"
  Error -> "Failed"
