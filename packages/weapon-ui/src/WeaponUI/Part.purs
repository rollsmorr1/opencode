module WeaponUI.Part (render, renderWithId, renderWithContext, toolSubtitle, stateClass, RenderContext, MessageWithParts, PartEntry) where

import Prelude

import Data.Array as Array
import Data.Argonaut (Json, JsonDecodeError, decodeJson, stringify)
import Data.Argonaut.Core (toObject)
import Data.Argonaut.Decode.Decoders (decodeNumber, decodeString)
import Data.Either (Either(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number.Format (fixed, toStringWith)
import Data.String as String
import Foreign.Object as Object
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H
import Weapon.Types (Message, MessageId, Part(..), SessionId(..), ToolState(..))
import WeaponUI.Diff as Diff
import WeaponUI.Icon as Icon
import WeaponUI.Markdown (renderMarkdown, renderStreamingMarkdown)

chevron :: forall w i. HH.HTML w i
chevron = HH.span [ HP.class_ (H.ClassName "expand-chevron") ] [ Icon.iconSm "chevron-right" ]

hidden :: forall w i. HH.HTML w i
hidden = HH.span [ HP.class_ (H.ClassName "sr-only") ] []

isLoading :: ToolState -> Boolean
isLoading Pending = true
isLoading Running = true
isLoading _ = false

loadingBar :: forall w i. HH.HTML w i
loadingBar = HH.div [ HP.class_ (H.ClassName "tool-loading-bar") ]
  [ HH.div [ HP.class_ (H.ClassName "tool-loading-bar-fill") ] [] ]

type ToolRecord =
  { id :: String
  , tool :: String
  , state :: ToolState
  , input :: Json
  , output :: Maybe Json
  , metadata :: Maybe Json
  , time :: Maybe Json
  }

type PartEntry = { id :: String, part :: Part }

type MessageWithParts =
  { info :: Message
  , parts :: Array PartEntry
  }

type RenderContext =
  { allMessages :: Map.Map MessageId MessageWithParts
  , sessionIndex :: Map.Map SessionId (Array MessageId)
  , sessionStatus :: Map.Map SessionId String
  }

render :: forall w i. Part -> HH.HTML w i
render = renderWithId ""

renderWithId :: forall w i. String -> Part -> HH.HTML w i
renderWithId = renderWithContext { allMessages: Map.empty, sessionIndex: Map.empty, sessionStatus: Map.empty }

renderWithContext :: forall w i. RenderContext -> String -> Part -> HH.HTML w i
renderWithContext ctx partId = case _ of
  TextPart r ->
    HH.div [ HP.class_ (H.ClassName "part-text") ]
      [ if partId == "" then renderMarkdown r.text else renderStreamingMarkdown partId r.text ]

  ToolPart r -> renderTool ctx r

  ReasoningPart r ->
    HH.div [ HP.class_ (H.ClassName "part-reasoning") ]
      [ HH.text r.text ]

  FilePart r ->
    let content = case r.content of
          Just c | c /= "" -> c
          _ -> ""
        lines = if content == "" then 0
                else Array.length (String.split (String.Pattern "\n") content)
        ext = fileExt r.path
        lang = extToLang ext
    in HH.details
        ([ HP.class_ (H.ClassName "part-file") ] <> if lines <= 30 && content /= "" then [ HP.attr (H.AttrName "open") "" ] else [])
        [ HH.summary [ HP.class_ (H.ClassName "file-header") ]
            [ chevron
            , HH.span [ HP.class_ (H.ClassName "file-path") ] [ HH.text r.path ]
            , if ext /= ""
                then HH.span [ HP.class_ (H.ClassName "file-ext") ] [ HH.text ext ]
                else HH.text ""
            , if lines > 0
                then HH.span [ HP.class_ (H.ClassName "file-lines") ] [ HH.text (show lines <> " lines") ]
                else HH.text ""
            ]
        , if content /= ""
            then HH.pre [ HP.class_ (H.ClassName "file-code") ]
              [ HH.code [ HP.class_ (H.ClassName ("language-" <> lang)) ] [ HH.text content ] ]
            else HH.text ""
        ]

  PatchPart r ->
    if Array.null r.files then hidden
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
      Nothing -> hidden

  CompactionPart _ ->
    HH.div [ HP.class_ (H.ClassName "compaction-divider") ]
      [ HH.hr [ HP.class_ (H.ClassName "compaction-line") ]
      , HH.span [ HP.class_ (H.ClassName "compaction-label") ] [ HH.text "session compacted" ]
      , HH.hr [ HP.class_ (H.ClassName "compaction-line") ]
      ]

  RetryPart r ->
    HH.div [ HP.class_ (H.ClassName "tool-retry") ]
      [ HH.span [ HP.class_ (H.ClassName "tool-retry-icon") ] [ HH.text "⟳" ]
      , HH.text ("Retrying" <> if r.attempt > 1 then " (attempt " <> show r.attempt <> ")" else "")
      ]

  SubtaskPart r ->
    HH.div [ HP.class_ (H.ClassName "tool-subtask") ]
      [ HH.div [ HP.class_ (H.ClassName "tool-subtask-header") ]
          [ HH.span [ HP.class_ (H.ClassName "tool-dot-sm running") ] []
          , HH.span [ HP.class_ (H.ClassName "tool-subtask-agent") ] [ HH.text r.agent ]
          , if r.description /= ""
              then HH.span [ HP.class_ (H.ClassName "tool-subtask-desc") ] [ HH.text r.description ]
              else HH.text ""
          ]
      ]

  ImagePart r ->
    HH.div [ HP.class_ (H.ClassName "part-image") ]
      [ HH.img
          [ HP.src r.image
          , HP.alt "Image"
          , HP.class_ (H.ClassName "image-preview")
          , HP.attr (H.AttrName "onclick") "this.parentElement.classList.add('expanded')"
          ]
      , HH.div
          [ HP.class_ (H.ClassName "image-overlay")
          , HP.attr (H.AttrName "onclick") "this.parentElement.classList.remove('expanded')"
          ]
          [ HH.img
              [ HP.src r.image
              , HP.alt "Image"
              , HP.class_ (H.ClassName "image-full")
              , HP.attr (H.AttrName "onclick") "event.stopPropagation()"
              ]
          ]
      ]

  StepStartPart _ -> hidden
  StepFinishPart _ -> hidden
  SnapshotPart _ -> hidden
  UnknownPart _ -> hidden

-- Tool-specific rendering
renderTool :: forall w i. RenderContext -> ToolRecord -> HH.HTML w i
renderTool ctx r = case r.tool of
  "read" -> renderRead r
  "glob" -> renderBadge r
  "list" -> renderBadge r
  "edit" -> renderDiff r
  "multiedit" -> renderDiff r
  "write" -> renderWrite r
  "bash" -> renderTerminal r
  "todowrite" -> renderTodos r
  "todoread" -> renderTodos r
  "grep" -> renderSearch r
  "find" -> renderSearch r
  "codesearch" -> renderSearch r
  "task" -> renderTask ctx r
  "question" -> renderQuestion r
  _ -> renderDefault r

-- File badge pill for read/glob/list
renderBadge :: forall w i. ToolRecord -> HH.HTML w i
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

renderRead :: forall w i. ToolRecord -> HH.HTML w i
renderRead r =
  let path = str "filePath" r.input
      label = lastSegment path
      raw = case r.output of
        Just o -> jsonStr o
        Nothing -> ""
      content = extractReadContent raw
      lines = if content == "" then 0
              else Array.length (String.split (String.Pattern "\n") content)
      lineInfo = if lines == 0 then "" else show lines <> " lines"
  in HH.details [ HP.class_ (H.ClassName "tool-read") ]
      [ HH.summary [ HP.class_ (H.ClassName "tool-read-summary") ]
          [ chevron
          , HH.span [ HP.class_ (H.ClassName "tool-read-icon") ] [ Icon.iconSm "eye" ]
          , HH.span [ HP.class_ (H.ClassName "tool-read-path"), HP.attr (H.AttrName "data-tool-stream") (r.id <> ":path") ]
              [ HH.text (if label /= "" then label else if isLoading r.state then "..." else "") ]
          , if lineInfo /= ""
              then HH.span [ HP.class_ (H.ClassName "tool-read-lines") ] [ HH.text lineInfo ]
              else HH.text ""
          ]
      , if content /= ""
          then HH.pre [ HP.class_ (H.ClassName "tool-read-content") ]
            [ HH.code_ [ HH.text content ] ]
        else if isLoading r.state then loadingBar
        else HH.text ""
      ]

extractReadContent :: String -> String
extractReadContent raw =
  case String.indexOf (String.Pattern "<content>") raw of
    Just i ->
      let after = String.drop (i + 9) raw
          body = case String.indexOf (String.Pattern "</content>") after of
            Just j -> String.take j after
            Nothing -> after
      in stripLineNumbers body
    Nothing ->
      case String.indexOf (String.Pattern "<entries>") raw of
        Just i ->
          let after = String.drop (i + 9) raw
          in case String.indexOf (String.Pattern "</entries>") after of
            Just j -> String.take j after
            Nothing -> after
        Nothing -> raw

stripLineNumbers :: String -> String
stripLineNumbers text =
  let lines = String.split (String.Pattern "\n") text
  in String.joinWith "\n" (map stripNum lines)
  where
  stripNum line = case String.indexOf (String.Pattern ": ") line of
    Just i | i <= 6 ->
      let prefix = String.take i line
      in if allDigits prefix then String.drop (i + 2) line else line
    _ -> line
  allDigits s = s /= "" && not (Array.any (\c -> c < "0" || c > "9")
    (map String.singleton (String.toCodePointArray s)))


renderDiff :: forall w i. ToolRecord -> HH.HTML w i
renderDiff r =
  let path = str "filePath" r.input
      old = str "oldString" r.input
      new = str "newString" r.input
      hasDiff = old /= "" || new /= ""
      entries = Diff.diffArrays (String.split (String.Pattern "\n") old) (String.split (String.Pattern "\n") new)
  in HH.details
      [ HP.class_ (H.ClassName "tool-diff"), HP.attr (H.AttrName "open") "" ]
      [ HH.summary [ HP.class_ (H.ClassName "tool-diff-header") ]
          [ chevron
          , HH.span [ HP.classes [ H.ClassName "tool-dot-sm", H.ClassName (stateClass r.state) ] ] []
          , HH.span [ HP.class_ (H.ClassName "tool-diff-path"), HP.attr (H.AttrName "data-tool-stream") (r.id <> ":path") ]
              [ HH.text (if path /= "" then path else if isLoading r.state then "..." else "") ]
          , HH.span [ HP.class_ (H.ClassName "tool-diff-status") ] [ HH.text (stateLabel r.state) ]
          ]
      , if hasDiff then HH.div [ HP.class_ (H.ClassName "tool-diff-body") ]
          (map renderDiffEntry entries)
        else if isLoading r.state then loadingBar
        else HH.text ""
      ]

renderDiffEntry :: forall w i. Diff.DiffEntry -> HH.HTML w i
renderDiffEntry entry =
  HH.div [ HP.class_ (H.ClassName ("diff-line diff-line-" <> entry.tag)) ]
    [ HH.span [ HP.class_ (H.ClassName "diff-sign") ]
        [ HH.text (case entry.tag of
            "removed" -> "-"
            "added" -> "+"
            _ -> " ")
        ]
    , HH.span [ HP.class_ (H.ClassName "diff-text") ]
        [ HH.text (if entry.text == "" then " " else entry.text) ]
    ]

renderWrite :: forall w i. ToolRecord -> HH.HTML w i
renderWrite r =
  let path = str "filePath" r.input
      content = str "content" r.input
  in HH.details [ HP.class_ (H.ClassName "tool-diff") ]
      [ HH.summary [ HP.class_ (H.ClassName "tool-diff-header") ]
          [ chevron
          , HH.span [ HP.classes [ H.ClassName "tool-dot-sm", H.ClassName (stateClass r.state) ] ] []
          , HH.span [ HP.class_ (H.ClassName "tool-diff-path"), HP.attr (H.AttrName "data-tool-stream") (r.id <> ":path") ]
              [ HH.text (if path /= "" then lastSegment path else if isLoading r.state then "..." else "") ]
          , HH.span [ HP.class_ (H.ClassName "tool-diff-label") ] [ HH.text "created" ]
          , HH.span [ HP.class_ (H.ClassName "tool-diff-status") ] [ HH.text (stateLabel r.state) ]
          ]
      , if content /= ""
          then HH.div [ HP.class_ (H.ClassName "tool-diff-body") ]
            [ HH.div [ HP.class_ (H.ClassName "diff-line diff-line-added") ]
                [ HH.span [ HP.class_ (H.ClassName "diff-sign") ] [ HH.text "+" ]
                , HH.span [ HP.class_ (H.ClassName "diff-text") ]
                    [ HH.text (String.take 500 content <> if String.length content > 500 then "\n..." else "") ]
                ]
            ]
        else if isLoading r.state then loadingBar
        else HH.text ""
      ]

renderTerminal :: forall w i. ToolRecord -> HH.HTML w i
renderTerminal r =
  let cmd = str "command" r.input
      desc = str "description" r.input
      out = case r.output of
        Just o -> jsonStr o
        Nothing -> ""
      exit = metaStr "exit" r.metadata
      duration = formatDuration r.time
      status = case r.state of
        Completed | exit /= "" && exit /= "0" -> "Exit " <> exit
        _ -> terminalStatus r.state
      label = if desc /= "" && desc /= cmd then desc else cmd
  in HH.details
      [ HP.class_ (H.ClassName "tool-terminal"), HP.attr (H.AttrName "open") "" ]
      [ HH.summary [ HP.class_ (H.ClassName "tool-terminal-header") ]
          [ chevron
          , HH.span [ HP.class_ (H.ClassName "tool-terminal-prompt") ] [ HH.text "$ " ]
          , HH.span [ HP.class_ (H.ClassName "tool-terminal-cmd"), HP.attr (H.AttrName "data-tool-stream") (r.id <> ":cmd") ]
              [ HH.text (if label /= "" then label else if isLoading r.state then "..." else "") ]
          , if duration /= ""
              then HH.span [ HP.class_ (H.ClassName "tool-terminal-duration") ] [ HH.text duration ]
              else HH.text ""
          , HH.span [ HP.classes [ H.ClassName "tool-terminal-status", H.ClassName (stateClass r.state) ] ]
              [ HH.text status ]
          ]
      , if desc /= "" && desc /= cmd && cmd /= ""
          then HH.div [ HP.class_ (H.ClassName "tool-terminal-cmd-full") ]
            [ HH.code_ [ HH.text cmd ] ]
          else HH.text ""
      , if out /= ""
          then HH.pre [ HP.class_ (H.ClassName "tool-terminal-output") ]
            [ HH.code_ [ HH.text out ] ]
        else if r.state == Running then loadingBar
        else HH.text ""
      ]

-- Todo checklist for todowrite/todoread
renderTodos :: forall w i. ToolRecord -> HH.HTML w i
renderTodos r =
  let items = parseTodos r.metadata
      done = Array.length (Array.filter (\t -> t.status == "completed") items)
      total = Array.length items
  in if Array.null items then renderDefault r
     else HH.div [ HP.class_ (H.ClassName "tool-todos") ]
       [ HH.div [ HP.class_ (H.ClassName "tool-todos-header") ]
           [ HH.span [ HP.class_ (H.ClassName "tool-todos-icon") ] [ Icon.iconSm "list-checks" ]
           , HH.span [ HP.class_ (H.ClassName "tool-todos-label") ] [ HH.text "Plan" ]
           , HH.span [ HP.class_ (H.ClassName "tool-todos-count") ]
               [ HH.text (show done <> "/" <> show total) ]
           ]
       , HH.div [ HP.class_ (H.ClassName "tool-todos-list") ]
           (map renderTodoItem items)
       ]

renderTodoItem :: forall w i. { content :: String, status :: String } -> HH.HTML w i
renderTodoItem item =
  HH.div [ HP.classes [ H.ClassName "todo-item", H.ClassName ("todo-" <> item.status) ] ]
    [ HH.span [ HP.class_ (H.ClassName "todo-icon") ]
        [ Icon.iconSm (case item.status of
            "completed" -> "check"
            "in_progress" -> "arrow-right"
            "cancelled" -> "x"
            _ -> "circle")
        ]
    , HH.span [ HP.class_ (H.ClassName "todo-content") ] [ HH.text item.content ]
    ]

parseTodos :: Maybe Json -> Array { content :: String, status :: String }
parseTodos = case _ of
  Nothing -> []
  Just j -> case toObject j of
    Nothing -> []
    Just obj -> case Object.lookup "todos" obj of
      Nothing -> []
      Just todosJ -> case (decodeJson todosJ :: Either JsonDecodeError (Array Json)) of
        Right items -> Array.mapMaybe decodeTodoItem items
        Left _ -> []
  where
  decodeTodoItem j = case toObject j of
    Nothing -> Nothing
    Just obj ->
      let content = case Object.lookup "content" obj of
            Just c -> case decodeString c of
              Right s -> s
              Left _ -> ""
            Nothing -> ""
          status = case Object.lookup "status" obj of
            Just s -> case decodeString s of
              Right v -> v
              Left _ -> "pending"
            Nothing -> "pending"
      in if content == "" then Nothing else Just { content, status }

-- Question tool with answers
renderQuestion :: forall w i. ToolRecord -> HH.HTML w i
renderQuestion r =
  let questions = parseQuestions r.input
      answers = parseAnswers r.metadata
      total = Array.length questions
      answered = Array.length answers > 0
  in if Array.null questions then renderDefault r
     else HH.div [ HP.class_ (H.ClassName "tool-question") ]
       [ HH.div [ HP.class_ (H.ClassName "tool-question-header") ]
           [ HH.span [ HP.classes [ H.ClassName "tool-dot-sm", H.ClassName (stateClass r.state) ] ] []
           , HH.span [ HP.class_ (H.ClassName "tool-question-label") ] [ HH.text "Questions" ]
           , HH.span [ HP.class_ (H.ClassName "tool-question-count") ]
               [ HH.text (if answered then show total <> " answered" else show total <> " pending") ]
           ]
       , HH.div [ HP.class_ (H.ClassName "tool-question-list") ]
           (Array.mapWithIndex (renderQuestionItem answers) questions)
       ]

renderQuestionItem :: forall w i. Array (Array String) -> Int -> { question :: String, header :: String } -> HH.HTML w i
renderQuestionItem answers idx item =
  let answer = fromMaybe [] (Array.index answers idx)
      answerText = if Array.null answer then "—" else String.joinWith ", " answer
  in HH.div [ HP.class_ (H.ClassName "question-item") ]
       [ HH.div [ HP.class_ (H.ClassName "question-text") ] [ HH.text item.question ]
       , HH.div [ HP.class_ (H.ClassName "answer-text") ] [ HH.text answerText ]
       ]

parseQuestions :: Json -> Array { question :: String, header :: String }
parseQuestions input = case toObject input of
  Nothing -> []
  Just obj -> case Object.lookup "questions" obj of
    Nothing -> []
    Just questionsJ -> case (decodeJson questionsJ :: Either JsonDecodeError (Array Json)) of
      Right items -> Array.mapMaybe decodeQuestionItem items
      Left _ -> []
  where
  decodeQuestionItem j = case toObject j of
    Nothing -> Nothing
    Just obj ->
      let question = case Object.lookup "question" obj of
            Just q -> case decodeString q of
              Right s -> s
              Left _ -> ""
            Nothing -> ""
          header = case Object.lookup "header" obj of
            Just h -> case decodeString h of
              Right s -> s
              Left _ -> ""
            Nothing -> ""
      in if question == "" then Nothing else Just { question, header }

parseAnswers :: Maybe Json -> Array (Array String)
parseAnswers = case _ of
  Nothing -> []
  Just j -> case toObject j of
    Nothing -> []
    Just obj -> case Object.lookup "answers" obj of
      Nothing -> []
      Just answersJ -> case (decodeJson answersJ :: Either JsonDecodeError (Array Json)) of
        Right items -> map decodeAnswerArray items
        Left _ -> []
  where
  decodeAnswerArray j = case (decodeJson j :: Either JsonDecodeError (Array Json)) of
    Right arr -> Array.mapMaybe (\s -> case decodeString s of
      Right v -> Just v
      Left _ -> Nothing) arr
    Left _ -> []

renderSearch :: forall w i. ToolRecord -> HH.HTML w i
renderSearch r =
  let pattern = toolSubtitle r.tool r.input
      out = case r.output of
        Just o -> jsonStr o
        Nothing -> ""
      count = case metaStr "matches" r.metadata of
        "" -> metaStr "count" r.metadata
        c -> c
      countLabel = if count /= "" && count /= "0" then count <> " matches"
                   else if count == "0" then "no matches"
                   else ""
  in HH.details [ HP.class_ (H.ClassName "tool-search") ]
      [ HH.summary [ HP.class_ (H.ClassName "tool-search-header") ]
          [ chevron
          , HH.span [ HP.classes [ H.ClassName "tool-dot-sm", H.ClassName (stateClass r.state) ] ] []
          , HH.span [ HP.class_ (H.ClassName "tool-search-label") ] [ HH.text r.tool ]
          , HH.span [ HP.class_ (H.ClassName "tool-search-pattern"), HP.attr (H.AttrName "data-tool-stream") (r.id <> ":pattern") ]
              [ HH.text (if pattern /= "" then "\"" <> pattern <> "\"" else if isLoading r.state then "..." else "") ]
          , if countLabel /= ""
              then HH.span [ HP.class_ (H.ClassName "tool-search-count") ] [ HH.text countLabel ]
              else HH.text ""
          ]
      , if out /= "" && out /= "No files found"
          then HH.pre [ HP.class_ (H.ClassName "tool-search-output") ]
            [ HH.code_ [ HH.text out ] ]
        else if isLoading r.state then loadingBar
        else HH.text ""
      ]

-- Task tool with child session activity
renderTask :: forall w i. RenderContext -> ToolRecord -> HH.HTML w i
renderTask ctx r =
  let desc = str "description" r.input
      childSid = extractChildSessionId r.metadata
      childStatus = case childSid of
        Just sid -> fromMaybe "idle" (Map.lookup sid ctx.sessionStatus)
        Nothing -> "idle"
      childMsgs = case childSid of
        Just sid ->
          let ids = fromMaybe [] (Map.lookup sid ctx.sessionIndex)
          in Array.sortBy (\a b -> compare a.info.time.created b.info.time.created)
            $ Array.mapMaybe (\mid -> Map.lookup mid ctx.allMessages) ids
        Nothing -> []
      visibleParts = Array.concatMap extractVisibleParts childMsgs
      isWorking = childStatus /= "idle"
      statusLabel = if isWorking then "working" else if r.state == Completed then "done" else stateLabel r.state
      statusClass = if isWorking then "running" else stateClass r.state
  in HH.details [ HP.class_ (H.ClassName "tool-task"), HP.attr (H.AttrName "open") "" ]
      [ HH.summary [ HP.class_ (H.ClassName "tool-task-header") ]
          [ chevron
          , HH.span [ HP.class_ (H.ClassName "tool-task-label") ] [ HH.text "task" ]
          , HH.span [ HP.class_ (H.ClassName "tool-task-desc") ] [ HH.text ("\"" <> desc <> "\"") ]
          , HH.span [ HP.classes [ H.ClassName "tool-task-status", H.ClassName statusClass ] ] [ HH.text ("[" <> statusLabel <> "]") ]
          ]
      , if isWorking
          then HH.div [ HP.class_ (H.ClassName "tool-task-progress") ]
              [ HH.div [ HP.class_ (H.ClassName "tool-task-progress-bar") ] [] ]
          else HH.text ""
      , HH.div [ HP.class_ (H.ClassName "tool-task-activity") ]
          (if Array.null visibleParts
            then [ HH.div [ HP.class_ (H.ClassName "task-child-empty") ] [ HH.text "No activity recorded" ] ]
            else map renderChildPart (Array.take 10 visibleParts))
      ]

extractChildSessionId :: Maybe Json -> Maybe SessionId
extractChildSessionId = case _ of
  Nothing -> Nothing
  Just j -> case toObject j of
    Nothing -> Nothing
    Just obj -> case Object.lookup "sessionId" obj of
      Just sidJ -> case decodeString sidJ of
        Right s -> Just (SessionId s)
        Left _ -> Nothing
      Nothing -> Nothing

type ChildPart = { tag :: String, label :: String, detail :: String }

extractVisibleParts :: MessageWithParts -> Array ChildPart
extractVisibleParts msg = Array.mapMaybe toChildPart msg.parts
  where
  toChildPart entry = case entry.part of
    TextPart r -> Just { tag: "text", label: "", detail: String.take 100 r.text <> if String.length r.text > 100 then "..." else "" }
    ToolPart r -> Just { tag: "tool", label: r.tool, detail: toolSubtitle r.tool r.input }
    _ -> Nothing

renderChildPart :: forall w i. ChildPart -> HH.HTML w i
renderChildPart cp = case cp.tag of
  "text" -> HH.div [ HP.class_ (H.ClassName "task-child-text") ]
      [ HH.text cp.detail ]
  _ -> HH.div [ HP.class_ (H.ClassName "task-child-tool") ]
      [ HH.span [ HP.class_ (H.ClassName "task-child-pipe") ] [ HH.text "|" ]
      , HH.span [ HP.class_ (H.ClassName "task-child-label") ] [ HH.text cp.label ]
      , HH.span [ HP.class_ (H.ClassName "task-child-detail") ] [ HH.text cp.detail ]
      ]

renderDefault :: forall w i. ToolRecord -> HH.HTML w i
renderDefault r =
  let detail = toolSubtitle r.tool r.input
  in HH.div [ HP.class_ (H.ClassName "tool-line") ]
    [ HH.span [ HP.classes [ H.ClassName "tool-dot", H.ClassName (stateClass r.state) ] ] []
    , HH.span [ HP.class_ (H.ClassName "tool-label") ] [ HH.text r.tool ]
    , HH.span [ HP.class_ (H.ClassName "tool-detail") ]
        [ HH.text (if detail /= "" then detail else if isLoading r.state then "..." else "") ]
    ]

-- Helpers
str :: String -> Json -> String
str key input = case toObject input of
  Nothing -> ""
  Just obj -> case Object.lookup key obj of
    Just v -> case decodeString v of
      Right s -> s
      Left _ -> stringify v
    Nothing -> ""

jsonStr :: Json -> String
jsonStr j = case decodeString j of
  Right s -> s
  Left _ -> stringify j

metaStr :: String -> Maybe Json -> String
metaStr key = case _ of
  Nothing -> ""
  Just j -> case toObject j of
    Nothing -> ""
    Just obj -> case Object.lookup key obj of
      Just v ->
        let s = stringify v
        in if s == "null" then ""
           else if String.take 1 s == "\"" then String.drop 1 (String.take (String.length s - 1) s)
           else s
      Nothing -> ""

formatDuration :: Maybe Json -> String
formatDuration = case _ of
  Nothing -> ""
  Just j -> case toObject j of
    Nothing -> ""
    Just obj ->
      case Object.lookup "start" obj, Object.lookup "end" obj of
        Just startJ, Just endJ ->
          case decodeNumber startJ, decodeNumber endJ of
            Right start, Right end ->
              let ms = end - start
              in if ms < 1000.0 then toStringWith (fixed 0) ms <> "ms"
                 else toStringWith (fixed 1) (ms / 1000.0) <> "s"
            _, _ -> ""
        _, _ -> ""

fileExt :: String -> String
fileExt path =
  let name = lastSegment path
  in case String.lastIndexOf (String.Pattern ".") name of
    Just i | i > 0 -> String.drop i name
    _ -> ""

extToLang :: String -> String
extToLang = case _ of
  ".ts" -> "typescript"
  ".tsx" -> "typescript"
  ".js" -> "javascript"
  ".jsx" -> "javascript"
  ".py" -> "python"
  ".rb" -> "ruby"
  ".rs" -> "rust"
  ".go" -> "go"
  ".java" -> "java"
  ".c" -> "c"
  ".cpp" -> "cpp"
  ".h" -> "c"
  ".css" -> "css"
  ".html" -> "html"
  ".json" -> "json"
  ".yaml" -> "yaml"
  ".yml" -> "yaml"
  ".md" -> "markdown"
  ".sh" -> "bash"
  ".bash" -> "bash"
  ".sql" -> "sql"
  ".purs" -> "haskell"
  ".hs" -> "haskell"
  ".toml" -> "toml"
  ".xml" -> "xml"
  ".svelte" -> "html"
  ".vue" -> "html"
  e -> String.drop 1 e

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
  "multiedit" -> str "filePath" input
  "write" -> str "filePath" input
  "bash" -> String.take 80 (str "command" input)
  "grep" -> str "pattern" input
  "glob" -> str "pattern" input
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
