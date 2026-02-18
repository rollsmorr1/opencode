module WeaponUI.Prompt where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.Common (toLower)
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Console as Console
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event as Event
import Web.UIEvent.KeyboardEvent as KE
import Web.Clipboard.ClipboardEvent as CE
import Weapon.Types (SessionId, TokenUsage)
import WeaponUI.Client as Client
import WeaponUI.Client (Config)
import WeaponUI.Icon as Icon
import WeaponUI.Electron (clipboardReadImage, ImageData)
import WeaponUI.FileTree (fileIconName, parseNodes)
import WeaponUI.Mention as Mention

type AttachmentId = String

type ImageAttachment =
  { id :: AttachmentId
  , dataUrl :: String
  , width :: Int
  , height :: Int
  }

type FileMention = { path :: String, name :: String }

type UrlMention = { url :: String, display :: String }

type MentionItem = { name :: String, path :: String, nodeType :: String }

type Input =
  { active :: Maybe SessionId
  , busy :: Boolean
  , model :: String
  , agent :: String
  , tokens :: Maybe TokenUsage
  , config :: Config
  }

data Output
  = Send String (Array ImageAttachment) (Array FileMention) (Array UrlMention)
  | Shell String
  | SlashCommand String
  | OpenModelSelector
  | OpenAgentSelector

data Action
  = Receive Input
  | UpdateText String
  | HandleKey KE.KeyboardEvent
  | HandlePaste CE.ClipboardEvent
  | AttachImage ImageData
  | RemoveImage AttachmentId
  | RemoveMention String
  | RemoveUrlMention String
  | ClickSend
  | ClickModel
  | ClickAgent
  | SelectMention MentionItem
  | DrillDir MentionItem
  | CloseMention

type State =
  { text :: String
  , active :: Maybe SessionId
  , busy :: Boolean
  , model :: String
  , agent :: String
  , tokens :: Maybe TokenUsage
  , config :: Config
  , history :: Array String
  , historyIdx :: Int
  , attachments :: Array ImageAttachment
  , nextId :: Int
  , mentions :: Array FileMention
  , urlMentions :: Array UrlMention
  , mentionOpen :: Boolean
  , mentionQuery :: String
  , mentionStart :: Int
  , mentionItems :: Array MentionItem
  , mentionIdx :: Int
  , mentionLoaded :: Boolean
  }

component :: forall q m. MonadAff m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { text: ""
      , active: input.active
      , busy: input.busy
      , model: input.model
      , agent: input.agent
      , tokens: input.tokens
      , config: input.config
      , history: []
      , historyIdx: -1
      , attachments: []
      , nextId: 0
      , mentions: []
      , urlMentions: []
      , mentionOpen: false
      , mentionQuery: ""
      , mentionStart: 0
      , mentionItems: []
      , mentionIdx: 0
      , mentionLoaded: false
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.div [ HP.class_ (H.ClassName "prompt") ]
    [ renderAttachments state.attachments
    , renderMentions state.mentions
    , renderUrlMentions state.urlMentions
    , if state.mentionOpen then renderMentionPopup state else HH.text ""
    , HH.div [ HP.class_ (H.ClassName "prompt-box") ]
        [ HH.textarea
            [ HP.class_ (H.ClassName "prompt-input")
            , HP.placeholder placeholder
            , HP.value state.text
            , HP.rows 1
            , HP.disabled disabled
            , HE.onValueInput UpdateText
            , HE.onKeyDown HandleKey
            , HE.onPaste HandlePaste
            ]
        , HH.div [ HP.class_ (H.ClassName "prompt-toolbar") ]
            [ HH.div [ HP.class_ (H.ClassName "prompt-toolbar-left") ]
                [ HH.button
                    [ HP.class_ (H.ClassName "prompt-chip agent-chip")
                    , HE.onClick \_ -> ClickAgent
                    ]
                    [ HH.text state.agent, Icon.iconSm "chevron-down" ]
                , HH.button
                    [ HP.class_ (H.ClassName "prompt-chip model-chip")
                    , HE.onClick \_ -> ClickModel
                    ]
                    [ HH.text (truncate 30 state.model), Icon.iconSm "chevron-down" ]
                ]
            , HH.div [ HP.class_ (H.ClassName "prompt-toolbar-right") ]
                [ HH.button
                    [ HP.class_ (H.ClassName "prompt-send")
                    , HP.disabled sendDisabled
                    , HE.onClick \_ -> ClickSend
                    ]
                    [ Icon.icon "arrow-up" ]
                ]
            ]
        , renderContextMeter state.tokens
        ]
    ]
  where
  disabled = state.busy || state.active == Nothing
  hasContent = state.text /= "" || not (Array.null state.attachments) || not (Array.null state.mentions) || not (Array.null state.urlMentions)
  sendDisabled = disabled || not hasContent
  placeholder = case state.active of
    Nothing -> "Select a session"
    Just _ -> if state.busy then "Working..." else "Ask anything... type @ to mention files"

renderMentionPopup :: forall m. State -> H.ComponentHTML Action () m
renderMentionPopup state =
  let filtered = filterMentions state.mentionQuery state.mentionItems
      items = Array.take 10 filtered
  in HH.div [ HP.class_ (H.ClassName "mention-popup") ]
       [ HH.div [ HP.class_ (H.ClassName "mention-popup-header") ]
           [ HH.text "Files" ]
       , HH.div [ HP.class_ (H.ClassName "mention-popup-list") ]
           (if not state.mentionLoaded
             then [ HH.div [ HP.class_ (H.ClassName "mention-item mention-loading") ] [ HH.text "Loading files..." ] ]
             else if Array.null items
               then [ HH.div [ HP.class_ (H.ClassName "mention-item mention-empty") ] [ HH.text "No matches" ] ]
               else Array.mapWithIndex (renderMentionItem state.mentionIdx) items)
       ]

renderMentionItem :: forall m. Int -> Int -> MentionItem -> H.ComponentHTML Action () m
renderMentionItem activeIdx idx item =
  HH.div
    [ HP.classes (map H.ClassName $ ["mention-item"] <> if idx == activeIdx then ["active"] else []) ]
    [ HH.div
        [ HP.class_ (H.ClassName "mention-item-main")
        , HE.onClick \_ -> SelectMention item
        ]
        [ if item.nodeType == "directory"
            then Icon.iconSm "folder"
            else Icon.fileIcon (fileIconName item.name)
        , HH.span [ HP.class_ (H.ClassName "mention-item-name") ] [ HH.text item.name ]
        , if item.path /= item.name
            then HH.span [ HP.class_ (H.ClassName "mention-item-path") ] [ HH.text item.path ]
            else HH.text ""
        ]
    , if item.nodeType == "directory"
        then HH.button
          [ HP.class_ (H.ClassName "mention-item-drill")
          , HE.onClick \_ -> DrillDir item
          ]
          [ Icon.iconSm "chevron-right" ]
        else HH.text ""
    ]

renderMentions :: forall m. Array FileMention -> H.ComponentHTML Action () m
renderMentions [] = HH.text ""
renderMentions ms =
  HH.div [ HP.class_ (H.ClassName "prompt-mentions") ]
    (map renderMentionChip ms)

renderMentionChip :: forall m. FileMention -> H.ComponentHTML Action () m
renderMentionChip m =
  HH.div [ HP.class_ (H.ClassName "mention-chip") ]
    [ Icon.fileIcon (fileIconName m.name)
    , HH.span [ HP.class_ (H.ClassName "mention-chip-name") ] [ HH.text m.name ]
    , HH.button
        [ HP.class_ (H.ClassName "mention-chip-remove")
        , HE.onClick \_ -> RemoveMention m.path
        ]
        [ Icon.iconSm "x" ]
    ]

renderUrlMentions :: forall m. Array UrlMention -> H.ComponentHTML Action () m
renderUrlMentions [] = HH.text ""
renderUrlMentions urls =
  HH.div [ HP.class_ (H.ClassName "prompt-mentions") ]
    (map renderUrlChip urls)

renderUrlChip :: forall m. UrlMention -> H.ComponentHTML Action () m
renderUrlChip u =
  HH.div [ HP.class_ (H.ClassName "mention-chip url-chip") ]
    [ Icon.iconSm "link"
    , HH.span [ HP.class_ (H.ClassName "mention-chip-name") ] [ HH.text u.display ]
    , HH.button
        [ HP.class_ (H.ClassName "mention-chip-remove")
        , HE.onClick \_ -> RemoveUrlMention u.url
        ]
        [ Icon.iconSm "x" ]
    ]

renderAttachments :: forall m. Array ImageAttachment -> H.ComponentHTML Action () m
renderAttachments [] = HH.text ""
renderAttachments attachments =
  HH.div [ HP.class_ (H.ClassName "prompt-attachments") ]
    (map renderAttachment attachments)

renderAttachment :: forall m. ImageAttachment -> H.ComponentHTML Action () m
renderAttachment img =
  HH.div [ HP.class_ (H.ClassName "attachment-thumb") ]
    [ HH.img
        [ HP.src img.dataUrl
        , HP.alt "Attached image"
        , HP.class_ (H.ClassName "attachment-image")
        ]
    , HH.button
        [ HP.class_ (H.ClassName "attachment-remove")
        , HE.onClick \_ -> RemoveImage img.id
        , HP.attr (HH.AttrName "aria-label") "Remove image"
        ]
        [ Icon.iconSm "close" ]
    ]

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> H.modify_ _ { active = input.active, busy = input.busy, model = input.model, agent = input.agent, tokens = input.tokens, config = input.config }

  UpdateText text -> do
    old <- H.get
    let wasOpen = old.mentionOpen
    H.modify_ _ { text = text, historyIdx = -1 }
    ctx <- liftEffect Mention.getMentionContext
    if ctx.active then do
      H.modify_ _ { mentionOpen = true, mentionQuery = ctx.query, mentionStart = ctx.start, mentionIdx = 0 }
      when (not wasOpen) do
        H.modify_ _ { mentionLoaded = false, mentionItems = [] }
        fetchFiles ""
    else
      H.modify_ _ { mentionOpen = false, mentionQuery = "", mentionIdx = 0 }

  HandleKey ev -> do
    state <- H.get
    if state.mentionOpen then do
      let filtered = filterMentions state.mentionQuery state.mentionItems
          maxIdx = max 0 (Array.length (Array.take 10 filtered) - 1)
      case KE.key ev of
        "ArrowDown" -> do
          liftEffect $ Event.preventDefault (KE.toEvent ev)
          H.modify_ \s -> s { mentionIdx = min maxIdx (s.mentionIdx + 1) }
        "ArrowUp" -> do
          liftEffect $ Event.preventDefault (KE.toEvent ev)
          H.modify_ \s -> s { mentionIdx = max 0 (s.mentionIdx - 1) }
        "Enter" -> do
          liftEffect $ Event.preventDefault (KE.toEvent ev)
          selectHighlighted
        "Tab" -> do
          liftEffect $ Event.preventDefault (KE.toEvent ev)
          selectHighlighted
        "Escape" -> do
          liftEffect $ Event.preventDefault (KE.toEvent ev)
          H.modify_ _ { mentionOpen = false }
        _ -> pure unit
    else
      case KE.key ev of
        "Enter" | not (KE.shiftKey ev) -> do
          liftEffect $ Event.preventDefault (KE.toEvent ev)
          submit
        "ArrowUp" | state.text == "" -> do
          let idx = min (state.historyIdx + 1) (Array.length state.history - 1)
          case Array.index state.history idx of
            Just h -> H.modify_ _ { text = h, historyIdx = idx }
            Nothing -> pure unit
        "ArrowDown" | state.historyIdx >= 0 -> do
          let idx = state.historyIdx - 1
          if idx < 0
            then H.modify_ _ { text = "", historyIdx = -1 }
            else case Array.index state.history idx of
              Just h -> H.modify_ _ { text = h, historyIdx = idx }
              Nothing -> pure unit
        _ -> pure unit

  HandlePaste ev -> do
    -- Check for URL first (synchronously) before the async image check
    -- Skip URL detection if Shift is held (Ctrl+Shift+V = paste as plain text)
    let shiftHeld = Mention.isShiftKey ev
    mText <- liftEffect $ Mention.getClipboardText ev
    case mText of
      Just text | Mention.isUrl text && not shiftHeld -> do
        liftEffect $ Event.preventDefault (CE.toEvent ev)
        let trimmed = String.trim text
        let display = Mention.getUrlDisplay trimmed
        let urlMention = { url: trimmed, display }
        state <- H.get
        let alreadyAdded = Array.any (\u -> u.url == trimmed) state.urlMentions
        when (not alreadyAdded) do
          H.modify_ \s -> s { urlMentions = s.urlMentions <> [urlMention] }
      _ -> do
        -- Not a URL (or Shift held), check for image
        mImg <- liftAff clipboardReadImage
        case mImg of
          Just imgData -> do
            liftEffect $ Event.preventDefault (CE.toEvent ev)
            handleAction (AttachImage imgData)
          Nothing -> pure unit

  AttachImage imgData -> do
    state <- H.get
    let id = "img_" <> show state.nextId
    let attachment = { id, dataUrl: imgData.dataUrl, width: imgData.width, height: imgData.height }
    H.modify_ \s -> s { attachments = s.attachments <> [attachment], nextId = s.nextId + 1 }

  RemoveImage id ->
    H.modify_ \s -> s { attachments = Array.filter (\a -> a.id /= id) s.attachments }

  RemoveMention path ->
    H.modify_ \s -> s { mentions = Array.filter (\m -> m.path /= path) s.mentions }

  RemoveUrlMention url ->
    H.modify_ \s -> s { urlMentions = Array.filter (\u -> u.url /= url) s.urlMentions }

  ClickSend -> submit
  ClickModel -> H.raise OpenModelSelector
  ClickAgent -> H.raise OpenAgentSelector

  SelectMention item -> do
    state <- H.get
    let before = String.take state.mentionStart state.text
        afterPos = state.mentionStart + 1 + String.length state.mentionQuery
        after = String.drop afterPos state.text
        newText = before <> after
        mention = { path: item.path, name: item.name }
        alreadyMentioned = Array.any (\m -> m.path == item.path) state.mentions
    H.modify_ \s -> s
      { text = newText
      , mentions = if alreadyMentioned then s.mentions else s.mentions <> [mention]
      , mentionOpen = false
      , mentionQuery = ""
      , mentionIdx = 0
      }
    liftEffect $ Mention.setCaretPosition (String.length before)

  DrillDir item -> do
    fetchFiles item.path
    H.modify_ _ { mentionQuery = item.path <> "/", mentionIdx = 0 }

  CloseMention -> H.modify_ _ { mentionOpen = false }

selectHighlighted :: forall m. MonadAff m => H.HalogenM State Action () Output m Unit
selectHighlighted = do
  state <- H.get
  let filtered = Array.take 10 (filterMentions state.mentionQuery state.mentionItems)
  case Array.index filtered state.mentionIdx of
    Just item -> handleAction (SelectMention item)
    Nothing -> pure unit

fetchFiles :: forall m. MonadAff m => String -> H.HalogenM State Action () Output m Unit
fetchFiles dir = do
  state <- H.get
  liftEffect $ Console.log $ "Mention: fetching files for dir=" <> show dir <> " baseUrl=" <> state.config.baseUrl <> " port=" <> show state.config.port
  result <- liftAff $ Client.listFiles state.config dir
  case result of
    Left err -> liftEffect $ Console.log $ "Mention: fetch failed: " <> show err
    Right json -> do
      let nodes = parseNodes json
      liftEffect $ Console.log $ "Mention: loaded " <> show (Array.length nodes) <> " files"
      H.modify_ \s -> s { mentionItems = nodes, mentionLoaded = true }

filterMentions :: String -> Array MentionItem -> Array MentionItem
filterMentions "" items = items
filterMentions q items =
  let lower = toLower q
  in Array.filter (\item ->
       String.contains (String.Pattern lower) (toLower item.name)
       || String.contains (String.Pattern lower) (toLower item.path)
     ) items

submit :: forall m. MonadEffect m => H.HalogenM State Action () Output m Unit
submit = do
  state <- H.get
  if (state.text == "" && Array.null state.attachments && Array.null state.mentions && Array.null state.urlMentions) || state.busy then pure unit
  else do
    let trimmed = state.text
    H.modify_ \s -> s
      { text = ""
      , attachments = []
      , mentions = []
      , urlMentions = []
      , historyIdx = -1
      , history = Array.cons trimmed (Array.take 99 s.history)
      , mentionLoaded = false
      , mentionItems = []
      }
    if isShell trimmed
      then H.raise (Shell (String.drop 1 trimmed))
      else if isSlash trimmed
        then H.raise (SlashCommand trimmed)
        else H.raise (Send trimmed state.attachments state.mentions state.urlMentions)

isShell :: String -> Boolean
isShell t = String.take 1 t == "!"

isSlash :: String -> Boolean
isSlash t = String.take 1 t == "/"

truncate :: Int -> String -> String
truncate n s = if String.length s > n then String.take n s <> "..." else s

renderContextMeter :: forall m. Maybe TokenUsage -> H.ComponentHTML Action () m
renderContextMeter Nothing = HH.text ""
renderContextMeter (Just t) =
  let used = t.input + t.output
      limit = 200000
      pct = min 100 ((used * 100) `div` limit)
      cls = if pct >= 90 then "critical" else if pct >= 70 then "warning" else ""
  in HH.div [ HP.class_ (H.ClassName "context-meter") ]
       [ HH.div
           [ HP.classes (map H.ClassName (["context-meter-fill"] <> if cls /= "" then [cls] else []))
           , HP.attr (HH.AttrName "style") ("width: " <> show pct <> "%")
           ]
           []
       ]
