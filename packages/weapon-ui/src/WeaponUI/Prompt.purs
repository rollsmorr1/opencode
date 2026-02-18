module WeaponUI.Prompt where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect.Class (class MonadEffect, liftEffect)
import Effect.Aff.Class (class MonadAff, liftAff)
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event as Event
import Web.UIEvent.KeyboardEvent as KE
import Web.Clipboard.ClipboardEvent as CE
import Weapon.Types (SessionId, TokenUsage)
import WeaponUI.Icon as Icon
import WeaponUI.Electron (clipboardReadImage, ImageData)

-- Unique ID generator for attachments
type AttachmentId = String

type ImageAttachment =
  { id :: AttachmentId
  , dataUrl :: String
  , width :: Int
  , height :: Int
  }

type Input =
  { active :: Maybe SessionId
  , busy :: Boolean
  , model :: String
  , agent :: String
  , tokens :: Maybe TokenUsage
  }

data Output
  = Send String (Array ImageAttachment)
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
  | ClickSend
  | ClickModel
  | ClickAgent

type State =
  { text :: String
  , active :: Maybe SessionId
  , busy :: Boolean
  , model :: String
  , agent :: String
  , tokens :: Maybe TokenUsage
  , history :: Array String
  , historyIdx :: Int
  , attachments :: Array ImageAttachment
  , nextId :: Int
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
      , history: []
      , historyIdx: -1
      , attachments: []
      , nextId: 0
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
  hasContent = state.text /= "" || not (Array.null state.attachments)
  sendDisabled = disabled || not hasContent
  placeholder = case state.active of
    Nothing -> "Select a session"
    Just _ -> if state.busy then "Working..." else "Ask anything or paste an image..."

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
  Receive input -> H.modify_ _ { active = input.active, busy = input.busy, model = input.model, agent = input.agent, tokens = input.tokens }
  UpdateText text -> H.modify_ _ { text = text, historyIdx = -1 }
  HandleKey ev -> do
    state <- H.get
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
    mImg <- liftAff clipboardReadImage
    case mImg of
      Just imgData -> do
        liftEffect $ Event.preventDefault (CE.toEvent ev)
        handleAction (AttachImage imgData)
      Nothing -> pure unit
  AttachImage imgData -> do
    state <- H.get
    let id = "img_" <> show state.nextId
    let attachment =
          { id
          , dataUrl: imgData.dataUrl
          , width: imgData.width
          , height: imgData.height
          }
    H.modify_ \s -> s
      { attachments = s.attachments <> [attachment]
      , nextId = s.nextId + 1
      }
  RemoveImage id -> do
    H.modify_ \s -> s { attachments = Array.filter (\a -> a.id /= id) s.attachments }
  ClickSend -> submit
  ClickModel -> H.raise OpenModelSelector
  ClickAgent -> H.raise OpenAgentSelector

submit :: forall m. MonadEffect m => H.HalogenM State Action () Output m Unit
submit = do
  state <- H.get
  if (state.text == "" && Array.null state.attachments) || state.busy then pure unit
  else do
    let trimmed = state.text
    H.modify_ \s -> s
      { text = ""
      , attachments = []
      , historyIdx = -1
      , history = Array.cons trimmed (Array.take 99 s.history)
      }
    if isShell trimmed
      then H.raise (Shell (String.drop 1 trimmed))
      else if isSlash trimmed
        then H.raise (SlashCommand trimmed)
        else H.raise (Send trimmed state.attachments)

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
