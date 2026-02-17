module WeaponUI.App where

import Prelude

import Data.Argonaut (Json, decodeJson, encodeJson, stringify)
import Data.Argonaut.Core (toObject)
import Foreign.Object as Object
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (foldMap)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Effect.Console as Console
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen.Subscription as HS
import Type.Proxy (Proxy(..))
import Data.String as Data.String
import Data.Int (fromString) as Int
import Effect (Effect) as Effect
import Weapon.Types (Event(..), Message, MessageId, Part(..), PermissionRequest, Question, Session, SessionId(..), Todo, TokenUsage, decodeMessage, textPrompt)
import WeaponUI.Client (Config)
import Weapon.WebSocket as WS
import Web.Event.EventTarget as ET
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.KeyboardEvent.EventTypes as KET
import Halogen.HTML.Events as HE
import WeaponUI.AgentSelector as AgentSelector
import WeaponUI.Electron as Electron
import WeaponUI.Client as Client
import WeaponUI.CommandPalette as Palette
import WeaponUI.FileTree as FileTree
import WeaponUI.Icon as Icon
import WeaponUI.Keyboard as Keyboard
import WeaponUI.Footer as Footer
import WeaponUI.InfoPanel as InfoPanel
import WeaponUI.Markdown as Markdown
import WeaponUI.ModelSelector as ModelSelector
import WeaponUI.Permission as Permission
import WeaponUI.Prompt as Prompt
import WeaponUI.Question as Question
import WeaponUI.Settings as Settings
import WeaponUI.Sidebar as Sidebar
import WeaponUI.Storage as Storage
import WeaponUI.Thread as Thread

type PartEntry = { id :: String, part :: Part }

type MessageWithParts =
  { info :: Message
  , parts :: Array PartEntry
  }

data ConnectionStatus = Disconnected | Connecting | Connected

type State =
  { config :: Config
  , connection :: ConnectionStatus
  , version :: String
  , sessions :: Array Session
  , active :: Maybe SessionId
  , messages :: Map.Map MessageId MessageWithParts
  , permissions :: Array PermissionRequest
  , questions :: Array Question
  , sessionStatus :: Map.Map SessionId String
  , todos :: Map.Map SessionId (Array Todo)
  , cost :: Number
  , turnCost :: Number
  , tokens :: Maybe TokenUsage
  , mode :: String
  , directory :: String
  , errors :: Array { sessionID :: SessionId, error :: String }
  , paletteOpen :: Boolean
  , modelSelectorOpen :: Boolean
  , agentSelectorOpen :: Boolean
  , selectedModel :: Maybe { providerID :: String, modelID :: String }
  , selectedAgent :: String
  , activeProject :: Maybe { id :: String, worktree :: String }
  , sidebarVisible :: Boolean
  , settingsOpen :: Boolean
  , fileTreeOpen :: Boolean
  , eventSource :: Maybe WS.EventSource
  }

data Action
  = Initialize
  | HandleEvent Event
  | HandleSidebar Sidebar.Output
  | HandlePrompt Prompt.Output
  | HandlePermission Permission.Output
  | HandleQuestion Question.Output
  | HandlePalette Palette.Output
  | HandleModelSelector ModelSelector.Output
  | HandleAgentSelector AgentSelector.Output
  | HandleSettings Settings.Output
  | HandleFileTree FileTree.Output
  | HandleKeyboard Keyboard.Command
  | DismissError
  | ToggleFileTree
  | TogglePalette
  | ToggleSidebar

type Slots =
  ( sidebar :: forall q. H.Slot q Sidebar.Output Unit
  , thread :: forall q. H.Slot q Void Unit
  , prompt :: forall q. H.Slot q Prompt.Output Unit
  , permission :: forall q. H.Slot q Permission.Output Unit
  , question :: forall q. H.Slot q Question.Output Unit
  , palette :: forall q. H.Slot q Palette.Output Unit
  , modelSelector :: forall q. H.Slot q ModelSelector.Output Unit
  , agentSelector :: forall q. H.Slot q AgentSelector.Output Unit
  , settings :: forall q. H.Slot q Settings.Output Unit
  , fileTree :: forall q. H.Slot q FileTree.Output Unit
  , infoPanel :: forall q. H.Slot q Void Unit
  , footer :: forall q. H.Slot q Void Unit
  )

_sidebar = Proxy :: Proxy "sidebar"
_thread = Proxy :: Proxy "thread"
_prompt = Proxy :: Proxy "prompt"
_permission = Proxy :: Proxy "permission"
_question = Proxy :: Proxy "question"
_palette = Proxy :: Proxy "palette"
_modelSelector = Proxy :: Proxy "modelSelector"
_agentSelector = Proxy :: Proxy "agentSelector"
_settings = Proxy :: Proxy "settings"
_fileTree = Proxy :: Proxy "fileTree"
_infoPanel = Proxy :: Proxy "infoPanel"
_footer = Proxy :: Proxy "footer"

component :: forall q i o m. MonadAff m => H.Component q i o m
component = H.mkComponent
  { initialState: \_ ->
      { config: { baseUrl: "http://localhost", port: 4096, directory: "" }
      , connection: Disconnected
      , version: ""
      , sessions: []
      , active: Nothing
      , messages: Map.empty
      , permissions: []
      , questions: []
      , sessionStatus: Map.empty
      , todos: Map.empty
      , cost: 0.0
      , turnCost: 0.0
      , tokens: Nothing
      , mode: "LOCKED"
      , directory: ""
      , errors: []
      , paletteOpen: false
      , modelSelectorOpen: false
      , agentSelectorOpen: false
      , selectedModel: Nothing
      , selectedAgent: "build"
      , activeProject: Nothing
      , sidebarVisible: true
      , settingsOpen: false
      , fileTreeOpen: false
      , eventSource: Nothing
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , initialize = Just Initialize
      }
  }

render :: forall m. MonadAff m => State -> H.ComponentHTML Action Slots m
render state =
  HH.div [ HP.classes (map H.ClassName $ ["layout"] <> (if state.sidebarVisible then [] else ["sidebar-collapsed"]) <> (if state.fileTreeOpen then ["filetree-open"] else [])) ]
    [ HH.div [ HP.class_ (H.ClassName "titlebar") ]
        [ HH.div [ HP.class_ (H.ClassName "titlebar-left") ]
            [ HH.button [ HP.class_ (H.ClassName "titlebar-btn"), HE.onClick \_ -> TogglePalette ]
                [ Icon.icon "menu" ]
            , HH.button [ HP.classes (map H.ClassName $ ["titlebar-btn"] <> if state.sidebarVisible then ["active"] else []), HE.onClick \_ -> ToggleSidebar ]
                [ Icon.icon "panel-left" ]
            , HH.button [ HP.class_ (H.ClassName "titlebar-btn"), HE.onClick \_ -> HandlePalette (Palette.Execute "settings") ]
                [ Icon.icon "settings" ]
            , HH.button [ HP.classes (map H.ClassName $ ["titlebar-btn"] <> if state.fileTreeOpen then ["active"] else []), HE.onClick \_ -> ToggleFileTree ]
                [ Icon.icon "panel-right" ]
            ]
        , HH.div [ HP.class_ (H.ClassName "titlebar-center") ] []
        , HH.div [ HP.class_ (H.ClassName "titlebar-right") ] []
        ]
    , HH.slot _sidebar unit Sidebar.component sidebarInput HandleSidebar
    , case state.active of
        Nothing ->
          HH.div [ HP.class_ (H.ClassName "welcome") ]
            [ HH.div [ HP.class_ (H.ClassName "welcome-inner") ]
                [ HH.div [ HP.class_ (H.ClassName "welcome-title") ] [ HH.text "OmegaCode" ]
                , HH.div [ HP.class_ (H.ClassName "welcome-subtitle") ] [ HH.text "AI Coding Agent" ]
                , HH.div [ HP.class_ (H.ClassName "welcome-project") ]
                    [ HH.div [ HP.class_ (H.ClassName "welcome-project-path") ] [ HH.text state.directory ]
                    , HH.div [ HP.class_ (H.ClassName "welcome-project-version") ] [ HH.text ("v" <> state.version) ]
                    ]
                , HH.slot _prompt unit Prompt.component promptInput HandlePrompt
                ]
            ]
        Just _ ->
          HH.div [ HP.class_ (H.ClassName "thread") ]
            [ HH.slot _thread unit Thread.component threadInput absurd
            , if Array.null activeMessages
                then HH.div [ HP.class_ (H.ClassName "session-empty") ]
                  [ HH.div [ HP.class_ (H.ClassName "session-empty-title") ] [ HH.text "New Session" ]
                  , HH.div [ HP.class_ (H.ClassName "session-empty-path") ] [ HH.text state.directory ]
                  ]
                else HH.text ""
            , HH.slot _prompt unit Prompt.component promptInput HandlePrompt
            ]
    , case Array.head state.permissions of
        Nothing -> HH.text ""
        Just _ -> HH.slot _permission unit Permission.component state.permissions HandlePermission
    , case Array.head state.questions of
        Nothing -> HH.text ""
        Just _ -> HH.slot _question unit Question.component state.questions HandleQuestion
    , case Array.head state.errors of
        Nothing -> HH.text ""
        Just err -> HH.div [ HP.class_ (H.ClassName "error-toast") ]
          [ HH.span [ HP.class_ (H.ClassName "error-toast-text") ] [ HH.text err.error ]
          , HH.button [ HP.class_ (H.ClassName "error-toast-dismiss"), HE.onClick \_ -> DismissError ] [ HH.text "x" ]
          ]
    , HH.slot _settings unit Settings.component { open: state.settingsOpen, config: state.config } HandleSettings
    , HH.slot _fileTree unit FileTree.component { open: state.fileTreeOpen, config: state.config } HandleFileTree
    , HH.slot _palette unit Palette.component { open: state.paletteOpen } HandlePalette
    , HH.slot _modelSelector unit ModelSelector.component
        { open: state.modelSelectorOpen
        , config: state.config
        , current: fromMaybe { providerID: "", modelID: "" } state.selectedModel
        } HandleModelSelector
    , HH.slot _agentSelector unit AgentSelector.component
        { open: state.agentSelectorOpen
        , config: state.config
        , current: state.selectedAgent
        } HandleAgentSelector
    , HH.slot _footer unit Footer.component footerInput absurd
    ]
  where
  sidebarInput =
    { sessions: Array.sortBy (\a b -> compare b.time.updated a.time.updated)
        (Array.filter (\s -> s.parentID == Nothing) state.sessions)
    , active: state.active
    , status: state.sessionStatus
    , todos: case state.active of
        Nothing -> []
        Just sid -> fromMaybe [] (Map.lookup sid state.todos)
    }
  infoPanelInput =
    { tokens: state.tokens
    , directory: state.directory
    , model: latestModel
    , agent: state.selectedAgent
    }
  threadInput =
    { messages: activeMessages
    , active: state.active
    , status: case state.active of
        Nothing -> "idle"
        Just sid -> fromMaybe "idle" (Map.lookup sid state.sessionStatus)
    }
  promptInput =
    { active: state.active
    , busy: case state.active of
        Nothing -> false
        Just sid -> fromMaybe "idle" (Map.lookup sid state.sessionStatus) /= "idle"
    , model: case state.selectedModel of
        Just m -> m.providerID <> "/" <> m.modelID
        Nothing -> "default"
    , agent: state.selectedAgent
    }
  footerInput =
    { connection: case state.connection of
        Connected -> "connected"
        Connecting -> "connecting"
        Disconnected -> "disconnected"
    , version: state.version
    , status: case state.active of
        Nothing -> "idle"
        Just sid -> fromMaybe "idle" (Map.lookup sid state.sessionStatus)
    , cost: state.cost
    , mode: state.mode
    , permissions: Array.length state.permissions
    , tokens: state.tokens
    }
  activeMessages = case state.active of
    Nothing -> []
    Just sid ->
      Array.sortBy (\a b -> compare a.info.time.created b.info.time.created)
        $ Array.filter (\m -> m.info.sessionID == sid)
        $ foldMap (\(Tuple _ v) -> [v]) (Map.toUnfoldable state.messages :: Array (Tuple MessageId MessageWithParts))
  latestModel = case Array.last activeMessages of
    Just m -> fromMaybe "" m.info.modelID
    Nothing -> ""
  latestAgent = ""

handleAction :: forall o m. MonadAff m => Action -> H.HalogenM State Action Slots o m Unit
handleAction = case _ of
  Initialize -> do
    url <- liftAff Electron.getServerUrl
    let parsed = parseServerUrl url
    H.modify_ \s -> s { config = s.config { baseUrl = parsed.baseUrl, port = parsed.port } }
    state <- H.get
    result <- liftAff $ Client.healthCheck state.config
    case result of
      Left err -> liftEffect $ Console.log $ "Health check failed: " <> show err
      Right health -> H.modify_ _ { version = health.version }
    paths <- liftAff $ Client.getPaths state.config
    case paths of
      Left _ -> pure unit
      Right p -> do
        proj <- liftAff $ Client.getCurrentProject state.config
        let projId = case proj of
              Right pj -> extractProjectId pj
              Left _ -> ""
        H.modify_ \s -> s
          { directory = p.worktree
          , config = s.config { directory = p.worktree }
          , activeProject = Just { id: projId, worktree: p.worktree }
          }
    fresh <- H.get
    sessions <- liftAff $ Client.listSessions fresh.config
    savedSession <- liftEffect $ Storage.get "activeSession"
    savedModel <- liftEffect $ Storage.get "selectedModel"
    savedAgent <- liftEffect $ Storage.get "selectedAgent"
    case sessions of
      Left err -> liftEffect $ Console.log $ "Failed to list sessions: " <> show err
      Right s -> do
        let restored = case savedSession of
              Just sid -> Array.find (\ses -> ses.id == SessionId sid) s <#> _.id
              Nothing -> _.id <$> Array.head s
        H.modify_ _ { sessions = s, active = restored }
        case restored of
          Nothing -> pure unit
          Just sid -> loadMessages sid
    case savedModel of
      Just m -> case Data.String.split (Data.String.Pattern "/") m of
        parts | Array.length parts == 2 ->
          H.modify_ _ { selectedModel = Just { providerID: fromMaybe "" (Array.index parts 0), modelID: fromMaybe "" (Array.index parts 1) } }
        _ -> pure unit
      Nothing -> pure unit
    case savedAgent of
      Just a -> H.modify_ _ { selectedAgent = a }
      Nothing -> pure unit
    H.modify_ _ { connection = Connecting }
    es <- liftAff $ WS.connect { baseUrl: fresh.config.baseUrl, port: fresh.config.port } (Just fresh.directory)
    H.modify_ _ { eventSource = Just es }
    { emitter, listener } <- liftEffect HS.create
    liftEffect $ WS.subscribe es
      { onEvent: \evt -> HS.notify listener (HandleEvent evt)
      , onError: \err -> Console.log $ "SSE error: " <> err
      , onOpen: HS.notify listener (HandleEvent ServerConnected)
      }
    void $ H.subscribe emitter
    { emitter: kbEmitter, listener: kbListener } <- liftEffect HS.create
    liftEffect do
      w <- window
      let target = Window.toEventTarget w
      el <- ET.eventListener \e -> case KE.fromEvent e of
        Nothing -> pure unit
        Just ke -> case Keyboard.fromKeyEvent ke of
          Nothing -> pure unit
          Just cmd -> HS.notify kbListener (HandleKeyboard cmd)
      ET.addEventListener KET.keydown el false target
    void $ H.subscribe kbEmitter

  HandleEvent evt -> case evt of
    ServerConnected ->
      H.modify_ _ { connection = Connected }

    SessionCreated r ->
      H.modify_ \s -> s
        { sessions = if Array.any (\ses -> ses.id == r.info.id) s.sessions
            then s.sessions
            else Array.snoc s.sessions r.info
        }

    SessionUpdated r ->
      H.modify_ \s -> s { sessions = map (\ses -> if ses.id == r.info.id then r.info else ses) s.sessions }

    SessionDeleted r ->
      H.modify_ \s -> s
        { sessions = Array.filter (\ses -> ses.id /= r.sessionID) s.sessions
        , active = if s.active == Just r.sessionID then Nothing else s.active
        }

    SessionStatus r ->
      H.modify_ \s -> s
        { sessionStatus = Map.insert r.sessionID r.status s.sessionStatus
        , turnCost = if r.status /= "idle" then s.turnCost else 0.0
        }

    SessionIdle r ->
      H.modify_ \s -> s
        { sessionStatus = Map.insert r.sessionID "idle" s.sessionStatus
        , turnCost = 0.0
        }

    SessionError r ->
      H.modify_ \s -> s
        { errors = Array.take 10 $ Array.cons { sessionID: r.sessionID, error: stringify r.error } s.errors }

    MessageUpdated r -> do
      H.modify_ \s -> s
        { messages = Map.alter
            (\existing -> Just $ case existing of
              Nothing -> { info: r.info, parts: [] }
              Just m -> m { info = r.info }
            )
            r.info.id
            s.messages
        , cost = case r.info.cost of
            Just c -> s.cost + c
            Nothing -> s.cost
        , turnCost = case r.info.cost of
            Just c -> s.turnCost + c
            Nothing -> s.turnCost
        , tokens = case r.info.tokens of
            Just t -> Just t
            Nothing -> s.tokens
        , mode = case r.info.mode of
            Just m -> m
            Nothing -> s.mode
        }

    MessageRemoved r ->
      H.modify_ \s -> s { messages = Map.delete r.messageID s.messages }

    MessagePartUpdated r -> do
      liftEffect $ streamPartToDOM r.partId r.part
      H.modify_ \s -> s
        { messages = Map.alter
            (\existing -> case existing of
              Nothing -> Nothing
              Just m -> Just m { parts = upsertPartById r.partId r.part m.parts }
            )
            r.messageID
            s.messages
        }

    MessagePartRemoved _ -> pure unit

    PermissionAsked r ->
      H.modify_ \s -> s { permissions = s.permissions <> r.permissions }

    PermissionReplied _ ->
      H.modify_ _ { permissions = [] }

    QuestionAsked r ->
      H.modify_ \s -> s { questions = Array.snoc s.questions r.question }

    QuestionReplied _ ->
      H.modify_ _ { questions = [] }

    QuestionRejected _ ->
      H.modify_ _ { questions = [] }

    TodoUpdated r ->
      H.modify_ \s -> s { todos = Map.insert r.sessionID r.todos s.todos }

    ProjectUpdated _ -> pure unit
    UnknownEvent _ -> pure unit

  HandleSidebar output -> case output of
    Sidebar.SelectSession sid -> do
      H.modify_ _ { active = Just sid }
      let (SessionId s) = sid
      liftEffect $ Storage.set "activeSession" s
      loadMessages sid

    Sidebar.CreateSession -> do
      result <- liftAff Electron.openDirectory
      case result of
        Nothing -> pure unit
        Just dir -> do
          state <- H.get
          let cfg = state.config { directory = dir }
          res <- liftAff $ Client.createSession cfg
          case res of
            Left err -> liftEffect $ Console.log $ "Failed to create session: " <> show err
            Right session -> do
              let (SessionId sid) = session.id
              liftEffect $ Storage.set "activeSession" sid
              H.modify_ \s -> s
                { config = cfg
                , directory = dir
                , sessions = if Array.any (\ses -> ses.id == session.id) s.sessions
                    then s.sessions
                    else Array.snoc s.sessions session
                , active = Just session.id
                }

    Sidebar.DeleteSession sid -> do
      state <- H.get
      void $ liftAff $ Client.deleteSession state.config sid
      H.modify_ \s -> s
        { sessions = Array.filter (\ses -> ses.id /= sid) s.sessions
        , active = if s.active == Just sid then Nothing else s.active
        }

    Sidebar.ShareSession sid -> do
      state <- H.get
      void $ liftAff $ Client.shareSession state.config sid

    Sidebar.AbortSession sid -> do
      state <- H.get
      void $ liftAff $ Client.abortSession state.config sid

    Sidebar.CompactSession sid -> do
      state <- H.get
      void $ liftAff $ Client.summarizeSession state.config sid

    Sidebar.RenameSession sid title -> do
      state <- H.get
      void $ liftAff $ Client.updateSession state.config sid { title }
    Sidebar.ExportSession _ -> pure unit
    Sidebar.OpenSettings -> H.modify_ _ { settingsOpen = true }

  HandlePrompt output -> case output of
    Prompt.Send text _ -> do
      state <- H.get
      case state.active of
        Nothing -> pure unit
        Just sid -> void $ liftAff $ Client.sendPromptFull state.config sid
          { parts: [ encodeJson { type: "text", text } ]
          , model: state.selectedModel
          , agent: if state.selectedAgent == "build" then Nothing else Just state.selectedAgent
          }
    Prompt.Shell cmd -> do
      state <- H.get
      case state.active of
        Nothing -> pure unit
        Just sid -> void $ liftAff $ Client.sendPrompt state.config sid (textPrompt ("!" <> cmd))
    Prompt.SlashCommand cmd -> case cmd of
      "/palette" -> H.modify_ _ { paletteOpen = true }
      "/model" -> H.modify_ _ { modelSelectorOpen = true }
      "/agent" -> H.modify_ _ { agentSelectorOpen = true }
      "/share" -> handleAction (HandlePalette (Palette.Execute "session.share"))
      "/abort" -> handleAction (HandlePalette (Palette.Execute "session.abort"))
      "/compact" -> handleAction (HandlePalette (Palette.Execute "session.compact"))
      "/settings" -> H.modify_ _ { settingsOpen = true }
      _ -> pure unit
    Prompt.OpenModelSelector -> H.modify_ _ { modelSelectorOpen = true }
    Prompt.OpenAgentSelector -> H.modify_ _ { agentSelectorOpen = true }

  HandlePermission output -> case output of
    Permission.Reply id reply -> do
      state <- H.get
      void $ liftAff $ Client.replyPermission state.config id reply
      H.modify_ \s -> s { permissions = Array.filter (\p -> p.id /= id) s.permissions }

  HandleQuestion output -> case output of
    Question.Answer id answers -> do
      state <- H.get
      void $ liftAff $ Client.replyQuestion state.config id (map (\a -> { answer: a }) answers)
      H.modify_ \s -> s { questions = Array.filter (\q -> q.id /= id) s.questions }
    Question.Reject id -> do
      state <- H.get
      void $ liftAff $ Client.rejectQuestion state.config id
      H.modify_ \s -> s { questions = Array.filter (\q -> q.id /= id) s.questions }

  HandleModelSelector output -> case output of
    ModelSelector.Select m -> do
      liftEffect $ Storage.set "selectedModel" (m.providerID <> "/" <> m.modelID)
      H.modify_ _ { selectedModel = Just m, modelSelectorOpen = false }
    ModelSelector.Close -> H.modify_ _ { modelSelectorOpen = false }

  HandleAgentSelector output -> case output of
    AgentSelector.Select a -> do
      liftEffect $ Storage.set "selectedAgent" a
      H.modify_ _ { selectedAgent = a, agentSelectorOpen = false }
    AgentSelector.Close -> H.modify_ _ { agentSelectorOpen = false }

  HandlePalette output -> case output of
    Palette.Execute cmd -> do
      H.modify_ _ { paletteOpen = false }
      state <- H.get
      case cmd of
        "session.new" -> handleAction (HandleSidebar Sidebar.CreateSession)
        "session.abort" -> case state.active of
          Nothing -> pure unit
          Just sid -> void $ liftAff $ Client.abortSession state.config sid
        "session.share" -> case state.active of
          Nothing -> pure unit
          Just sid -> void $ liftAff $ Client.shareSession state.config sid
        "session.delete" -> case state.active of
          Nothing -> pure unit
          Just sid -> do
            void $ liftAff $ Client.deleteSession state.config sid
            H.modify_ \s -> s
              { sessions = Array.filter (\ses -> ses.id /= sid) s.sessions
              , active = Nothing
              }
        "session.compact" -> case state.active of
          Nothing -> pure unit
          Just sid -> void $ liftAff $ Client.summarizeSession state.config sid
        "session.revert" -> case state.active of
          Nothing -> pure unit
          Just sid -> void $ liftAff $ Client.revertSession state.config sid
        "model.switch" -> H.modify_ _ { modelSelectorOpen = true }
        "agent.switch" -> H.modify_ _ { agentSelectorOpen = true }
        "settings" -> H.modify_ _ { settingsOpen = true }
        _ -> pure unit
    Palette.Close -> H.modify_ _ { paletteOpen = false }

  HandleSettings output -> case output of
    Settings.Close -> H.modify_ _ { settingsOpen = false }

  HandleFileTree output -> case output of
    FileTree.Close -> H.modify_ _ { fileTreeOpen = false }

  HandleKeyboard cmd -> case cmd of
    Keyboard.OpenPalette -> H.modify_ _ { paletteOpen = true }
    Keyboard.NewSession -> handleAction (HandleSidebar Sidebar.CreateSession)
    Keyboard.ToggleSidebar -> handleAction ToggleSidebar
    Keyboard.ToggleThinking -> pure unit
    Keyboard.CloseModals -> do
      state <- H.get
      if state.settingsOpen then H.modify_ _ { settingsOpen = false }
      else if state.modelSelectorOpen then H.modify_ _ { modelSelectorOpen = false }
      else if state.agentSelectorOpen then H.modify_ _ { agentSelectorOpen = false }
      else if state.paletteOpen then H.modify_ _ { paletteOpen = false }
      else case state.active of
        Nothing -> pure unit
        Just sid -> void $ liftAff $ Client.abortSession state.config sid
    Keyboard.FocusPrompt -> pure unit
    Keyboard.ToggleFileTree -> handleAction ToggleFileTree

  DismissError -> H.modify_ \s -> s { errors = Array.drop 1 s.errors }
  ToggleFileTree -> H.modify_ \s -> s { fileTreeOpen = not s.fileTreeOpen }
  TogglePalette -> H.modify_ \s -> s { paletteOpen = not s.paletteOpen }
  ToggleSidebar -> H.modify_ \s -> s { sidebarVisible = not s.sidebarVisible }
  where
  loadMessages sid = do
    state <- H.get
    envelopes <- liftAff $ Client.listMessages state.config sid
    case envelopes of
      Left err -> liftEffect $ Console.log $ "Failed to load messages: " <> show err
      Right raw -> do
        let decoded = Array.mapMaybe decodeEnvelope raw
        let indexed = Map.fromFoldable $ map (\m -> Tuple m.info.id m) decoded
        H.modify_ \s -> s { messages = Map.union indexed s.messages }
  

decodeEnvelope :: Client.MessageEnvelope -> Maybe MessageWithParts
decodeEnvelope env = case decodeMessage env.info of
  Left _ -> Nothing
  Right msg -> Just { info: msg, parts: decodeParts env.parts }

decodeParts :: Array Json -> Array PartEntry
decodeParts = Array.mapMaybe \j -> case decodeJson j of
  Left _ -> Nothing
  Right p -> Just { id: extractPartId j, part: p }

extractPartId :: Json -> String
extractPartId json = case toObject json of
  Nothing -> ""
  Just obj -> case Object.lookup "id" obj of
    Just idJ -> case decodeJson idJ of
      Right s -> s
      Left _ -> ""
    Nothing -> ""

upsertPartById :: String -> Part -> Array PartEntry -> Array PartEntry
upsertPartById pid part parts =
  let entry = { id: pid, part }
      idx = Array.findIndex (\e -> e.id == pid) parts
  in case idx of
    Just i -> fromMaybe parts (Array.updateAt i entry parts)
    Nothing -> Array.snoc parts entry

streamPartToDOM :: String -> Part -> Effect.Effect Unit
streamPartToDOM partId = case _ of
  TextPart r -> Markdown.updateStreamElement partId (Markdown.parseMarkdown r.text)
  _ -> pure unit

parseServerUrl :: String -> { baseUrl :: String, port :: Int }
parseServerUrl url =
  let parts = Data.String.split (Data.String.Pattern ":") url
      len = Array.length parts
  in case len of
    3 ->
      let portStr = fromMaybe "4096" (Array.last parts)
          port = fromMaybe 4096 (Int.fromString portStr)
          base = Data.String.take (Data.String.length url - Data.String.length portStr - 1) url
      in { baseUrl: base, port }
    _ -> { baseUrl: url, port: 4096 }

extractProjectId :: Json -> String
extractProjectId json = case toObject json of
  Nothing -> ""
  Just obj -> case Object.lookup "id" obj of
    Just idJ -> case decodeJson idJ of
      Right s -> s
      Left _ -> ""
    Nothing -> ""
