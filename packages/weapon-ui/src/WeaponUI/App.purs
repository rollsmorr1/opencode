module WeaponUI.App where

import Prelude

import Data.Argonaut (Json, decodeJson, encodeJson, stringify)
import Data.Argonaut.Core (toObject)
import Foreign.Object as Object
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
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
import Data.Argonaut.Decode.Decoders (decodeString) as ArgDec
import Weapon.Types (Event(..), FileDiff, Message, MessageId, Part(..), PermissionRequest, Question, Session, SessionId(..), Todo, TokenUsage, decodeFileDiff, decodeMessage, decodeTodo, textPrompt)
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

import WeaponUI.Icon as Icon
import WeaponUI.Keyboard as Keyboard
import WeaponUI.Footer as Footer

import WeaponUI.Markdown as Markdown
import WeaponUI.ModelSelector as ModelSelector
import WeaponUI.Permission as Permission
import WeaponUI.Prompt as Prompt
import WeaponUI.Question as Question
import WeaponUI.RightPanel as RightPanel
import WeaponUI.Settings as Settings
import WeaponUI.ProjectBar as ProjectBar
import WeaponUI.Resize as Resize
import WeaponUI.Sidebar as Sidebar
import WeaponUI.Splash as Splash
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
  , sessionIndex :: Map.Map SessionId (Array MessageId)
  , cachedActiveMessages :: Array MessageWithParts
  , permissions :: Map.Map SessionId (Array PermissionRequest)
  , questions :: Map.Map SessionId (Array Question)
  , sessionStatus :: Map.Map SessionId String
  , todos :: Map.Map SessionId (Array Todo)
  , diffs :: Map.Map SessionId (Array FileDiff)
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
  , projects :: Array ProjectBar.Project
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
  | HandleRightPanel RightPanel.Output
  | HandleKeyboard Keyboard.Command
  | DismissError
  | OpenProject String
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
  , rightPanel :: forall q. H.Slot q RightPanel.Output Unit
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
_rightPanel = Proxy :: Proxy "rightPanel"
_infoPanel = Proxy :: Proxy "infoPanel"
_footer = Proxy :: Proxy "footer"

computeActiveMessages :: Maybe SessionId -> Map.Map SessionId (Array MessageId) -> Map.Map MessageId MessageWithParts -> Array MessageWithParts
computeActiveMessages Nothing _ _ = []
computeActiveMessages (Just sid) index messages =
  let ids = fromMaybe [] (Map.lookup sid index)
  in Array.sortBy (\a b -> compare a.info.time.created b.info.time.created)
    $ Array.mapMaybe (\mid -> Map.lookup mid messages) ids

refreshActiveMessages :: forall o m. H.HalogenM State Action Slots o m Unit
refreshActiveMessages = do
  state <- H.get
  let newCached = computeActiveMessages state.active state.sessionIndex state.messages
  H.modify_ _ { cachedActiveMessages = newCached }

indexMessage :: MessageId -> SessionId -> Map.Map SessionId (Array MessageId) -> Map.Map SessionId (Array MessageId)
indexMessage mid sid index =
  let existing = fromMaybe [] (Map.lookup sid index)
  in if Array.any (_ == mid) existing then index
     else Map.insert sid (Array.snoc existing mid) index

unindexMessage :: MessageId -> Map.Map SessionId (Array MessageId) -> Map.Map SessionId (Array MessageId)
unindexMessage mid index = map (Array.filter (_ /= mid)) index

component :: forall q i o m. MonadAff m => H.Component q i o m
component = H.mkComponent
  { initialState: \_ ->
      { config: { baseUrl: "http://localhost", port: 4096, directory: "" }
      , connection: Disconnected
      , version: ""
      , sessions: []
      , active: Nothing
      , messages: Map.empty
      , sessionIndex: Map.empty
      , cachedActiveMessages: []
      , permissions: Map.empty
      , questions: Map.empty
      , sessionStatus: Map.empty
      , todos: Map.empty
      , diffs: Map.empty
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
      , fileTreeOpen: true
      , projects: []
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
  let showTree = state.fileTreeOpen && state.active /= Nothing
  in HH.div [ HP.classes (map H.ClassName $ ["layout"] <> (if state.sidebarVisible then [] else ["sidebar-collapsed"]) <> (if showTree then ["filetree-open"] else [])) ]
    [ HH.div [ HP.class_ (H.ClassName "titlebar") ]
        [ HH.div [ HP.class_ (H.ClassName "titlebar-left") ]
            [ HH.button [ HP.class_ (H.ClassName "titlebar-btn"), HE.onClick \_ -> TogglePalette ]
                [ Icon.icon "menu" ]
            , HH.button [ HP.classes (map H.ClassName $ ["titlebar-btn"] <> if state.sidebarVisible then ["active"] else []), HE.onClick \_ -> ToggleSidebar ]
                [ Icon.icon "panel-left" ]
            , if state.active /= Nothing
                then HH.button [ HP.classes (map H.ClassName $ ["titlebar-btn"] <> if state.fileTreeOpen then ["active"] else []), HE.onClick \_ -> ToggleFileTree ]
                    [ Icon.icon "panel-right" ]
                else HH.text ""
            , HH.button [ HP.class_ (H.ClassName "titlebar-btn"), HE.onClick \_ -> HandlePalette (Palette.Execute "settings") ]
                [ Icon.icon "settings" ]
            ]
        , HH.div [ HP.class_ (H.ClassName "titlebar-center") ] []
        , HH.div [ HP.class_ (H.ClassName "titlebar-right") ] []
        ]
    , HH.slot _sidebar unit Sidebar.component sidebarInput HandleSidebar
    , if state.sidebarVisible
        then HH.div [ HP.class_ (H.ClassName "resize-handle resize-handle-sidebar") ] []
        else HH.text ""
    , case state.active of
        Nothing ->
          HH.div [ HP.class_ (H.ClassName "welcome") ]
            [ HH.div [ HP.class_ (H.ClassName "welcome-inner") ]
                [ HH.div [ HP.class_ (H.ClassName "welcome-title") ] [ HH.text "OmegaCode" ]
                , HH.div [ HP.class_ (H.ClassName "welcome-subtitle") ] [ HH.text "AI Coding Agent" ]
                , HH.button
                    [ HP.class_ (H.ClassName "welcome-open-btn")
                    , HE.onClick \_ -> HandleSidebar Sidebar.CreateSession
                    ]
                    [ Icon.icon "folder", HH.text "Open project" ]
                , if Array.null state.projects then HH.text ""
                  else HH.div [ HP.class_ (H.ClassName "welcome-projects") ]
                    [ HH.div [ HP.class_ (H.ClassName "welcome-projects-label") ] [ HH.text "Recent projects" ]
                    , HH.div [ HP.class_ (H.ClassName "welcome-projects-list") ]
                        (map (\proj ->
                          HH.button
                            [ HP.class_ (H.ClassName "welcome-project-item")
                            , HE.onClick \_ -> OpenProject proj.worktree
                            ]
                            [ HH.span [ HP.class_ (H.ClassName "welcome-project-name") ] [ HH.text proj.name ]
                            , HH.span [ HP.class_ (H.ClassName "welcome-project-dir") ] [ HH.text proj.worktree ]
                            ]
                        ) state.projects)
                    ]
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
            , if Array.null activePerms then HH.text ""
              else HH.slot _permission unit Permission.component activePerms HandlePermission
            , if Array.null activeQuestions then HH.text ""
              else HH.slot _question unit Question.component activeQuestions HandleQuestion
            , HH.slot _prompt unit Prompt.component promptInput HandlePrompt
            ]
    , case Array.head state.errors of
        Nothing -> HH.text ""
        Just err -> HH.div [ HP.class_ (H.ClassName "error-toast") ]
          [ HH.span [ HP.class_ (H.ClassName "error-toast-text") ] [ HH.text err.error ]
          , HH.button [ HP.class_ (H.ClassName "error-toast-dismiss"), HE.onClick \_ -> DismissError ] [ HH.text "x" ]
          ]
    , HH.slot _settings unit Settings.component { open: state.settingsOpen, config: state.config, version: state.version } HandleSettings
    , if showTree
        then HH.div [ HP.class_ (H.ClassName "resize-handle resize-handle-right") ] []
        else HH.text ""
    , HH.slot _rightPanel unit RightPanel.component
        { open: showTree
        , config: state.config
        , diffs: fromMaybe [] (state.active >>= \sid -> Map.lookup sid state.diffs)
        , tokens: state.tokens
        , cost: state.cost
        , turnCost: state.turnCost
        , model: case state.selectedModel of
            Just m -> m.providerID <> "/" <> m.modelID
            Nothing -> ""
        , agent: state.selectedAgent
        , directory: state.directory
        , messages: state.cachedActiveMessages # map \m -> { role: m.info.role, parts: m.parts # map \p -> { part: p.part } }
        } HandleRightPanel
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
    }
  threadInput =
    { messages: activeMessages
    , allMessages: state.messages
    , sessionIndex: state.sessionIndex
    , sessionStatus: state.sessionStatus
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
    , tokens: state.tokens
    , config: state.config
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
    , turnCost: state.turnCost
    , mode: if state.mode == "" then Data.String.toUpper state.selectedAgent else state.mode
    , permissions: Array.length activePerms
    , directory: state.directory
    }
  activePerms = case state.active of
    Nothing -> []
    Just sid -> fromMaybe [] (Map.lookup sid state.permissions)
  activeQuestions = case state.active of
    Nothing -> []
    Just sid -> fromMaybe [] (Map.lookup sid state.questions)
  activeMessages = state.cachedActiveMessages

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
    projResult <- liftAff $ Client.listProjects fresh.config
    case projResult of
      Left _ -> pure unit
      Right json -> H.modify_ _ { projects = ProjectBar.parseProjects json }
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
      Just m -> case Data.String.indexOf (Data.String.Pattern "/") m of
        Just idx -> do
          let providerID = Data.String.take idx m
              modelID = Data.String.drop (idx + 1) m
          liftEffect $ Console.log $ "Restoring model: providerID=" <> providerID <> " modelID=" <> modelID
          H.modify_ _ { selectedModel = Just { providerID, modelID } }
        Nothing -> liftEffect $ Console.log $ "Invalid model format (no slash): " <> m
      Nothing -> liftEffect $ Console.log "No saved model found"
    case savedAgent of
      Just a -> do
        liftEffect $ Console.log $ "Restoring agent: " <> a
        H.modify_ _ { selectedAgent = a }
      Nothing -> liftEffect $ Console.log "No saved agent found"
    savedSidebar <- liftEffect $ Storage.get "sidebarVisible"
    savedFileTree <- liftEffect $ Storage.get "fileTreeOpen"
    case savedSidebar of
      Just "false" -> H.modify_ _ { sidebarVisible = false }
      _ -> pure unit
    case savedFileTree of
      Just "false" -> H.modify_ _ { fileTreeOpen = false }
      _ -> pure unit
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
    savedSidebarW <- liftEffect $ Storage.get "sidebarWidth"
    savedRightW <- liftEffect $ Storage.get "rightPanelWidth"
    liftEffect do
      case savedSidebarW of
        Just w -> Resize.setCssVar "--sidebar-width" w
        Nothing -> pure unit
      case savedRightW of
        Just w -> Resize.setCssVar "--right-panel-width" w
        Nothing -> pure unit
      void $ Resize.initResize ".resize-handle-sidebar"
        { cssVar: "--sidebar-width", direction: "left", min: 180, max: 400
        , onEnd: \v -> Storage.set "sidebarWidth" v
        }
      void $ Resize.initResize ".resize-handle-right"
        { cssVar: "--right-panel-width", direction: "right", min: 200, max: 500
        , onEnd: \v -> Storage.set "rightPanelWidth" v
        }
    statusResult <- liftAff $ Client.getSessionStatuses fresh.config
    case statusResult of
      Left _ -> pure unit
      Right json -> case toObject json of
        Nothing -> pure unit
        Just obj -> do
          let entries = Array.mapMaybe (\(Tuple k v) ->
                case toObject v of
                  Just so -> case Object.lookup "type" so of
                    Just t -> case ArgDec.decodeString t of
                      Right status -> Just (Tuple (SessionId k) status)
                      Left _ -> Nothing
                    Nothing -> Nothing
                  Nothing -> Nothing
                ) (Object.toUnfoldable obj)
          H.modify_ \s -> s { sessionStatus = Array.foldl (\acc (Tuple k v) -> Map.insert k v acc) s.sessionStatus entries }
    liftEffect Splash.dismiss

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
      state <- H.get
      let prev = case Map.lookup r.info.id state.messages of
            Just m -> fromMaybe 0.0 m.info.cost
            Nothing -> 0.0
          delta = fromMaybe 0.0 r.info.cost - prev
      H.modify_ \s -> s
        { messages = Map.alter
            (\existing -> Just $ case existing of
              Nothing -> { info: r.info, parts: [] }
              Just m -> m { info = r.info }
            )
            r.info.id
            s.messages
        , sessionIndex = indexMessage r.info.id r.info.sessionID s.sessionIndex
        , cost = s.cost + delta
        , turnCost = s.turnCost + delta
        , tokens = case r.info.tokens of
            Just t -> Just t
            Nothing -> s.tokens
        , mode = case r.info.mode of
            Just m -> m
            Nothing -> s.mode
        }
      refreshActiveMessages

    MessageRemoved r -> do
      H.modify_ \s -> s
        { messages = Map.delete r.messageID s.messages
        , sessionIndex = unindexMessage r.messageID s.sessionIndex
        }
      refreshActiveMessages

    MessagePartUpdated r -> do
      liftEffect $ streamPartToDOM r.partId r.part
      case r.part of
        TextPart _ -> do
          state <- H.get
          let exists = case Map.lookup r.messageID state.messages of
                Just m -> Array.any (\e -> e.id == r.partId) m.parts
                Nothing -> false
          when (not exists) do
            H.modify_ \s -> s
              { messages = Map.alter
                  (\existing -> case existing of
                    Nothing -> Nothing
                    Just m -> Just m { parts = upsertPartById r.partId r.part m.parts }
                  )
                  r.messageID
                  s.messages
              }
            refreshActiveMessages
        _ -> do
          H.modify_ \s -> s
            { messages = Map.alter
                (\existing -> case existing of
                  Nothing -> Nothing
                  Just m -> Just m { parts = upsertPartById r.partId r.part m.parts }
                )
                r.messageID
                s.messages
            }
          refreshActiveMessages

    MessagePartRemoved r -> do
      H.modify_ \s -> s
        { messages = Map.alter
            (\existing -> case existing of
              Nothing -> Nothing
              Just m -> Just m { parts = fromMaybe m.parts (Array.deleteAt r.partIndex m.parts) }
            )
            r.messageID
            s.messages
        }
      refreshActiveMessages

    PermissionAsked r ->
      H.modify_ \s -> s
        { permissions = Map.alter
            (\existing -> Just $ fromMaybe [] existing <> r.permissions)
            r.sessionID
            s.permissions
        }

    PermissionReplied r ->
      H.modify_ \s -> s { permissions = Map.delete r.sessionID s.permissions }

    QuestionAsked r ->
      H.modify_ \s -> s
        { questions = Map.alter
            (\existing -> Just $ Array.snoc (fromMaybe [] existing) r.question)
            r.sessionID
            s.questions
        }

    QuestionReplied r ->
      H.modify_ \s -> s { questions = Map.delete r.sessionID s.questions }

    QuestionRejected r ->
      H.modify_ \s -> s { questions = Map.delete r.sessionID s.questions }

    TodoUpdated r ->
      H.modify_ \s -> s { todos = Map.insert r.sessionID r.todos s.todos }

    SessionDiff r ->
      H.modify_ \s -> s { diffs = Map.insert r.sessionID r.diff s.diffs }

    ProjectUpdated _ -> pure unit
    UnknownEvent _ -> pure unit

  HandleSidebar output -> case output of
    Sidebar.SelectSession sid -> do
      liftEffect Markdown.clearStreamBuffer
      H.modify_ _ { active = Just sid }
      refreshActiveMessages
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
    Sidebar.OpenSettings -> H.modify_ _ { settingsOpen = true }

  HandlePrompt output -> case output of
    Prompt.Send text images mentions urlMentions -> do
      state <- H.get
      case state.active of
        Nothing -> pure unit
        Just sid -> do
          let fileParts = map (\m -> encodeJson { type: "file", path: m.path }) mentions
              urlParts = map (\u -> encodeJson { type: "url", url: u.url }) urlMentions
              -- Send images as file parts with mime type extracted from dataUrl
              imageParts = Array.mapWithIndex (\i img ->
                let mime = extractMimeFromDataUrl img.dataUrl
                    ext = if Data.String.contains (Data.String.Pattern "png") mime then ".png" else ".jpg"
                    filename = "pasted-image-" <> show (i + 1) <> ext
                in encodeJson { type: "file", mime, url: img.dataUrl, filename }) images
              textWithMentions = if Array.null mentions && Array.null urlMentions then text
                else text <> "\n\n" <>
                  (if Array.null mentions then "" else "[Referenced files: " <> Data.String.joinWith ", " (map (\m -> "@" <> m.path) mentions) <> "]") <>
                  (if Array.null urlMentions then "" else (if Array.null mentions then "" else "\n") <> "[Referenced URLs: " <> Data.String.joinWith ", " (map (\u -> u.url) urlMentions) <> "]")
          void $ liftAff $ Client.sendPromptFull state.config sid
            { parts: [ encodeJson { type: "text", text: textWithMentions } ] <> imageParts <> fileParts <> urlParts
            , model: state.selectedModel
            , agent: Just state.selectedAgent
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
      H.modify_ \s -> s
        { permissions = map (Array.filter (\p -> p.id /= id)) s.permissions }

  HandleQuestion output -> case output of
    Question.Answer id answers -> do
      state <- H.get
      void $ liftAff $ Client.replyQuestion state.config id [answers]
      H.modify_ \s -> s
        { questions = map (Array.filter (\q -> q.id /= id)) s.questions }
    Question.Reject id -> do
      state <- H.get
      void $ liftAff $ Client.rejectQuestion state.config id
      H.modify_ \s -> s
        { questions = map (Array.filter (\q -> q.id /= id)) s.questions }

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

  HandleRightPanel output -> case output of
    RightPanel.Close -> H.modify_ _ { fileTreeOpen = false }

  HandleKeyboard cmd -> case cmd of
    Keyboard.OpenPalette -> H.modify_ _ { paletteOpen = true }
    Keyboard.NewSession -> handleAction (HandleSidebar Sidebar.CreateSession)
    Keyboard.ToggleSidebar -> handleAction ToggleSidebar
    Keyboard.CloseModals -> do
      state <- H.get
      if state.settingsOpen then H.modify_ _ { settingsOpen = false }
      else if state.modelSelectorOpen then H.modify_ _ { modelSelectorOpen = false }
      else if state.agentSelectorOpen then H.modify_ _ { agentSelectorOpen = false }
      else if state.paletteOpen then H.modify_ _ { paletteOpen = false }
      else case state.active of
        Nothing -> pure unit
        Just sid -> void $ liftAff $ Client.abortSession state.config sid
    Keyboard.ToggleFileTree -> handleAction ToggleFileTree

  OpenProject dir -> do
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

  DismissError -> H.modify_ \s -> s { errors = Array.drop 1 s.errors }
  ToggleFileTree -> do
    H.modify_ \s -> s { fileTreeOpen = not s.fileTreeOpen }
    state <- H.get
    liftEffect $ Storage.set "fileTreeOpen" (if state.fileTreeOpen then "true" else "false")
  TogglePalette -> H.modify_ \s -> s { paletteOpen = not s.paletteOpen }
  ToggleSidebar -> do
    H.modify_ \s -> s { sidebarVisible = not s.sidebarVisible }
    state <- H.get
    liftEffect $ Storage.set "sidebarVisible" (if state.sidebarVisible then "true" else "false")
  where
  loadMessages sid = do
    state <- H.get
    envelopes <- liftAff $ Client.listMessages state.config sid
    case envelopes of
      Left err -> liftEffect $ Console.log $ "Failed to load messages: " <> show err
      Right raw -> do
        let decoded = Array.mapMaybe decodeEnvelope raw
        let indexed = Map.fromFoldable $ map (\m -> Tuple m.info.id m) decoded
        let newIndex = Array.foldl (\acc m -> indexMessage m.info.id m.info.sessionID acc) state.sessionIndex decoded
        let totalCost = Array.foldl (\acc m -> acc + fromMaybe 0.0 m.info.cost) 0.0 decoded
        let reversed = Array.reverse decoded
        let lastTokens = Array.findMap (\m -> m.info.tokens) reversed
        let lastMode = Array.findMap (\m -> m.info.mode) reversed
        H.modify_ \s -> s
          { messages = Map.union indexed s.messages
          , sessionIndex = newIndex
          , cost = totalCost
          , turnCost = 0.0
          , tokens = case lastTokens of
              Just t -> Just t
              Nothing -> s.tokens
          , mode = fromMaybe s.mode lastMode
          }
        refreshActiveMessages
        liftEffect $ for_ decoded \msg ->
          for_ msg.parts \entry ->
            streamPartToDOM entry.id entry.part
    loadTodos sid
    loadDiffs sid

  loadTodos sid = do
    state <- H.get
    result <- liftAff $ Client.getTodos state.config sid
    case result of
      Left _ -> pure unit
      Right raw ->
        let todos = Array.mapMaybe (\j -> case decodeTodo j of
              Right t -> Just t
              Left _ -> Nothing) raw
        in H.modify_ \s -> s { todos = Map.insert sid todos s.todos }

  loadDiffs sid = do
    state <- H.get
    result <- liftAff $ Client.getDiffs state.config sid
    case result of
      Left _ -> pure unit
      Right raw ->
        let diffs = Array.mapMaybe (\j -> case decodeFileDiff j of
              Right d -> Just d
              Left _ -> Nothing) raw
        in H.modify_ \s -> s { diffs = Map.insert sid diffs s.diffs }
  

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
    Nothing -> insertSorted entry parts
  where
  -- Insert entry at correct position to maintain sorted order by ID
  insertSorted e arr =
    let insertIdx = Array.length $ Array.takeWhile (\x -> x.id < e.id) arr
    in fromMaybe (Array.snoc arr e) (Array.insertAt insertIdx e arr)

streamPartToDOM :: String -> Part -> Effect.Effect Unit
streamPartToDOM partId = case _ of
  TextPart r -> Markdown.updateStreamElement partId r.text
  ToolPart r -> do
    let get key = case toObject r.input of
          Nothing -> ""
          Just obj -> case Object.lookup key obj of
            Just v -> case ArgDec.decodeString v of
              Right s -> s
              Left _ -> ""
            Nothing -> ""
    case r.tool of
      "read" -> Markdown.updateToolStreamElement r.id "path" (get "filePath")
      "edit" -> Markdown.updateToolStreamElement r.id "path" (get "filePath")
      "multiedit" -> Markdown.updateToolStreamElement r.id "path" (get "filePath")
      "write" -> Markdown.updateToolStreamElement r.id "path" (get "filePath")
      "bash" -> do
        let cmd = get "command"
            desc = get "description"
        Markdown.updateToolStreamElement r.id "cmd" (if desc /= "" && desc /= cmd then desc else cmd)
      "grep" -> Markdown.updateToolStreamElement r.id "pattern" ("\"" <> get "pattern" <> "\"")
      "find" -> Markdown.updateToolStreamElement r.id "pattern" ("\"" <> get "pattern" <> "\"")
      "codesearch" -> Markdown.updateToolStreamElement r.id "pattern" ("\"" <> get "pattern" <> "\"")
      _ -> pure unit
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

-- Extract mime type from data URL like "data:image/png;base64,..."
extractMimeFromDataUrl :: String -> String
extractMimeFromDataUrl dataUrl =
  let prefix = "data:"
      afterData = Data.String.drop (Data.String.length prefix) dataUrl
      parts = Data.String.split (Data.String.Pattern ";") afterData
  in fromMaybe "image/png" (Array.head parts)

extractProjectId :: Json -> String
extractProjectId json = case toObject json of
  Nothing -> ""
  Just obj -> case Object.lookup "id" obj of
    Just idJ -> case decodeJson idJ of
      Right s -> s
      Left _ -> ""
    Nothing -> ""
