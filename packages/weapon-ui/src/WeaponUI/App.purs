module WeaponUI.App where

import Prelude

import Data.Argonaut (Json, decodeJson, stringify)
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
import Weapon.Types (Event(..), Message, MessageId, Part(..), PermissionRequest, Question, Session, SessionId, Todo, TokenUsage, decodeMessage, textPrompt)
import WeaponUI.Client (Config)
import Weapon.WebSocket as WS
import Web.Event.EventTarget as ET
import Web.HTML (window)
import Web.HTML.Window as Window
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.KeyboardEvent.EventTypes as KET
import WeaponUI.AgentSelector as AgentSelector
import WeaponUI.Client as Client
import WeaponUI.CommandPalette as Palette
import WeaponUI.Keyboard as Keyboard
import WeaponUI.Footer as Footer
import WeaponUI.InfoPanel as InfoPanel
import WeaponUI.ModelSelector as ModelSelector
import WeaponUI.Permission as Permission
import WeaponUI.Prompt as Prompt
import WeaponUI.Question as Question
import WeaponUI.Sidebar as Sidebar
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
  | HandleKeyboard Keyboard.Command
  | TogglePalette

type Slots =
  ( sidebar :: forall q. H.Slot q Sidebar.Output Unit
  , thread :: forall q. H.Slot q Void Unit
  , prompt :: forall q. H.Slot q Prompt.Output Unit
  , permission :: forall q. H.Slot q Permission.Output Unit
  , question :: forall q. H.Slot q Question.Output Unit
  , palette :: forall q. H.Slot q Palette.Output Unit
  , modelSelector :: forall q. H.Slot q ModelSelector.Output Unit
  , agentSelector :: forall q. H.Slot q AgentSelector.Output Unit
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
  HH.div [ HP.class_ (H.ClassName "layout") ]
    [ HH.slot _sidebar unit Sidebar.component sidebarInput HandleSidebar
    , HH.div [ HP.class_ (H.ClassName "thread") ]
        [ HH.slot _thread unit Thread.component threadInput absurd
        , HH.slot _prompt unit Prompt.component promptInput HandlePrompt
        ]
    , HH.slot _infoPanel unit InfoPanel.component infoPanelInput absurd
    , case Array.head state.permissions of
        Nothing -> HH.text ""
        Just _ -> HH.slot _permission unit Permission.component state.permissions HandlePermission
    , case Array.head state.questions of
        Nothing -> HH.text ""
        Just _ -> HH.slot _question unit Question.component state.questions HandleQuestion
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
    { sessions: Array.sortBy (\a b -> compare b.time.updated a.time.updated) state.sessions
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
    , turnCost: state.turnCost
    , mode: state.mode
    , permissions: Array.length state.permissions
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
    state <- H.get
    result <- liftAff $ Client.healthCheck state.config
    case result of
      Left err -> liftEffect $ Console.log $ "Health check failed: " <> show err
      Right health -> H.modify_ _ { version = health.version }
    paths <- liftAff $ Client.getPaths state.config
    case paths of
      Left _ -> pure unit
      Right p -> H.modify_ \s -> s
        { directory = p.worktree
        , config = s.config { directory = p.worktree }
        }
    fresh <- H.get
    sessions <- liftAff $ Client.listSessions fresh.config
    case sessions of
      Left err -> liftEffect $ Console.log $ "Failed to list sessions: " <> show err
      Right s -> do
        H.modify_ _ { sessions = s, active = _.id <$> Array.head s }
        case Array.head s of
          Nothing -> pure unit
          Just first -> loadMessages first.id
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

    MessagePartUpdated r ->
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
      loadMessages sid

    Sidebar.CreateSession -> do
      state <- H.get
      result <- liftAff $ Client.createSession state.config
      case result of
        Left err -> liftEffect $ Console.log $ "Failed to create session: " <> show err
        Right session -> H.modify_ \s -> s
          { sessions = Array.snoc s.sessions session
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

    Sidebar.RenameSession _ -> pure unit
    Sidebar.ExportSession _ -> pure unit

  HandlePrompt output -> case output of
    Prompt.Send text -> do
      state <- H.get
      case state.active of
        Nothing -> pure unit
        Just sid -> void $ liftAff $ Client.sendPromptFull state.config sid
          { parts: [ { type: "text", text } ]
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
    ModelSelector.Select m -> H.modify_ _ { selectedModel = Just m, modelSelectorOpen = false }
    ModelSelector.Close -> H.modify_ _ { modelSelectorOpen = false }

  HandleAgentSelector output -> case output of
    AgentSelector.Select a -> H.modify_ _ { selectedAgent = a, agentSelectorOpen = false }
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
        _ -> pure unit
    Palette.Close -> H.modify_ _ { paletteOpen = false }

  HandleKeyboard cmd -> case cmd of
    Keyboard.OpenPalette -> H.modify_ _ { paletteOpen = true }
    Keyboard.NewSession -> handleAction (HandleSidebar Sidebar.CreateSession)
    Keyboard.ToggleSidebar -> pure unit
    Keyboard.ToggleThinking -> pure unit
    Keyboard.Abort -> do
      state <- H.get
      case state.active of
        Nothing -> pure unit
        Just sid -> void $ liftAff $ Client.abortSession state.config sid

  TogglePalette -> H.modify_ \s -> s { paletteOpen = not s.paletteOpen }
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
