module WeaponUI.App where

import Prelude

import Data.Argonaut (Json, decodeJson)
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
import Weapon.Types (Config, Event(..), Message, MessageId, Part(..), PermissionRequest, Session, SessionId, Todo, defaultConfig, decodeMessage, textPrompt)
import Weapon.WebSocket as WS
import WeaponUI.Client as Client
import WeaponUI.Footer as Footer
import WeaponUI.Permission as Permission
import WeaponUI.Prompt as Prompt
import WeaponUI.Sidebar as Sidebar
import WeaponUI.Thread as Thread

type MessageWithParts =
  { info :: Message
  , parts :: Array Part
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
  , sessionStatus :: Map.Map SessionId String
  , todos :: Array Todo
  , cost :: Number
  , tokens :: Int
  , mode :: String
  , eventSource :: Maybe WS.EventSource
  }

data Action
  = Initialize
  | HandleEvent Event
  | HandleSidebar Sidebar.Output
  | HandlePrompt Prompt.Output
  | HandlePermission Permission.Output

type Slots =
  ( sidebar :: forall q. H.Slot q Sidebar.Output Unit
  , thread :: forall q. H.Slot q Void Unit
  , prompt :: forall q. H.Slot q Prompt.Output Unit
  , permission :: forall q. H.Slot q Permission.Output Unit
  , footer :: forall q. H.Slot q Void Unit
  )

_sidebar = Proxy :: Proxy "sidebar"
_thread = Proxy :: Proxy "thread"
_prompt = Proxy :: Proxy "prompt"
_permission = Proxy :: Proxy "permission"
_footer = Proxy :: Proxy "footer"

component :: forall q i o m. MonadAff m => H.Component q i o m
component = H.mkComponent
  { initialState: \_ ->
      { config: defaultConfig
      , connection: Disconnected
      , version: ""
      , sessions: []
      , active: Nothing
      , messages: Map.empty
      , permissions: []
      , sessionStatus: Map.empty
      , todos: []
      , cost: 0.0
      , tokens: 0
      , mode: "LOCKED"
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
    , case Array.head state.permissions of
        Nothing -> HH.text ""
        Just _ -> HH.slot _permission unit Permission.component state.permissions HandlePermission
    , HH.slot _footer unit Footer.component footerInput absurd
    ]
  where
  sidebarInput =
    { sessions: Array.sortBy (\a b -> compare b.time.updated a.time.updated) state.sessions
    , active: state.active
    , status: state.sessionStatus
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
    , tokens: state.tokens
    , mode: state.mode
    }
  activeMessages = case state.active of
    Nothing -> []
    Just sid ->
      Array.sortBy (\a b -> compare a.info.time.created b.info.time.created)
        $ Array.filter (\m -> m.info.sessionID == sid)
        $ foldMap (\(Tuple _ v) -> [v]) (Map.toUnfoldable state.messages :: Array (Tuple MessageId MessageWithParts))

handleAction :: forall o m. MonadAff m => Action -> H.HalogenM State Action Slots o m Unit
handleAction = case _ of
  Initialize -> do
    state <- H.get
    result <- liftAff $ Client.healthCheck state.config
    case result of
      Left err -> liftEffect $ Console.log $ "Health check failed: " <> show err
      Right health -> H.modify_ _ { version = health.version }
    sessions <- liftAff $ Client.listSessions state.config
    case sessions of
      Left err -> liftEffect $ Console.log $ "Failed to list sessions: " <> show err
      Right s -> do
        H.modify_ _ { sessions = s, active = _.id <$> Array.head s }
        case Array.head s of
          Nothing -> pure unit
          Just first -> do
            envelopes <- liftAff $ Client.listMessages state.config first.id
            case envelopes of
              Left _ -> pure unit
              Right raw -> do
                let decoded = Array.mapMaybe decodeEnvelope raw
                let indexed = Map.fromFoldable $ map (\m -> Tuple m.info.id m) decoded
                H.modify_ \st -> st { messages = Map.union indexed st.messages }
    H.modify_ _ { connection = Connecting }
    es <- liftAff $ WS.connect state.config Nothing
    H.modify_ _ { eventSource = Just es }
    { emitter, listener } <- liftEffect HS.create
    liftEffect $ WS.subscribe es
      { onEvent: \evt -> HS.notify listener (HandleEvent evt)
      , onError: \err -> Console.log $ "SSE error: " <> err
      , onOpen: HS.notify listener (HandleEvent ServerConnected)
      }
    void $ H.subscribe emitter

  HandleEvent evt -> case evt of
    ServerConnected ->
      H.modify_ _ { connection = Connected }

    SessionCreated r ->
      H.modify_ \s -> s { sessions = Array.snoc s.sessions r.info }

    SessionUpdated r ->
      H.modify_ \s -> s { sessions = map (\ses -> if ses.id == r.info.id then r.info else ses) s.sessions }

    SessionDeleted r ->
      H.modify_ \s -> s
        { sessions = Array.filter (\ses -> ses.id /= r.sessionID) s.sessions
        , active = if s.active == Just r.sessionID then Nothing else s.active
        }

    SessionStatus r ->
      H.modify_ \s -> s { sessionStatus = Map.insert r.sessionID r.status s.sessionStatus }

    SessionIdle r ->
      H.modify_ \s -> s { sessionStatus = Map.insert r.sessionID "idle" s.sessionStatus }

    SessionError _ -> pure unit

    MessageUpdated r ->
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
        }

    MessageRemoved r ->
      H.modify_ \s -> s { messages = Map.delete r.messageID s.messages }

    MessagePartUpdated r ->
      H.modify_ \s -> s
        { messages = Map.alter
            (\existing -> case existing of
              Nothing -> Nothing
              Just m -> Just m { parts = upsertPart r.partIndex r.part m.parts }
            )
            r.messageID
            s.messages
        }

    MessagePartRemoved r ->
      H.modify_ \s -> s
        { messages = Map.alter
            (\existing -> case existing of
              Nothing -> Nothing
              Just m -> Just m { parts = removePart r.partIndex m.parts }
            )
            r.messageID
            s.messages
        }

    PermissionAsked r ->
      H.modify_ \s -> s { permissions = s.permissions <> r.permissions }

    PermissionReplied _ ->
      H.modify_ _ { permissions = [] }

    QuestionAsked _ -> pure unit
    QuestionReplied _ -> pure unit
    QuestionRejected _ -> pure unit

    TodoUpdated r ->
      H.modify_ _ { todos = r.todos }

    ProjectUpdated _ -> pure unit
    UnknownEvent _ -> pure unit

  HandleSidebar output -> case output of
    Sidebar.SelectSession sid -> do
      H.modify_ _ { active = Just sid }
      state <- H.get
      envelopes <- liftAff $ Client.listMessages state.config sid
      case envelopes of
        Left err -> liftEffect $ Console.log $ "Failed to load messages: " <> show err
        Right raw -> do
          let decoded = Array.mapMaybe decodeEnvelope raw
          let indexed = Map.fromFoldable $ map (\m -> Tuple m.info.id m) decoded
          H.modify_ \s -> s { messages = Map.union indexed s.messages }

    Sidebar.CreateSession -> do
      state <- H.get
      result <- liftAff $ Client.createSession state.config
      case result of
        Left err -> liftEffect $ Console.log $ "Failed to create session: " <> show err
        Right session -> H.modify_ \s -> s
          { sessions = Array.snoc s.sessions session
          , active = Just session.id
          }

  HandlePrompt output -> case output of
    Prompt.Send text -> do
      state <- H.get
      case state.active of
        Nothing -> pure unit
        Just sid -> void $ liftAff $ Client.sendPrompt state.config sid (textPrompt text)

  HandlePermission output -> case output of
    Permission.Reply id reply -> do
      state <- H.get
      void $ liftAff $ Client.replyPermission state.config id reply
      H.modify_ \s -> s { permissions = Array.filter (\p -> p.id /= id) s.permissions }

decodeEnvelope :: Client.MessageEnvelope -> Maybe MessageWithParts
decodeEnvelope env = case decodeMessage env.info of
  Left _ -> Nothing
  Right msg -> Just { info: msg, parts: decodeParts env.parts }

decodeParts :: Array Json -> Array Part
decodeParts = Array.mapMaybe \j -> case decodeJson j of
  Left _ -> Nothing
  Right p -> Just p

upsertPart :: Int -> Part -> Array Part -> Array Part
upsertPart idx part parts =
  if idx < Array.length parts
    then fromMaybe parts (Array.updateAt idx part parts)
    else parts <> Array.replicate (idx - Array.length parts) (TextPart { text: "" }) <> [part]

removePart :: Int -> Array Part -> Array Part
removePart idx parts = fromMaybe parts (Array.deleteAt idx parts)
