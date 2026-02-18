module WeaponUI.Client
  ( listSessions
  , getSession
  , createSession
  , deleteSession
  , updateSession
  , listMessages
  , sendPrompt
  , sendPromptFull
  , FullPrompt
  , abortSession
  , shareSession
  , summarizeSession
  , revertSession
  , replyPermission
  , replyQuestion
  , rejectQuestion
  , setAuth
  , removeAuth
  , getGlobalConfig
  , updateGlobalConfig
  , listProjects
  , getCurrentProject
  , listAgents
  , listProviders
  , healthCheck
  , getConfig
  , getPaths
  , listFiles
  , getTodos
  , getDiffs
  , getSessionStatuses
  , request
  , ApiError(..)
  , MessageEnvelope
  , Config
  ) where

import Prelude

import Affjax.Web as Affjax
import Affjax (defaultRequest, printError)
import Data.Array as Array
import Affjax.RequestBody as RequestBody
import Affjax.RequestHeader (RequestHeader(..))
import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Data.Argonaut (class DecodeJson, Json, decodeJson, encodeJson, printJsonDecodeError)
import Data.Argonaut.Core (fromObject)
import Data.String as String
import Data.Tuple (Tuple(..))
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Maybe (Maybe(..))
import Data.MediaType (MediaType(..))
import Effect.Aff (Aff)
import Foreign.Object as Object
import Weapon.Types (PromptInput, Session, SessionId(..), decodeSession)

type Config =
  { baseUrl :: String
  , port :: Int
  , directory :: String
  }

data ApiError
  = NetworkError String
  | DecodeError String
  | HttpError Int String
  | ServerError String

instance Show ApiError where
  show (NetworkError e) = "NetworkError: " <> e
  show (DecodeError e) = "DecodeError: " <> e
  show (HttpError code msg) = "HttpError " <> show code <> ": " <> msg
  show (ServerError e) = "ServerError: " <> e

type MessageEnvelope =
  { info :: Json
  , parts :: Array Json
  }

listSessions :: Config -> Aff (Either ApiError (Array Session))
listSessions cfg = do
  result <- request cfg GET "/session" Nothing
  pure $ case (result :: Either ApiError (Array Json)) of
    Left err -> Left err
    Right jsons -> Right $ Array.mapMaybe (\j -> case decodeSession j of
      Left _ -> Nothing
      Right s -> Just s) jsons

getSession :: Config -> SessionId -> Aff (Either ApiError Session)
getSession cfg (SessionId sid) = do
  result <- request cfg GET ("/session/" <> sid) Nothing
  pure $ case (result :: Either ApiError Json) of
    Left err -> Left err
    Right json -> case decodeSession json of
      Left err -> Left (DecodeError (printJsonDecodeError err))
      Right s -> Right s

createSession :: Config -> Aff (Either ApiError Session)
createSession cfg = do
  result <- request cfg POST "/session" (Just $ RequestBody.json $ encodeJson {})
  pure $ case (result :: Either ApiError Json) of
    Left err -> Left err
    Right json -> case decodeSession json of
      Left err -> Left (DecodeError (printJsonDecodeError err))
      Right session -> Right session

deleteSession :: Config -> SessionId -> Aff (Either ApiError Unit)
deleteSession cfg (SessionId sid) = request cfg DELETE ("/session/" <> sid) Nothing

updateSession :: Config -> SessionId -> { title :: String } -> Aff (Either ApiError Unit)
updateSession cfg (SessionId sid) body =
  request cfg PATCH ("/session/" <> sid) (Just $ RequestBody.json $ encodeJson body)

listMessages :: Config -> SessionId -> Aff (Either ApiError (Array MessageEnvelope))
listMessages cfg (SessionId sid) =
  request cfg GET ("/session/" <> sid <> "/message") Nothing

type FullPrompt =
  { parts :: Array Json
  , model :: Maybe { providerID :: String, modelID :: String }
  , agent :: Maybe String
  }

sendPrompt :: Config -> SessionId -> PromptInput -> Aff (Either ApiError Unit)
sendPrompt cfg (SessionId sid) prompt =
  request cfg POST ("/session/" <> sid <> "/prompt_async") (Just $ RequestBody.json $ encodeJson prompt)

sendPromptFull :: Config -> SessionId -> FullPrompt -> Aff (Either ApiError Unit)
sendPromptFull cfg (SessionId sid) prompt =
  let obj = Object.fromFoldable $
        [ Tuple "parts" (encodeJson prompt.parts) ]
        <> case prompt.model of
             Just m -> [ Tuple "model" (encodeJson m) ]
             Nothing -> []
        <> case prompt.agent of
             Just a -> [ Tuple "agent" (encodeJson a) ]
             Nothing -> []
  in request cfg POST ("/session/" <> sid <> "/prompt_async") (Just $ RequestBody.json $ fromObject obj)

abortSession :: Config -> SessionId -> Aff (Either ApiError Unit)
abortSession cfg (SessionId sid) =
  request cfg POST ("/session/" <> sid <> "/abort") Nothing

shareSession :: Config -> SessionId -> Aff (Either ApiError Unit)
shareSession cfg (SessionId sid) =
  request cfg POST ("/session/" <> sid <> "/share") Nothing

summarizeSession :: Config -> SessionId -> Aff (Either ApiError Unit)
summarizeSession cfg (SessionId sid) =
  request cfg POST ("/session/" <> sid <> "/summarize") Nothing

revertSession :: Config -> SessionId -> Aff (Either ApiError Unit)
revertSession cfg (SessionId sid) =
  request cfg POST ("/session/" <> sid <> "/revert") Nothing

replyPermission :: Config -> String -> String -> Aff (Either ApiError Unit)
replyPermission cfg id reply =
  request cfg POST ("/permission/" <> id <> "/reply") (Just $ RequestBody.json $ encodeJson { reply })

replyQuestion :: Config -> String -> Array (Array String) -> Aff (Either ApiError Unit)
replyQuestion cfg id answers =
  request cfg POST ("/question/" <> id <> "/reply") (Just $ RequestBody.json $ encodeJson { answers })

rejectQuestion :: Config -> String -> Aff (Either ApiError Unit)
rejectQuestion cfg id =
  request cfg POST ("/question/" <> id <> "/reject") Nothing

setAuth :: Config -> String -> String -> Aff (Either ApiError Unit)
setAuth cfg providerID key =
  request cfg PUT ("/auth/" <> providerID) (Just $ RequestBody.json $ encodeJson { type: "api", key })

removeAuth :: Config -> String -> Aff (Either ApiError Unit)
removeAuth cfg providerID =
  request cfg DELETE ("/auth/" <> providerID) Nothing

getGlobalConfig :: Config -> Aff (Either ApiError Json)
getGlobalConfig cfg = request cfg GET "/global/config" Nothing

updateGlobalConfig :: Config -> Json -> Aff (Either ApiError Unit)
updateGlobalConfig cfg body =
  request cfg PATCH "/global/config" (Just $ RequestBody.json body)

listProjects :: Config -> Aff (Either ApiError Json)
listProjects cfg = request cfg GET "/project" Nothing

getCurrentProject :: Config -> Aff (Either ApiError Json)
getCurrentProject cfg = request cfg GET "/project/current" Nothing

listAgents :: Config -> Aff (Either ApiError Json)
listAgents cfg = request cfg GET "/agent" Nothing

listProviders :: Config -> Aff (Either ApiError Json)
listProviders cfg = request cfg GET "/provider" Nothing

healthCheck :: Config -> Aff (Either ApiError { healthy :: Boolean, version :: String })
healthCheck cfg = request cfg GET "/global/health" Nothing

getConfig :: Config -> Aff (Either ApiError Json)
getConfig cfg = request cfg GET "/global/config" Nothing

getPaths :: Config -> Aff (Either ApiError { worktree :: String, directory :: String })
getPaths cfg = request cfg GET "/path" Nothing

listFiles :: Config -> String -> Aff (Either ApiError Json)
listFiles cfg filePath = request cfg GET ("/file?path=" <> filePath) Nothing

getTodos :: Config -> SessionId -> Aff (Either ApiError (Array Json))
getTodos cfg (SessionId sid) =
  request cfg GET ("/session/" <> sid <> "/todo") Nothing

getDiffs :: Config -> SessionId -> Aff (Either ApiError (Array Json))
getDiffs cfg (SessionId sid) =
  request cfg GET ("/session/" <> sid <> "/diff") Nothing

getSessionStatuses :: Config -> Aff (Either ApiError Json)
getSessionStatuses cfg = request cfg GET "/session/status" Nothing

request
  :: forall a
   . DecodeJson a
  => Config
  -> Method
  -> String
  -> Maybe RequestBody.RequestBody
  -> Aff (Either ApiError a)
request cfg method path body = do
  let sep = if String.contains (String.Pattern "?") path then "&" else "?"
  let base = cfg.baseUrl <> ":" <> show cfg.port
  let url = base <> path <> sep <> "directory=" <> cfg.directory
  result <- Affjax.request defaultRequest
    { method = Left method
    , url = url
    , responseFormat = ResponseFormat.json
    , content = body
    , headers = [ ContentType (MediaType "application/json") ]
    }
  pure $ case result of
    Left err -> Left (NetworkError $ printError err)
    Right response -> do
      let (StatusCode code) = response.status
      if code >= 200 && code < 300
        then lmap (DecodeError <<< printJsonDecodeError) $ decodeJson response.body
        else Left $ HttpError code ""
