module WeaponUI.Client
  ( listSessions
  , getSession
  , createSession
  , deleteSession
  , listMessages
  , sendPrompt
  , abortSession
  , replyPermission
  , replyQuestion
  , healthCheck
  , getConfig
  , request
  , ApiError(..)
  , MessageEnvelope
  ) where

import Prelude

import Affjax.Web as Affjax
import Affjax (defaultRequest, printError)
import Affjax.RequestBody as RequestBody
import Affjax.RequestHeader (RequestHeader(..))
import Affjax.ResponseFormat as ResponseFormat
import Affjax.StatusCode (StatusCode(..))
import Data.Argonaut (class DecodeJson, Json, decodeJson, encodeJson, printJsonDecodeError)
import Data.Bifunctor (lmap)
import Data.Either (Either(..))
import Data.HTTP.Method (Method(..))
import Data.Maybe (Maybe(..))
import Data.MediaType (MediaType(..))
import Effect.Aff (Aff)
import Weapon.Types (Config, PromptInput, Session, SessionId(..), configUrl)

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
listSessions cfg = request cfg GET "/session" Nothing

getSession :: Config -> SessionId -> Aff (Either ApiError Session)
getSession cfg (SessionId sid) = request cfg GET ("/session/" <> sid) Nothing

createSession :: Config -> Aff (Either ApiError Session)
createSession cfg = request cfg POST "/session" Nothing

deleteSession :: Config -> SessionId -> Aff (Either ApiError Unit)
deleteSession cfg (SessionId sid) = request cfg DELETE ("/session/" <> sid) Nothing

listMessages :: Config -> SessionId -> Aff (Either ApiError (Array MessageEnvelope))
listMessages cfg (SessionId sid) =
  request cfg GET ("/session/" <> sid <> "/message") Nothing

sendPrompt :: Config -> SessionId -> PromptInput -> Aff (Either ApiError Unit)
sendPrompt cfg (SessionId sid) prompt =
  request cfg POST ("/session/" <> sid <> "/prompt_async") (Just $ RequestBody.json $ encodeJson prompt)

abortSession :: Config -> SessionId -> Aff (Either ApiError Unit)
abortSession cfg (SessionId sid) =
  request cfg POST ("/session/" <> sid <> "/abort") Nothing

replyPermission :: Config -> String -> String -> Aff (Either ApiError Unit)
replyPermission cfg id reply =
  request cfg POST ("/permission/" <> id <> "/reply") (Just $ RequestBody.json $ encodeJson { reply })

replyQuestion :: Config -> String -> Array { answer :: String } -> Aff (Either ApiError Unit)
replyQuestion cfg id answers =
  request cfg POST ("/question/" <> id <> "/reply") (Just $ RequestBody.json $ encodeJson { answers })

healthCheck :: Config -> Aff (Either ApiError { healthy :: Boolean, version :: String })
healthCheck cfg = request cfg GET "/global/health" Nothing

getConfig :: Config -> Aff (Either ApiError { directory :: String })
getConfig cfg = request cfg GET "/global/config" Nothing

request
  :: forall a
   . DecodeJson a
  => Config
  -> Method
  -> String
  -> Maybe RequestBody.RequestBody
  -> Aff (Either ApiError a)
request cfg method path body = do
  result <- Affjax.request defaultRequest
    { method = Left method
    , url = configUrl cfg <> path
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
