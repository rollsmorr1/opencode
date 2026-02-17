module WeaponUI.ProjectBar where

import Prelude

import Data.Argonaut (Json)
import Data.Argonaut.Core (toArray, toObject)
import Data.Argonaut.Decode.Decoders (decodeString)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Data.String as String
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import WeaponUI.Client as Client
import WeaponUI.Client (Config)

type Project =
  { id :: String
  , worktree :: String
  , name :: String
  , letter :: String
  }

type Input =
  { config :: Config
  , active :: Maybe String
  }

data Output = SelectProject { id :: String, worktree :: String }

data Action
  = Receive Input
  | Load
  | ClickProject String String

type State =
  { config :: Config
  , active :: Maybe String
  , projects :: Array Project
  }

component :: forall q m. MonadAff m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { config: input.config
      , active: input.active
      , projects: []
      }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      , initialize = Just Load
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.div [ HP.class_ (H.ClassName "project-bar") ]
    [ HH.div [ HP.class_ (H.ClassName "project-icons") ]
        (map renderProject state.projects)
    ]
  where
  renderProject proj =
    HH.button
      [ HP.classes $ map H.ClassName $
          [ "project-icon" ] <> if state.active == Just proj.id then [ "active" ] else []
      , HE.onClick \_ -> ClickProject proj.id proj.worktree
      , HP.title proj.worktree
      ]
      [ HH.text proj.letter ]

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> H.modify_ _ { config = input.config, active = input.active }
  Load -> do
    state <- H.get
    result <- liftAff $ Client.listProjects state.config
    case result of
      Left _ -> pure unit
      Right json -> H.modify_ _ { projects = parseProjects json }
  ClickProject id worktree -> H.raise (SelectProject { id, worktree })

parseProjects :: Json -> Array Project
parseProjects json = case toArray json of
  Nothing -> []
  Just items -> Array.mapMaybe parseProject items

parseProject :: Json -> Maybe Project
parseProject json = case toObject json of
  Nothing -> Nothing
  Just obj -> do
    idJ <- Object.lookup "id" obj
    id <- case decodeString idJ of
      Right s -> Just s
      Left _ -> Nothing
    worktreeJ <- Object.lookup "worktree" obj
    worktree <- case decodeString worktreeJ of
      Right s -> Just s
      Left _ -> Nothing
    if id == "global" then Nothing
    else Just
      { id
      , worktree
      , name: lastSegment worktree
      , letter: String.toUpper (String.take 1 (lastSegment worktree))
      }

lastSegment :: String -> String
lastSegment s = go s
  where
  go str = case String.indexOf (String.Pattern "/") str of
    Just i -> go (String.drop (i + 1) str)
    Nothing -> str
