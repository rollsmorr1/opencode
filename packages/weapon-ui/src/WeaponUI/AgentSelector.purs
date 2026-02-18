module WeaponUI.AgentSelector where

import Prelude

import Data.Argonaut (Json)
import Data.Argonaut.Core (toArray, toObject)
import Data.Argonaut.Decode.Decoders (decodeString)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event as Event
import Web.UIEvent.MouseEvent as ME
import WeaponUI.Client as Client
import WeaponUI.Client (Config)

type Agent =
  { name :: String
  , description :: String
  }

type Input =
  { open :: Boolean
  , config :: Config
  , current :: String
  }

data Output
  = Select String
  | Close

data Action
  = Receive Input
  | Load
  | ClickAgent String
  | ClickOverlay
  | StopProp ME.MouseEvent

type State =
  { open :: Boolean
  , config :: Config
  , current :: String
  , agents :: Array Agent
  }

component :: forall q m. MonadAff m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { open: input.open, config: input.config, current: input.current, agents: [] }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state
  | not state.open = HH.text ""
  | otherwise =
      HH.div [ HP.class_ (H.ClassName "dialog-overlay"), HE.onClick \_ -> ClickOverlay ]
        [ HH.div
            [ HP.class_ (H.ClassName "palette-content")
            , HE.onClick \e -> StopProp e
            ]
            [ HH.div [ HP.class_ (H.ClassName "palette-header") ] [ HH.text "Select Agent" ]
            , HH.div [ HP.class_ (H.ClassName "palette-list") ]
                (map renderAgent state.agents)
            ]
        ]

renderAgent :: forall m. Agent -> H.ComponentHTML Action () m
renderAgent agent =
  HH.button
    [ HP.class_ (H.ClassName "palette-item")
    , HE.onClick \_ -> ClickAgent agent.name
    ]
    [ HH.span [ HP.class_ (H.ClassName "palette-label") ] [ HH.text agent.name ]
    , HH.span [ HP.class_ (H.ClassName "model-provider") ] [ HH.text agent.description ]
    ]

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> do
    H.modify_ _ { open = input.open, config = input.config, current = input.current }
    if input.open then handleAction Load else pure unit
  Load -> do
    state <- H.get
    result <- liftAff $ Client.listAgents state.config
    case result of
      Left _ -> pure unit
      Right json -> H.modify_ _ { agents = parseAgents json }
  ClickAgent name -> H.raise (Select name)
  ClickOverlay -> H.raise Close
  StopProp me -> liftEffect $ Event.stopPropagation (ME.toEvent me)

parseAgents :: Json -> Array Agent
parseAgents json = case toArray json of
  Nothing -> []
  Just items -> Array.mapMaybe parseAgent items

parseAgent :: Json -> Maybe Agent
parseAgent json = case toObject json of
  Nothing -> Nothing
  Just obj -> do
    nameJ <- Object.lookup "name" obj
    name <- case decodeString nameJ of
      Right s -> Just s
      Left _ -> Nothing
    let description = case Object.lookup "description" obj of
          Just d -> case decodeString d of
            Right s -> s
            Left _ -> ""
          Nothing -> ""
    let mode = case Object.lookup "mode" obj of
          Just m -> case decodeString m of
            Right s -> s
            Left _ -> ""
          Nothing -> ""
    let hidden = case Object.lookup "hidden" obj of
          Just _ -> true
          Nothing -> false
    if mode == "subagent" || hidden then Nothing
    else Just { name, description }
