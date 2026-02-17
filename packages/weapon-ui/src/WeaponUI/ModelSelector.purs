module WeaponUI.ModelSelector where

import Prelude

import Data.Argonaut (Json)
import Data.Argonaut.Core (toObject, toArray)
import Data.Argonaut.Decode.Decoders (decodeString)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
import Effect.Class (liftEffect)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Foreign.Object as Object
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Web.Event.Event as Event
import Web.UIEvent.KeyboardEvent as KE
import Web.UIEvent.MouseEvent as ME
import WeaponUI.Client as Client
import WeaponUI.Client (Config)

type Provider =
  { id :: String
  , name :: String
  , models :: Array { id :: String, name :: String }
  }

type Input =
  { open :: Boolean
  , config :: Config
  , current :: { providerID :: String, modelID :: String }
  }

data Output
  = Select { providerID :: String, modelID :: String }
  | Close

data Action
  = Receive Input
  | Load
  | UpdateFilter String
  | HandleKey KE.KeyboardEvent
  | ClickModel String String
  | ClickOverlay
  | StopProp ME.MouseEvent

type State =
  { open :: Boolean
  , config :: Config
  , current :: { providerID :: String, modelID :: String }
  , providers :: Array Provider
  , connected :: Array String
  , filter :: String
  , loading :: Boolean
  }

component :: forall q m. MonadAff m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { open: input.open
      , config: input.config
      , current: input.current
      , providers: []
      , connected: []
      , filter: ""
      , loading: false
      }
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
            [ HP.class_ (H.ClassName "palette-content model-selector")
            , HE.onClick \e -> StopProp e
            ]
            [ HH.input
                [ HP.class_ (H.ClassName "palette-input")
                , HP.placeholder "Search models..."
                , HP.value state.filter
                , HE.onValueInput UpdateFilter
                , HE.onKeyDown HandleKey
                , HP.autofocus true
                ]
            , HH.div [ HP.class_ (H.ClassName "palette-list") ]
                (if state.loading
                  then [ HH.div [ HP.class_ (H.ClassName "palette-empty") ] [ HH.text "Loading..." ] ]
                  else renderProviders state)
            ]
        ]

renderProviders :: forall m. State -> Array (H.ComponentHTML Action () m)
renderProviders state =
  let connectedProviders = Array.filter (\p -> Array.elem p.id state.connected) state.providers
      filtered = Array.concatMap (filterModels state.filter) connectedProviders
  in if Array.null filtered
    then [ HH.div [ HP.class_ (H.ClassName "palette-empty") ] [ HH.text "No matching models" ] ]
    else map renderModel filtered

filterModels :: String -> Provider -> Array { providerID :: String, providerName :: String, modelID :: String, modelName :: String }
filterModels f provider =
  let q = String.toLower f
      ms = Array.filter (\m ->
        f == "" ||
        String.contains (String.Pattern q) (String.toLower m.id) ||
        String.contains (String.Pattern q) (String.toLower m.name) ||
        String.contains (String.Pattern q) (String.toLower provider.name)
      ) provider.models
  in map (\m -> { providerID: provider.id, providerName: provider.name, modelID: m.id, modelName: m.name }) ms

renderModel :: forall m. { providerID :: String, providerName :: String, modelID :: String, modelName :: String } -> H.ComponentHTML Action () m
renderModel m =
  HH.button
    [ HP.class_ (H.ClassName "palette-item")
    , HE.onClick \_ -> ClickModel m.providerID m.modelID
    ]
    [ HH.span [ HP.class_ (H.ClassName "model-name") ] [ HH.text m.modelName ]
    , HH.span [ HP.class_ (H.ClassName "model-provider") ] [ HH.text m.providerName ]
    ]

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> do
    H.modify_ _ { open = input.open, config = input.config, current = input.current }
    if input.open then handleAction Load else pure unit
  Load -> do
    H.modify_ _ { loading = true }
    state <- H.get
    result <- liftAff $ Client.listProviders state.config
    case result of
      Left _ -> H.modify_ _ { loading = false }
      Right json -> do
        let parsed = parseProviderResponse json
        H.modify_ _ { providers = parsed.providers, connected = parsed.connected, loading = false }
  UpdateFilter f -> H.modify_ _ { filter = f }
  HandleKey ev
    | KE.key ev == "Escape" -> H.raise Close
    | otherwise -> pure unit
  ClickModel pid mid -> H.raise (Select { providerID: pid, modelID: mid })
  ClickOverlay -> H.raise Close
  StopProp me -> liftEffect $ Event.stopPropagation (ME.toEvent me)

type ProviderResponse = { providers :: Array Provider, connected :: Array String }

parseProviderResponse :: Json -> ProviderResponse
parseProviderResponse json = case toObject json of
  Nothing -> { providers: [], connected: [] }
  Just obj ->
    let connected = case Object.lookup "connected" obj of
          Just arr -> case toArray arr of
            Just items -> Array.mapMaybe (\j -> case decodeString j of
              Right s -> Just s
              Left _ -> Nothing) items
            Nothing -> []
          Nothing -> []
        providers = case Object.lookup "all" obj of
          Just arr -> case toArray arr of
            Just items -> Array.mapMaybe parseProvider items
            Nothing -> []
          Nothing -> []
    in { providers, connected }

parseProvider :: Json -> Maybe Provider
parseProvider json = case toObject json of
  Nothing -> Nothing
  Just obj -> do
    idJ <- Object.lookup "id" obj
    id <- case decodeString idJ of
      Right s -> Just s
      Left _ -> Nothing
    nameJ <- Object.lookup "name" obj
    name <- case decodeString nameJ of
      Right s -> Just s
      Left _ -> Nothing
    let models = case Object.lookup "models" obj of
          Just modelsJ -> case toObject modelsJ of
            Just modelsObj -> Array.mapMaybe (\(Tuple mid _) -> Just { id: mid, name: mid }) (Object.toUnfoldable modelsObj)
            Nothing -> []
          Nothing -> []
    Just { id, name, models }
