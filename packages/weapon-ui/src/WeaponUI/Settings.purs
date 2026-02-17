module WeaponUI.Settings where

import Prelude

import Data.Argonaut (Json)
import Data.Argonaut.Core (toObject, toArray)
import Data.Argonaut.Decode.Decoders (decodeString)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as String
import Data.Tuple (Tuple(..))
import Effect.Aff.Class (class MonadAff, liftAff)
import Effect.Class (liftEffect)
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
import WeaponUI.Icon as Icon

type Provider =
  { id :: String
  , name :: String
  , env :: Array String
  , models :: Array { id :: String, name :: String }
  }

type Input =
  { open :: Boolean
  , config :: Config
  }

data Output = Close

data Tab = Providers | General

derive instance eqTab :: Eq Tab

data Action
  = Receive Input
  | Load
  | ClickOverlay
  | StopProp ME.MouseEvent
  | HandleKey KE.KeyboardEvent
  | SwitchTab Tab
  | ClickProvider String
  | UpdateKeyInput String
  | SubmitKey
  | CancelKeyInput
  | RemoveProvider String

type State =
  { open :: Boolean
  , config :: Config
  , tab :: Tab
  , providers :: Array Provider
  , connected :: Array String
  , loading :: Boolean
  , editing :: Maybe String
  , keyInput :: String
  , saving :: Boolean
  , message :: Maybe { text :: String, error :: Boolean }
  }

component :: forall q m. MonadAff m => H.Component q Input Output m
component = H.mkComponent
  { initialState: \input ->
      { open: input.open
      , config: input.config
      , tab: Providers
      , providers: []
      , connected: []
      , loading: false
      , editing: Nothing
      , keyInput: ""
      , saving: false
      , message: Nothing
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
            [ HP.class_ (H.ClassName "settings-panel")
            , HE.onClick \e -> StopProp e
            ]
            [ HH.div [ HP.class_ (H.ClassName "settings-header") ]
                [ HH.div [ HP.class_ (H.ClassName "settings-title") ]
                    [ HH.text "Settings" ]
                , HH.button [ HP.class_ (H.ClassName "settings-close"), HE.onClick \_ -> ClickOverlay ]
                    [ Icon.iconSm "x" ]
                ]
            , HH.div [ HP.class_ (H.ClassName "settings-tabs") ]
                [ tabBtn Providers "providers" state.tab
                , tabBtn General "general" state.tab
                ]
            , HH.div [ HP.class_ (H.ClassName "settings-body") ]
                [ case state.tab of
                    Providers -> renderProviders state
                    General -> renderGeneral state
                ]
            , case state.message of
                Nothing -> HH.text ""
                Just msg ->
                  HH.div [ HP.classes [ H.ClassName "settings-message", H.ClassName (if msg.error then "error" else "success") ] ]
                    [ HH.text msg.text ]
            ]
        ]
  where
  tabBtn tab label active =
    HH.button
      [ HP.classes $ map H.ClassName $ [ "settings-tab" ] <> if tab == active then [ "active" ] else []
      , HE.onClick \_ -> SwitchTab tab
      ]
      [ HH.text label ]

renderProviders :: forall m. State -> H.ComponentHTML Action () m
renderProviders state =
  HH.div [ HP.class_ (H.ClassName "settings-section") ]
    [ HH.div [ HP.class_ (H.ClassName "settings-section-desc") ]
        [ HH.text "Configure API keys for LLM providers" ]
    , if state.loading
        then HH.div [ HP.class_ (H.ClassName "settings-loading") ] [ HH.text "Loading providers..." ]
        else HH.div [ HP.class_ (H.ClassName "provider-list") ]
            (map (renderProvider state) state.providers)
    ]

renderProvider :: forall m. State -> Provider -> H.ComponentHTML Action () m
renderProvider state provider =
  let connected = Array.elem provider.id state.connected
      isEditing = state.editing == Just provider.id
  in HH.div [ HP.classes $ map H.ClassName $ [ "provider-item" ] <> if connected then [ "connected" ] else [] ]
      [ HH.div [ HP.class_ (H.ClassName "provider-row") ]
          [ HH.div [ HP.class_ (H.ClassName "provider-info") ]
              [ HH.div [ HP.class_ (H.ClassName "provider-name") ]
                  [ HH.text provider.name ]
              , HH.div [ HP.class_ (H.ClassName "provider-id") ]
                  [ HH.text provider.id ]
              ]
          , HH.div [ HP.class_ (H.ClassName "provider-status") ]
              [ HH.span [ HP.classes $ map H.ClassName $ [ "provider-badge" ] <> if connected then [ "connected" ] else [ "disconnected" ] ]
                  [ HH.text (if connected then "connected" else "no key") ]
              ]
          , if connected
              then HH.button [ HP.classes [ H.ClassName "btn", H.ClassName "btn-error" ], HE.onClick \_ -> RemoveProvider provider.id ]
                  [ HH.text "Remove" ]
              else HH.button [ HP.classes [ H.ClassName "btn", H.ClassName "btn-accent" ], HE.onClick \_ -> ClickProvider provider.id ]
                  [ HH.text "Add Key" ]
          ]
      , if isEditing
          then HH.div [ HP.class_ (H.ClassName "provider-key-form") ]
              [ HH.div [ HP.class_ (H.ClassName "provider-env-hint") ]
                  [ HH.text $ "env: " <> String.joinWith ", " provider.env ]
              , HH.div [ HP.class_ (H.ClassName "provider-key-row") ]
                  [ HH.input
                      [ HP.class_ (H.ClassName "provider-key-input")
                      , HP.placeholder "Paste API key..."
                      , HP.value state.keyInput
                      , HP.type_ HP.InputPassword
                      , HE.onValueInput UpdateKeyInput
                      , HE.onKeyDown HandleKey
                      , HP.autofocus true
                      ]
                  , HH.button
                      [ HP.classes [ H.ClassName "btn", H.ClassName "btn-accent" ]
                      , HE.onClick \_ -> SubmitKey
                      , HP.disabled (state.keyInput == "" || state.saving)
                      ]
                      [ HH.text (if state.saving then "Saving..." else "Save") ]
                  , HH.button [ HP.class_ (H.ClassName "btn"), HE.onClick \_ -> CancelKeyInput ]
                      [ HH.text "Cancel" ]
                  ]
              ]
          else HH.text ""
      , if not (Array.null provider.models) && connected
          then HH.div [ HP.class_ (H.ClassName "provider-models") ]
              [ HH.div [ HP.class_ (H.ClassName "provider-models-label") ]
                  [ HH.text $ show (Array.length provider.models) <> " models available" ]
              ]
          else HH.text ""
      ]

renderGeneral :: forall m. State -> H.ComponentHTML Action () m
renderGeneral state =
  HH.div [ HP.class_ (H.ClassName "settings-section") ]
    [ HH.div [ HP.class_ (H.ClassName "settings-section-desc") ]
        [ HH.text "General configuration" ]
    , HH.div [ HP.class_ (H.ClassName "settings-info-list") ]
        [ infoRow "server" (state.config.baseUrl <> ":" <> show state.config.port)
        , infoRow "directory" state.config.directory
        , infoRow "connected providers" (show (Array.length state.connected))
        , infoRow "total providers" (show (Array.length state.providers))
        ]
    , HH.div [ HP.class_ (H.ClassName "settings-hint") ]
        [ HH.text "Edit ~/.config/opencode/config.json for advanced settings" ]
    ]

infoRow :: forall w i. String -> String -> HH.HTML w i
infoRow label value =
  HH.div [ HP.class_ (H.ClassName "settings-info-row") ]
    [ HH.span [ HP.class_ (H.ClassName "settings-info-label") ] [ HH.text label ]
    , HH.span [ HP.class_ (H.ClassName "settings-info-value") ] [ HH.text value ]
    ]

handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> do
    H.modify_ _ { open = input.open, config = input.config }
    if input.open then handleAction Load else pure unit
  Load -> do
    H.modify_ _ { loading = true, message = Nothing, editing = Nothing, keyInput = "" }
    state <- H.get
    result <- liftAff $ Client.listProviders state.config
    case result of
      Left _ -> H.modify_ _ { loading = false, message = Just { text: "failed to load providers", error: true } }
      Right json -> do
        let parsed = parseProviderResponse json
        H.modify_ _ { providers = parsed.providers, connected = parsed.connected, loading = false }
  ClickOverlay -> H.raise Close
  StopProp me -> liftEffect $ Event.stopPropagation (ME.toEvent me)
  HandleKey ev
    | KE.key ev == "Escape" -> do
        state <- H.get
        case state.editing of
          Just _ -> handleAction CancelKeyInput
          Nothing -> H.raise Close
    | KE.key ev == "Enter" -> do
        state <- H.get
        if state.keyInput /= "" then handleAction SubmitKey else pure unit
    | otherwise -> pure unit
  SwitchTab tab -> H.modify_ _ { tab = tab, editing = Nothing, keyInput = "", message = Nothing }
  ClickProvider pid -> H.modify_ _ { editing = Just pid, keyInput = "", message = Nothing }
  UpdateKeyInput val -> H.modify_ _ { keyInput = val }
  SubmitKey -> do
    state <- H.get
    case state.editing of
      Nothing -> pure unit
      Just pid -> do
        H.modify_ _ { saving = true }
        result <- liftAff $ Client.setAuth state.config pid state.keyInput
        case result of
          Left _ -> H.modify_ _ { saving = false, message = Just { text: "failed to save key for " <> pid, error: true } }
          Right _ -> do
            H.modify_ _ { saving = false, editing = Nothing, keyInput = "", message = Just { text: pid <> " connected", error: false } }
            handleAction Load
  CancelKeyInput -> H.modify_ _ { editing = Nothing, keyInput = "" }
  RemoveProvider pid -> do
    state <- H.get
    result <- liftAff $ Client.removeAuth state.config pid
    case result of
      Left _ -> H.modify_ _ { message = Just { text: "failed to remove " <> pid, error: true } }
      Right _ -> do
        H.modify_ _ { message = Just { text: pid <> " disconnected", error: false } }
        handleAction Load

-- JSON parsing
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
    let env = case Object.lookup "env" obj of
          Just envJ -> case toArray envJ of
            Just items -> Array.mapMaybe (\j -> case decodeString j of
              Right s -> Just s
              Left _ -> Nothing) items
            Nothing -> []
          Nothing -> []
    let models = case Object.lookup "models" obj of
          Just modelsJ -> case toObject modelsJ of
            Just modelsObj -> Array.mapMaybe (\(Tuple mid _) -> Just { id: mid, name: mid }) (Object.toUnfoldable modelsObj)
            Nothing -> []
          Nothing -> []
    Just { id, name, env, models }
