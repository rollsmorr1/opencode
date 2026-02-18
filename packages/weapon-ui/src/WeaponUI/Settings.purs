module WeaponUI.Settings where

import Prelude

import Data.Argonaut (Json)
import Data.Argonaut.Core (toObject, toArray)
import Data.Argonaut.Decode.Decoders (decodeString)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Maybe (Maybe(..))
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
  , version :: String
  }

data Output = Close

data Section = General | Providers | Shortcuts | About

derive instance eqSection :: Eq Section

data Action
  = Receive Input
  | Load
  | ClickOverlay
  | StopProp ME.MouseEvent
  | HandleKey KE.KeyboardEvent
  | SwitchSection Section
  | ClickProvider String
  | UpdateKeyInput String
  | SubmitKey
  | CancelKeyInput
  | RemoveProvider String

type State =
  { open :: Boolean
  , config :: Config
  , version :: String
  , section :: Section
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
      , version: input.version
      , section: General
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
            [ HH.div [ HP.class_ (H.ClassName "settings-layout") ]
                [ renderNav state
                , renderContent state
                ]
            ]
        ]

renderNav :: forall m. State -> H.ComponentHTML Action () m
renderNav state =
  HH.div [ HP.class_ (H.ClassName "settings-nav") ]
    [ HH.div [ HP.class_ (H.ClassName "settings-nav-header") ]
        [ HH.span [ HP.class_ (H.ClassName "settings-nav-title") ] [ HH.text "Settings" ] ]
    , HH.div [ HP.class_ (H.ClassName "settings-nav-items") ]
        [ navItem General "settings" "General" state.section
        , navItem Providers "zap" "Providers" state.section
        , navItem Shortcuts "keyboard" "Shortcuts" state.section
        , navItem About "info" "About" state.section
        ]
    , HH.div [ HP.class_ (H.ClassName "settings-nav-footer") ]
        [ if state.version /= ""
            then HH.span [ HP.class_ (H.ClassName "settings-nav-version") ] [ HH.text ("v" <> state.version) ]
            else HH.text ""
        ]
    ]
  where
  navItem section iconName label active =
    HH.button
      [ HP.classes $ map H.ClassName $ [ "settings-nav-item" ] <> if section == active then [ "active" ] else []
      , HE.onClick \_ -> SwitchSection section
      ]
      [ Icon.iconSm iconName
      , HH.span [] [ HH.text label ]
      ]

renderContent :: forall m. State -> H.ComponentHTML Action () m
renderContent state =
  HH.div [ HP.class_ (H.ClassName "settings-content") ]
    [ HH.div [ HP.class_ (H.ClassName "settings-content-header") ]
        [ HH.div [ HP.class_ (H.ClassName "settings-content-title") ] [ HH.text sectionTitle ]
        , HH.button [ HP.class_ (H.ClassName "settings-close"), HE.onClick \_ -> ClickOverlay ]
            [ Icon.iconSm "x" ]
        ]
    , HH.div [ HP.class_ (H.ClassName "settings-content-body") ]
        [ case state.section of
            General -> renderGeneral state
            Providers -> renderProviders state
            Shortcuts -> renderShortcuts
            About -> renderAbout state
        ]
    , case state.message of
        Nothing -> HH.text ""
        Just msg ->
          HH.div [ HP.classes [ H.ClassName "settings-toast", H.ClassName (if msg.error then "error" else "success") ] ]
            [ HH.text msg.text ]
    ]
  where
  sectionTitle = case state.section of
    General -> "General"
    Providers -> "Providers"
    Shortcuts -> "Keyboard Shortcuts"
    About -> "About"

-- General section
renderGeneral :: forall m. State -> H.ComponentHTML Action () m
renderGeneral state =
  HH.div [ HP.class_ (H.ClassName "settings-section") ]
    [ settingsGroup "Connection"
        [ infoRow "Server" (state.config.baseUrl <> ":" <> show state.config.port)
        , infoRow "Status" (show (Array.length state.connected) <> " of " <> show (Array.length state.providers) <> " providers connected")
        ]
    , settingsGroup "Project"
        [ infoRow "Directory" state.config.directory
        ]
    , HH.div [ HP.class_ (H.ClassName "settings-hint") ]
        [ HH.text "Edit "
        , HH.span [ HP.class_ (H.ClassName "settings-hint-path") ] [ HH.text "~/.config/opencode/config.json" ]
        , HH.text " for advanced configuration"
        ]
    ]

-- Providers section
renderProviders :: forall m. State -> H.ComponentHTML Action () m
renderProviders state =
  HH.div [ HP.class_ (H.ClassName "settings-section") ]
    [ HH.div [ HP.class_ (H.ClassName "settings-section-desc") ]
        [ HH.text "Manage API keys for LLM providers. Keys are stored locally and never sent to third parties." ]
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
              , HH.div [ HP.class_ (H.ClassName "provider-meta") ]
                  [ HH.span [ HP.class_ (H.ClassName "provider-id") ] [ HH.text provider.id ]
                  , if connected && not (Array.null provider.models)
                      then HH.span [ HP.class_ (H.ClassName "provider-model-count") ]
                          [ HH.text $ show (Array.length provider.models) <> " models" ]
                      else HH.text ""
                  ]
              ]
          , HH.div [ HP.class_ (H.ClassName "provider-actions") ]
              [ HH.span [ HP.classes $ map H.ClassName $ [ "provider-badge" ] <> if connected then [ "connected" ] else [ "disconnected" ] ]
                  [ HH.text (if connected then "connected" else "no key") ]
              , if connected
                  then HH.button [ HP.classes [ H.ClassName "settings-btn", H.ClassName "settings-btn-danger" ], HE.onClick \_ -> RemoveProvider provider.id ]
                      [ HH.text "Remove" ]
                  else HH.button [ HP.classes [ H.ClassName "settings-btn", H.ClassName "settings-btn-primary" ], HE.onClick \_ -> ClickProvider provider.id ]
                      [ HH.text "Add Key" ]
              ]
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
                      [ HP.classes [ H.ClassName "settings-btn", H.ClassName "settings-btn-primary" ]
                      , HE.onClick \_ -> SubmitKey
                      , HP.disabled (state.keyInput == "" || state.saving)
                      ]
                      [ HH.text (if state.saving then "Saving..." else "Save") ]
                  , HH.button [ HP.class_ (H.ClassName "settings-btn"), HE.onClick \_ -> CancelKeyInput ]
                      [ HH.text "Cancel" ]
                  ]
              ]
          else HH.text ""
      ]

-- Shortcuts section
renderShortcuts :: forall m. H.ComponentHTML Action () m
renderShortcuts =
  HH.div [ HP.class_ (H.ClassName "settings-section") ]
    [ settingsGroup "Navigation"
        [ shortcutRow "Command Palette" "Ctrl+K"
        , shortcutRow "New Session" "Ctrl+N"
        , shortcutRow "Toggle Sidebar" "Ctrl+B"
        , shortcutRow "Toggle File Tree" "Ctrl+E"
        ]
    , settingsGroup "Session"
        [ shortcutRow "Send Message" "Enter"
        , shortcutRow "New Line" "Shift+Enter"
        , shortcutRow "Abort / Close" "Escape"
        ]
    , settingsGroup "Prompt"
        [ shortcutRow "Switch Model" "/model"
        , shortcutRow "Switch Agent" "/agent"
        , shortcutRow "Open Settings" "/settings"
        , shortcutRow "Share Session" "/share"
        ]
    ]

-- About section
renderAbout :: forall m. State -> H.ComponentHTML Action () m
renderAbout state =
  HH.div [ HP.class_ (H.ClassName "settings-section") ]
    [ settingsGroup "Application"
        [ infoRow "Version" (if state.version /= "" then "v" <> state.version else "unknown")
        , infoRow "Server" (state.config.baseUrl <> ":" <> show state.config.port)
        , infoRow "UI" "weapon-ui (PureScript/Halogen)"
        ]
    , settingsGroup "Statistics"
        [ infoRow "Providers" (show (Array.length state.providers))
        , infoRow "Connected" (show (Array.length state.connected))
        , infoRow "Models" (show (Array.foldl (\acc p -> acc + Array.length p.models) 0 state.providers))
        ]
    ]

-- Shared helpers
settingsGroup :: forall m. String -> Array (H.ComponentHTML Action () m) -> H.ComponentHTML Action () m
settingsGroup label rows =
  HH.div [ HP.class_ (H.ClassName "settings-group") ]
    [ HH.div [ HP.class_ (H.ClassName "settings-group-label") ] [ HH.text label ]
    , HH.div [ HP.class_ (H.ClassName "settings-group-rows") ] rows
    ]

infoRow :: forall m. String -> String -> H.ComponentHTML Action () m
infoRow label value =
  HH.div [ HP.class_ (H.ClassName "settings-row") ]
    [ HH.span [ HP.class_ (H.ClassName "settings-row-label") ] [ HH.text label ]
    , HH.span [ HP.class_ (H.ClassName "settings-row-value") ] [ HH.text value ]
    ]

shortcutRow :: forall m. String -> String -> H.ComponentHTML Action () m
shortcutRow label keys =
  HH.div [ HP.class_ (H.ClassName "settings-row") ]
    [ HH.span [ HP.class_ (H.ClassName "settings-row-label") ] [ HH.text label ]
    , HH.span [ HP.class_ (H.ClassName "settings-row-kbd") ] [ HH.kbd [] [ HH.text keys ] ]
    ]

-- Action handler
handleAction :: forall m. MonadAff m => Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive input -> do
    H.modify_ _ { open = input.open, config = input.config, version = input.version }
    if input.open then handleAction Load else pure unit
  Load -> do
    H.modify_ _ { loading = true, message = Nothing, editing = Nothing, keyInput = "" }
    state <- H.get
    result <- liftAff $ Client.listProviders state.config
    case result of
      Left _ -> H.modify_ _ { loading = false, message = Just { text: "Failed to load providers", error: true } }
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
  SwitchSection section -> H.modify_ _ { section = section, editing = Nothing, keyInput = "", message = Nothing }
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
          Left _ -> H.modify_ _ { saving = false, message = Just { text: "Failed to save key for " <> pid, error: true } }
          Right _ -> do
            H.modify_ _ { saving = false, editing = Nothing, keyInput = "", message = Just { text: pid <> " connected", error: false } }
            handleAction Load
  CancelKeyInput -> H.modify_ _ { editing = Nothing, keyInput = "" }
  RemoveProvider pid -> do
    state <- H.get
    result <- liftAff $ Client.removeAuth state.config pid
    case result of
      Left _ -> H.modify_ _ { message = Just { text: "Failed to remove " <> pid, error: true } }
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
