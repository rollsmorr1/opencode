module WeaponUI.Permission where

import Prelude

import Data.Argonaut (stringify)
import Data.Maybe (Maybe(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Weapon.Types (PermissionRequest)
import WeaponUI.Icon as Icon

type Input = Array PermissionRequest

data Output = Reply String String

data Action
  = Receive Input
  | ClickAllow String
  | ClickAlways String
  | ClickDeny String

type State = { permissions :: Array PermissionRequest }

component :: forall q m. H.Component q Input Output m
component = H.mkComponent
  { initialState: \perms -> { permissions: perms }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.div [ HP.class_ (H.ClassName "inline-permissions") ]
    (map renderPerm state.permissions)

renderPerm :: forall m. PermissionRequest -> H.ComponentHTML Action () m
renderPerm perm =
  HH.div [ HP.class_ (H.ClassName "inline-permission") ]
    [ HH.div [ HP.class_ (H.ClassName "inline-permission-header") ]
        [ HH.span [ HP.class_ (H.ClassName "inline-permission-icon") ] [ Icon.iconSm "zap" ]
        , HH.span [ HP.class_ (H.ClassName "inline-permission-title") ] [ HH.text "Permission" ]
        , HH.span [ HP.class_ (H.ClassName "inline-permission-tool") ] [ HH.text perm.tool ]
        ]
    , HH.div [ HP.class_ (H.ClassName "inline-permission-body") ]
        [ HH.code [ HP.class_ (H.ClassName "inline-permission-input") ]
            [ HH.text (stringify perm.input) ]
        ]
    , HH.div [ HP.class_ (H.ClassName "inline-permission-actions") ]
        [ HH.button
            [ HP.classes [ H.ClassName "inline-action-btn", H.ClassName "action-allow" ]
            , HE.onClick \_ -> ClickAllow perm.id
            ]
            [ HH.text "Allow" ]
        , HH.button
            [ HP.classes [ H.ClassName "inline-action-btn", H.ClassName "action-always" ]
            , HE.onClick \_ -> ClickAlways perm.id
            ]
            [ HH.text "Always" ]
        , HH.button
            [ HP.classes [ H.ClassName "inline-action-btn", H.ClassName "action-deny" ]
            , HE.onClick \_ -> ClickDeny perm.id
            ]
            [ HH.text "Deny" ]
        ]
    ]

handleAction :: forall m. Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive perms -> H.modify_ _ { permissions = perms }
  ClickAllow id -> H.raise (Reply id "once")
  ClickAlways id -> H.raise (Reply id "always")
  ClickDeny id -> H.raise (Reply id "reject")
