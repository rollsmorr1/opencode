module WeaponUI.Permission where

import Prelude

import Data.Argonaut (stringify)
import Data.Maybe (Maybe(..))
import Data.Array as Array
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Weapon.Types (PermissionRequest)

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
  HH.div [ HP.class_ (H.ClassName "dialog-overlay") ]
    [ HH.div [ HP.class_ (H.ClassName "dialog-content") ]
        [ HH.div [ HP.class_ (H.ClassName "dialog-title") ]
            [ HH.text "permission required" ]
        , HH.div [ HP.class_ (H.ClassName "dialog-body") ]
            (map renderPerm state.permissions)
        , case Array.head state.permissions of
            Nothing -> HH.text ""
            Just perm ->
              HH.div [ HP.class_ (H.ClassName "dialog-actions") ]
                [ HH.button
                    [ HP.classes [ H.ClassName "btn", H.ClassName "btn-accent" ]
                    , HE.onClick \_ -> ClickAllow perm.id
                    ]
                    [ HH.text "allow once" ]
                , HH.button
                    [ HP.classes [ H.ClassName "btn", H.ClassName "btn-accent" ]
                    , HE.onClick \_ -> ClickAlways perm.id
                    ]
                    [ HH.text "allow always" ]
                , HH.button
                    [ HP.classes [ H.ClassName "btn", H.ClassName "btn-error" ]
                    , HE.onClick \_ -> ClickDeny perm.id
                    ]
                    [ HH.text "deny" ]
                ]
        ]
    ]

renderPerm :: forall w i. PermissionRequest -> HH.HTML w i
renderPerm perm =
  HH.div [ HP.class_ (H.ClassName "permission-item") ]
    [ HH.div [ HP.class_ (H.ClassName "permission-tool") ]
        [ HH.text perm.tool ]
    , HH.div [ HP.class_ (H.ClassName "permission-input") ]
        [ HH.text (stringify perm.input) ]
    ]

handleAction :: forall m. Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive perms -> H.modify_ _ { permissions = perms }
  ClickAllow id -> H.raise (Reply id "once")
  ClickAlways id -> H.raise (Reply id "always")
  ClickDeny id -> H.raise (Reply id "reject")
