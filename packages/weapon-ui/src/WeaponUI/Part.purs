module WeaponUI.Part where

import Prelude

import Data.Argonaut (stringify)
import Data.Maybe (Maybe(..))
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H
import Weapon.Types (Part(..), ToolState(..))

render :: forall w i. Part -> HH.HTML w i
render = case _ of
  TextPart r ->
    HH.div [ HP.class_ (H.ClassName "part-text") ]
      [ HH.text r.text ]

  ToolPart r ->
    HH.div [ HP.class_ (H.ClassName "part-tool") ]
      [ HH.div [ HP.class_ (H.ClassName "tool-header") ]
          [ HH.span [ HP.class_ (H.ClassName "tool-name") ] [ HH.text r.tool ]
          , HH.span [ HP.classes [ H.ClassName "tool-state", H.ClassName (stateClass r.state) ] ]
              [ HH.text (stateLabel r.state) ]
          ]
      , HH.div [ HP.class_ (H.ClassName "tool-io") ]
          [ HH.text (stringify r.input) ]
      , case r.output of
          Just out -> HH.div [ HP.class_ (H.ClassName "tool-io") ] [ HH.text (stringify out) ]
          Nothing -> HH.text ""
      ]

  ReasoningPart r ->
    HH.div [ HP.class_ (H.ClassName "part-reasoning") ]
      [ HH.text r.text ]

  FilePart r ->
    HH.div [ HP.class_ (H.ClassName "part-file") ]
      [ HH.div [ HP.class_ (H.ClassName "file-path") ] [ HH.text r.path ]
      , case r.content of
          Just c -> HH.div [ HP.class_ (H.ClassName "file-content") ] [ HH.text c ]
          Nothing -> HH.text ""
      ]

stateClass :: ToolState -> String
stateClass = case _ of
  Pending -> "pending"
  Running -> "running"
  Completed -> "completed"
  Error -> "error"

stateLabel :: ToolState -> String
stateLabel = case _ of
  Pending -> "pending"
  Running -> "running"
  Completed -> "done"
  Error -> "error"
