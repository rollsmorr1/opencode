module WeaponUI.Part where

import Prelude

import Data.Argonaut (Json, stringify)
import Data.Argonaut.Core (toObject)
import Data.Maybe (Maybe(..))
import Data.Number.Format (fixed, toStringWith)
import Data.String as String
import Foreign.Object as Object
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
          [ HH.span [ HP.classes [ H.ClassName "status-dot", H.ClassName (stateClass r.state) ] ] []
          , HH.span [ HP.class_ (H.ClassName "tool-name") ] [ HH.text r.tool ]
          , HH.span [ HP.class_ (H.ClassName "tool-subtitle") ] [ HH.text (toolSubtitle r.tool r.input) ]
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

  StepStartPart _ -> HH.text ""

  StepFinishPart r ->
    case r.cost of
      Just c | c > 0.0 ->
        HH.div [ HP.class_ (H.ClassName "part-step-finish") ]
          [ HH.text ("step: $" <> toStringWith (fixed 4) c) ]
      _ -> HH.text ""

  PatchPart r ->
    HH.div [ HP.class_ (H.ClassName "part-file") ]
      [ case r.path of
          Just p -> HH.div [ HP.class_ (H.ClassName "file-path") ] [ HH.text p ]
          Nothing -> HH.text ""
      , case r.content of
          Just c -> HH.div [ HP.class_ (H.ClassName "file-content") ] [ HH.text c ]
          Nothing -> HH.text ""
      ]

  SnapshotPart _ -> HH.text ""

  AgentPart r ->
    case r.agent of
      Just a -> HH.div [ HP.class_ (H.ClassName "part-agent") ]
        [ HH.span [ HP.class_ (H.ClassName "tool-name") ] [ HH.text ("agent: " <> a) ] ]
      Nothing -> HH.text ""

  UnknownPart _ -> HH.text ""

toolSubtitle :: String -> Json -> String
toolSubtitle tool input = case toObject input of
  Nothing -> ""
  Just obj ->
    let str key = case Object.lookup key obj of
          Just v -> case stringify v of
            s | String.take 1 s == "\"" -> String.drop 1 (String.take (String.length s - 1) s)
            s -> s
          Nothing -> ""
    in case tool of
      "read" -> str "path"
      "edit" -> str "path"
      "write" -> str "path"
      "bash" -> String.take 60 (str "command")
      "grep" -> str "pattern"
      "glob" -> str "glob"
      "webfetch" -> str "url"
      "find" -> str "pattern"
      "list" -> str "path"
      "todowrite" -> "updating plan"
      "task" -> "delegating"
      _ -> ""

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
