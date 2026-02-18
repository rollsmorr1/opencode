module WeaponUI.Question where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Weapon.Types (Question, QuestionOption)
import WeaponUI.Icon as Icon

type Input = Array Question

data Output
  = Answer String (Array String)
  | Reject String

data Action
  = Receive Input
  | SelectOption String String
  | ClickSubmit String
  | ClickReject String

type State =
  { questions :: Array Question
  , selected :: Array String
  }

component :: forall q m. H.Component q Input Output m
component = H.mkComponent
  { initialState: \qs -> { questions: qs, selected: [] }
  , render
  , eval: H.mkEval H.defaultEval
      { handleAction = handleAction
      , receive = Just <<< Receive
      }
  }

render :: forall m. State -> H.ComponentHTML Action () m
render state =
  HH.div [ HP.class_ (H.ClassName "inline-questions") ]
    (Array.mapMaybe (\q -> Just (renderQuestion state q)) state.questions)

renderQuestion :: forall m. State -> Question -> H.ComponentHTML Action () m
renderQuestion state q =
  HH.div [ HP.class_ (H.ClassName "inline-question") ]
    [ HH.div [ HP.class_ (H.ClassName "inline-question-header") ]
        [ HH.span [ HP.class_ (H.ClassName "inline-question-icon") ] [ Icon.iconSm "info" ]
        , HH.span [ HP.class_ (H.ClassName "inline-question-title") ] [ HH.text "Question" ]
        ]
    , HH.div [ HP.class_ (H.ClassName "inline-question-body") ]
        [ HH.div [ HP.class_ (H.ClassName "inline-question-text") ] [ HH.text q.question ]
        , HH.div [ HP.class_ (H.ClassName "inline-question-options") ]
            (Array.mapWithIndex (\i opt -> renderOption state q.id i opt) q.options)
        ]
    , HH.div [ HP.class_ (H.ClassName "inline-question-actions") ]
        [ HH.button
            [ HP.classes [ H.ClassName "inline-action-btn", H.ClassName "action-allow" ]
            , HE.onClick \_ -> ClickSubmit q.id
            ]
            [ HH.text "Submit" ]
        , HH.button
            [ HP.classes [ H.ClassName "inline-action-btn", H.ClassName "action-deny" ]
            , HE.onClick \_ -> ClickReject q.id
            ]
            [ HH.text "Skip" ]
        ]
    ]

renderOption :: forall m. State -> String -> Int -> QuestionOption -> H.ComponentHTML Action () m
renderOption state qid idx opt =
  let active = Array.elem opt.label state.selected
  in HH.button
    [ HP.classes (map H.ClassName $ ["inline-question-option"] <> if active then ["selected"] else [])
    , HE.onClick \_ -> SelectOption qid opt.label
    ]
    [ HH.span [ HP.class_ (H.ClassName "option-key") ] [ HH.text (show (idx + 1)) ]
    , HH.span [ HP.class_ (H.ClassName "option-label") ] [ HH.text opt.label ]
    , case opt.description of
        Just d -> HH.span [ HP.class_ (H.ClassName "option-desc") ] [ HH.text d ]
        Nothing -> HH.text ""
    ]

handleAction :: forall m. Action -> H.HalogenM State Action () Output m Unit
handleAction = case _ of
  Receive qs -> H.modify_ _ { questions = qs, selected = [] }
  SelectOption _ label -> H.modify_ \s -> s { selected = Array.snoc s.selected label }
  ClickSubmit id -> do
    state <- H.get
    H.raise (Answer id state.selected)
  ClickReject id -> H.raise (Reject id)
