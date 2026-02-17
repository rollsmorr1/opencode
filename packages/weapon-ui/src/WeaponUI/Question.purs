module WeaponUI.Question where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Events as HE
import Halogen.HTML.Properties as HP
import Weapon.Types (Question, QuestionOption)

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
render state = case Array.head state.questions of
  Nothing -> HH.text ""
  Just q ->
    HH.div [ HP.class_ (H.ClassName "dialog-overlay") ]
      [ HH.div [ HP.class_ (H.ClassName "dialog-content") ]
          [ HH.div [ HP.class_ (H.ClassName "dialog-title") ]
              [ HH.text "question" ]
          , HH.div [ HP.class_ (H.ClassName "dialog-body") ]
              [ HH.div [ HP.class_ (H.ClassName "question-text") ] [ HH.text q.question ]
              , HH.div [ HP.class_ (H.ClassName "question-options") ]
                  (Array.mapWithIndex (\i opt -> renderOption q.id i opt) q.options)
              ]
          , HH.div [ HP.class_ (H.ClassName "dialog-actions") ]
              [ HH.button
                  [ HP.classes [ H.ClassName "btn", H.ClassName "btn-accent" ]
                  , HE.onClick \_ -> ClickSubmit q.id
                  ]
                  [ HH.text "submit" ]
              , HH.button
                  [ HP.classes [ H.ClassName "btn", H.ClassName "btn-error" ]
                  , HE.onClick \_ -> ClickReject q.id
                  ]
                  [ HH.text "skip" ]
              ]
          ]
      ]

renderOption :: forall m. String -> Int -> QuestionOption -> H.ComponentHTML Action () m
renderOption qid idx opt =
  HH.button
    [ HP.class_ (H.ClassName "question-option")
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
