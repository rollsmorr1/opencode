module WeaponUI.Mention where

import Prelude
import Effect (Effect)

type MentionContext =
  { active :: Boolean
  , query :: String
  , start :: Int
  }

foreign import getMentionContext :: Effect MentionContext
foreign import setCaretPosition :: Int -> Effect Unit
