module WeaponUI.Scroll (init, scrollToBottom) where

import Prelude
import Effect (Effect)

foreign import init :: Effect Unit
foreign import scrollToBottom :: Effect Unit
