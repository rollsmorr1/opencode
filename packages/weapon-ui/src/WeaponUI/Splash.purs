module WeaponUI.Splash where

import Prelude
import Effect (Effect)

foreign import dismiss_ :: Effect Unit

dismiss :: Effect Unit
dismiss = dismiss_
