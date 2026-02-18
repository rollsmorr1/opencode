module WeaponUI.VirtualScroll where

import Prelude

import Effect (Effect)

type HeightEntry = { idx :: Int, height :: Number }

foreign import initVirtualScroll :: (Number -> Number -> Effect Unit) -> Effect (Effect Unit)
foreign import getHeights :: Effect (Array HeightEntry)
foreign import clearHeights :: Effect Unit
foreign import scrollToBottom :: Effect Unit
