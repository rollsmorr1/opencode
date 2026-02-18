module WeaponUI.Timer where

import Prelude
import Effect (Effect)

foreign import now_ :: Effect Number
foreign import setInterval_ :: Int -> Effect Unit -> Effect Int
foreign import clearInterval_ :: Int -> Effect Unit

now :: Effect Number
now = now_

setInterval :: Int -> Effect Unit -> Effect Int
setInterval = setInterval_

clearInterval :: Int -> Effect Unit
clearInterval = clearInterval_
