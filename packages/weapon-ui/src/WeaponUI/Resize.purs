module WeaponUI.Resize where

import Prelude

import Effect (Effect)

foreign import initResize_ :: String -> String -> String -> Int -> Int -> (String -> Effect Unit) -> Effect (Effect Unit)

foreign import setCssVar_ :: String -> String -> Effect Unit

initResize :: String -> { cssVar :: String, direction :: String, min :: Int, max :: Int, onEnd :: String -> Effect Unit } -> Effect (Effect Unit)
initResize selector opts = initResize_ selector opts.cssVar opts.direction opts.min opts.max opts.onEnd

setCssVar :: String -> String -> Effect Unit
setCssVar = setCssVar_
