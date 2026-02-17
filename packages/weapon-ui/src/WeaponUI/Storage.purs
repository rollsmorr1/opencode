module WeaponUI.Storage where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)

foreign import getItem :: String -> Effect (Nullable String)
foreign import setItem :: String -> String -> Effect Unit

get :: String -> Effect (Maybe String)
get key = toMaybe <$> getItem key

set :: String -> String -> Effect Unit
set = setItem
