module WeaponUI.Electron where

import Prelude

import Control.Promise (Promise, toAffE)
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Effect.Aff (Aff)

type ImageData =
  { dataUrl :: String
  , width :: Int
  , height :: Int
  }

foreign import isElectron :: Boolean

foreign import _openDirectory :: Effect (Promise (Nullable String))
foreign import _getServerUrl :: Effect (Promise String)
foreign import _clipboardReadImage :: Effect (Promise (Nullable ImageData))
foreign import _clipboardHasImage :: Effect (Promise Boolean)

openDirectory :: Aff (Maybe String)
openDirectory = do
  result <- toAffE _openDirectory
  pure (toMaybe result)

getServerUrl :: Aff String
getServerUrl = toAffE _getServerUrl

clipboardReadImage :: Aff (Maybe ImageData)
clipboardReadImage = do
  result <- toAffE _clipboardReadImage
  pure (toMaybe result)

clipboardHasImage :: Aff Boolean
clipboardHasImage = toAffE _clipboardHasImage
