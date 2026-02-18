module WeaponUI.Mention where

import Prelude
import Data.Maybe (Maybe)
import Data.Nullable (Nullable, toMaybe)
import Effect (Effect)
import Web.Clipboard.ClipboardEvent (ClipboardEvent)

type MentionContext =
  { active :: Boolean
  , query :: String
  , start :: Int
  }

foreign import getMentionContext :: Effect MentionContext
foreign import setCaretPosition :: Int -> Effect Unit
foreign import isUrl :: String -> Boolean
foreign import getUrlDisplay :: String -> String
foreign import getClipboardTextImpl :: ClipboardEvent -> Effect (Nullable String)
foreign import isShiftKey :: ClipboardEvent -> Boolean

getClipboardText :: ClipboardEvent -> Effect (Maybe String)
getClipboardText ev = toMaybe <$> getClipboardTextImpl ev
