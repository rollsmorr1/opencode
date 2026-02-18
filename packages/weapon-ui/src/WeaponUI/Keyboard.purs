module WeaponUI.Keyboard where

import Prelude

import Data.Maybe (Maybe(..))
import Web.UIEvent.KeyboardEvent as KE

data Command
  = OpenPalette
  | NewSession
  | ToggleSidebar
  | CloseModals
  | ToggleFileTree

fromKeyEvent :: KE.KeyboardEvent -> Maybe Command
fromKeyEvent ev =
  let ctrl = KE.ctrlKey ev || KE.metaKey ev
      key = KE.key ev
  in if ctrl && key == "k" then Just OpenPalette
     else if ctrl && key == "n" then Just NewSession
     else if ctrl && key == "b" then Just ToggleSidebar
     else if ctrl && key == "e" then Just ToggleFileTree
     else if key == "Escape" then Just CloseModals
     else Nothing
