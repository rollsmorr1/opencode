module WeaponUI.Icon where

import Prelude
import Halogen as H
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP

icon :: forall w i. String -> HH.HTML w i
icon name = HH.img
  [ HP.src ("icons/" <> name <> ".svg")
  , HP.class_ (H.ClassName "icon")
  ]

iconSm :: forall w i. String -> HH.HTML w i
iconSm name = HH.img
  [ HP.src ("icons/" <> name <> ".svg")
  , HP.class_ (H.ClassName "icon icon-sm")
  ]

fileIcon :: forall w i. String -> HH.HTML w i
fileIcon name = HH.img
  [ HP.src ("icons/files/" <> name <> ".svg")
  , HP.class_ (H.ClassName "file-icon")
  ]
