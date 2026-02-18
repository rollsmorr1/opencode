module WeaponUI.Markdown where

import Prelude

import Effect (Effect)
import Halogen.HTML as HH
import Halogen.HTML.Properties as HP
import Halogen as H
import Halogen.VDom.DOM.Prop (PropValue, Prop(..))
import Unsafe.Coerce (unsafeCoerce)

foreign import parseMarkdown :: String -> String
foreign import updateStreamElement :: String -> String -> Effect Unit
foreign import getStreamCache :: String -> Effect String
foreign import clearStreamBuffer :: Effect Unit
foreign import flushStreamSync :: Effect Unit
foreign import updateToolStreamElement :: String -> String -> String -> Effect Unit

-- Create an innerHTML property
innerHTML :: forall r i. String -> HH.IProp r i
innerHTML = unsafeCoerce <<< Property "innerHTML" <<< propFromString
  where
  propFromString :: String -> PropValue
  propFromString = unsafeCoerce

-- Render markdown with a stream ID for direct DOM updates
renderMarkdown :: forall w i. String -> HH.HTML w i
renderMarkdown text =
  HH.div
    [ HP.class_ (H.ClassName "markdown-content")
    , innerHTML (parseMarkdown text)
    ]
    []

renderStreamingMarkdown :: forall w i. String -> String -> HH.HTML w i
renderStreamingMarkdown partId text =
  HH.div
    [ HP.class_ (H.ClassName "markdown-content")
    , HP.attr (H.AttrName "data-stream-id") partId
    , innerHTML (parseMarkdown text)
    ]
    []
