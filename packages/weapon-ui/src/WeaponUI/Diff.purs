module WeaponUI.Diff where

type DiffEntry = { tag :: String, text :: String }

foreign import diffArrays :: Array String -> Array String -> Array DiffEntry
