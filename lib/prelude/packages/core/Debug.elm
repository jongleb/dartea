{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/core -- https://github.com/elm/core
   Copyright 2014-present Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Debug exposing
  ( toString
  , log
  , todo
  )

import Basics exposing (..)


toString : a -> String
toString =
  Elm.Kernel.Debug.toString


log : String -> a -> a
log =
  Elm.Kernel.Debug.log


todo : String -> a
todo =
  Elm.Kernel.Debug.todo
