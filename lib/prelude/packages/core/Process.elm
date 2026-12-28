{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/core -- https://github.com/elm/core
   Copyright 2014-present Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Process exposing
  ( Id
  , spawn
  , sleep
  , kill
  )


import Basics exposing (..)
import Platform
import Task exposing (Task)


type alias Id =
  Platform.ProcessId


spawn : Task x a -> Task y Id
spawn =
  Elm.Kernel.Process.spawn


sleep : Float -> Task x ()
sleep =
  Elm.Kernel.Process.sleep


kill : Id -> Task x ()
kill =
  Elm.Kernel.Process.kill
