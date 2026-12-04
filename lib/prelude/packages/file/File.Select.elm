{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/file -- https://github.com/elm/file
   Copyright (c) 2018-present, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module File.Select exposing ( file, files )

import Basics exposing (..)
import List
import Maybe exposing (Maybe(..))
import String
import Tuple
import Platform.Cmd exposing (Cmd)
import Bytes exposing (Bytes)
import File exposing (File)
import Json.Decode as Decode
import Task exposing (Task)
import Time


-- ONE FILE


file : List String -> (File -> msg) -> Cmd msg
file mimes toMsg =
  Task.perform toMsg (Elm.Kernel.File.uploadOne mimes)


-- ONE OR MORE


files : List String -> (File -> List File -> msg) -> Cmd msg
files mimes toMsg =
  Task.perform
    (\(f,fs) -> toMsg f fs)
    (Elm.Kernel.File.uploadOneOrMore mimes)
