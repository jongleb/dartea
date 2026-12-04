{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/file -- https://github.com/elm/file
   Copyright (c) 2018-present, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module File.Download exposing
  ( string
  , bytes
  , url
  )

import Basics exposing (..)
import List
import Maybe exposing (Maybe(..))
import String
import Tuple
import Platform.Cmd exposing (Cmd)
import Bytes exposing (Bytes)
import Task


-- DOWNLOAD


url : String -> Cmd msg
url href =
  Task.perform never (Elm.Kernel.File.downloadUrl href)


string : String -> String -> String -> Cmd msg
string name mime content =
  Task.perform never (Elm.Kernel.File.download name mime content)


bytes : String -> String -> Bytes -> Cmd msg
bytes name mime content =
  Task.perform never <| Elm.Kernel.File.download name mime <|
    Elm.Kernel.File.makeBytesSafeForInternetExplorer content
