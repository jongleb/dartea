{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/file -- https://github.com/elm/file
   Copyright (c) 2018-present, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module File exposing
  ( File
  , decoder
  , toString
  , toBytes
  , toUrl
  , name
  , mime
  , size
  , lastModified
  )

import Basics exposing (..)
import List
import Maybe exposing (Maybe(..))
import String
import Tuple
import Bytes exposing (Bytes)
import Json.Decode as Decode
import Task exposing (Task)
import Time


-- FILE


type File = File


decoder : Decode.Decoder File
decoder =
  Decode.value
    |> Decode.andThen
        (\value ->
          case Elm.Kernel.File.fromValue value of
            Just file ->
              Decode.succeed file

            Nothing ->
              Decode.fail "Expecting a FILE"
        )


-- CONTENT


toString : File -> Task x String
toString =
  Elm.Kernel.File.toString


toBytes : File -> Task x Bytes
toBytes =
  Elm.Kernel.File.toBytes


toUrl : File -> Task x String
toUrl =
  Elm.Kernel.File.toUrl


-- METADATA


name : File -> String
name =
  Elm.Kernel.File.name


mime : File -> String
mime =
  Elm.Kernel.File.mime


size : File -> Int
size =
  Elm.Kernel.File.size


lastModified : File -> Time.Posix
lastModified file =
  Time.millisToPosix (Elm.Kernel.File.lastModified file)
