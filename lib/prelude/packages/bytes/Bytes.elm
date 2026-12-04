{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/bytes -- https://github.com/elm/bytes
   Copyright (c) 2018-present, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Bytes exposing
  ( Bytes
  , width
  , Endianness(..)
  , getHostEndianness
  )

import Basics exposing (..)
import List
import Maybe exposing (Maybe(..))
import String
import Tuple
import Task exposing (Task)


-- BYTES


type Bytes = Bytes


width : Bytes -> Int
width =
  Elm.Kernel.Bytes.width


-- ENDIANNESS


type Endianness = LE | BE


getHostEndianness : Task x Endianness
getHostEndianness =
  Elm.Kernel.Bytes.getHostEndianness LE BE
