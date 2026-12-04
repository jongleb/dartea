{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/regex -- https://github.com/elm/regex
   Copyright (c) 2017-present, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Regex exposing
  ( Regex
  , fromString
  , fromStringWith
  , Options
  , never
  , contains
  , split
  , find
  , replace
  , Match
  , splitAtMost
  , findAtMost
  , replaceAtMost
  )

import Basics exposing (..)
import List
import Maybe exposing (Maybe(..))
import String
-- CREATE


type Regex = Regex


fromString : String -> Maybe Regex
fromString string =
  fromStringWith { caseInsensitive = False, multiline = False } string


fromStringWith : Options -> String -> Maybe Regex
fromStringWith =
  Elm.Kernel.Regex.fromStringWith


type alias Options =
  { caseInsensitive : Bool
  , multiline : Bool
  }


never : Regex
never =
  Elm.Kernel.Regex.never


-- USE


contains : Regex -> String -> Bool
contains =
  Elm.Kernel.Regex.contains


split : Regex -> String -> List String
split =
  Elm.Kernel.Regex.splitAtMost Elm.Kernel.Regex.infinity


find : Regex -> String -> List Match
find =
  Elm.Kernel.Regex.findAtMost Elm.Kernel.Regex.infinity


type alias Match =
  { match : String
  , index : Int
  , number : Int
  , submatches : List (Maybe String)
  }


replace : Regex -> (Match -> String) -> String -> String
replace =
  Elm.Kernel.Regex.replaceAtMost Elm.Kernel.Regex.infinity


-- AT MOST


splitAtMost : Int -> Regex -> String -> List String
splitAtMost =
  Elm.Kernel.Regex.splitAtMost


findAtMost : Int -> Regex -> String -> List Match
findAtMost =
  Elm.Kernel.Regex.findAtMost


replaceAtMost : Int -> Regex -> (Match -> String) -> String -> String
replaceAtMost =
  Elm.Kernel.Regex.replaceAtMost
