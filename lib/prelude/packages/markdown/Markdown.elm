{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm-explorations/markdown -- https://github.com/elm-explorations/markdown
   Copyright (c) 2014, Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Markdown exposing
  ( toHtml
  , Options, defaultOptions, toHtmlWith
  )


import Basics exposing (..)
import Maybe exposing (Maybe(..))
import Html exposing (Html, Attribute)


toHtml : List (Attribute msg) -> String -> Html msg
toHtml =
  toHtmlWith defaultOptions


type alias Options =
  { githubFlavored : Maybe { tables : Bool, breaks : Bool }
  , defaultHighlighting : Maybe String
  , sanitize : Bool
  , smartypants : Bool
  }


defaultOptions : Options
defaultOptions =
  { githubFlavored = Just { tables = False, breaks = False }
  , defaultHighlighting = Nothing
  , sanitize = True
  , smartypants = False
  }


toHtmlWith : Options -> List (Attribute msg) -> String -> Html msg
toHtmlWith =
  Elm.Kernel.Markdown.toHtml
