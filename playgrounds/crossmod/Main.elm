module Main exposing (main, label)

import Color as C
import Html exposing (Html, text)
import Palette exposing (brighter, distance, slot)


label : Int -> String
label n =
    C.name (slot n)


main : Html msg
main =
    text (label (distance (slot 0) (brighter (slot 1)) + C.toCode (slot 2)))
