module Main exposing (main)

import Html exposing (Html, text)


greeting : String
greeting =
    "compiled by dartea"


main : Html msg
main =
    text (String.fromInt (2 + 3) ++ " — " ++ greeting)
