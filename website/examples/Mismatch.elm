module Main exposing (main)

import Html exposing (Html, text)


type alias Tea =
    { name : String
    , minutes : Int
    }


describe : Tea -> String
describe tea =
    tea.name ++ " for " ++ tea.minutes ++ " minutes"


main : Html msg
main =
    text (describe { name = "Sencha", minutes = 1 })
