module Main exposing (main)

import Browser
import Html exposing (..)
import Html.Events exposing (onClick)


type alias Tea =
    { name : String, price : Int }


type Msg
    = Raise String


init : List Tea
init =
    List.range 1 1000
        |> List.map (\n -> { name = "Tea " ++ String.fromInt n, price = 5 })


update : Msg -> List Tea -> List Tea
update (Raise name) teas =
    List.map
        (\tea ->
            if tea.name == name then
                { tea | price = tea.price + 1 }

            else
                tea
        )
        teas


view : List Tea -> Html Msg
view teas =
    ul [] (List.map viewTea teas)


viewTea : Tea -> Html Msg
viewTea tea =
    let
        _ =
            Debug.log "viewTea" tea.name
    in
    li []
        [ text tea.name
        , button [ onClick (Raise tea.name) ] [ text (String.fromInt tea.price) ]
        ]


main : Program () (List Tea) Msg
main =
    Browser.sandbox { init = init, update = update, view = view }
