module Main exposing (main)

import Browser
import Html exposing (Html, button, div, p, span, text)
import Html.Attributes exposing (style)
import Html.Events exposing (onClick)
import Random


type alias Model =
    List Int


type Msg
    = Roll
    | Land (List Int)


dice : Random.Generator (List Int)
dice =
    Random.list 5 (Random.int 1 6)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Roll ->
            ( model, Random.generate Land dice )

        Land faces ->
            ( faces, Cmd.none )


view : Model -> Html Msg
view model =
    div []
        [ div [ style "font-size" "3.5rem" ] (List.map viewDie model)
        , p [] [ text ("Total: " ++ String.fromInt (List.sum model)) ]
        , button [ onClick Roll ] [ text "Roll" ]
        ]


viewDie : Int -> Html Msg
viewDie face =
    span [] [ text (String.fromChar (Char.fromCode (0x267F + face))) ]


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( [ 1, 2, 3, 4, 5 ], Random.generate Land dice )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }
