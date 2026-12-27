module Main exposing (main)

import Browser
import Html exposing (Html, button, li, p, strong, text, ul)
import Html.Events exposing (onClick)
import Http
import Json.Decode as Decode exposing (Decoder)


type alias Tea =
    { name : String
    , celsius : Int
    , minutes : Int
    }


type Model
    = Wait
    | Failure String
    | Success (List Tea)


type Msg
    = Load
    | Answer (Result Http.Error (List Tea))


load : Cmd Msg
load =
    Http.get
        { url = "teas.json"
        , expect = Http.expectJson Answer (Decode.list tea)
        }


tea : Decoder Tea
tea =
    Decode.map3 Tea
        (Decode.field "name" Decode.string)
        (Decode.field "celsius" Decode.int)
        (Decode.field "minutes" Decode.int)


update : Msg -> Model -> ( Model, Cmd Msg )
update msg _ =
    case msg of
        Load ->
            ( Wait, load )

        Answer (Ok teas) ->
            ( Success teas, Cmd.none )

        Answer (Err error) ->
            ( Failure (explain error), Cmd.none )


explain : Http.Error -> String
explain error =
    case error of
        Http.BadUrl url ->
            "This is not a valid address: " ++ url

        Http.Timeout ->
            "The server took too long."

        Http.NetworkError ->
            "The server cannot be reached."

        Http.BadStatus status ->
            "The server answered " ++ String.fromInt status ++ "."

        Http.BadBody reason ->
            reason


view : Model -> Html Msg
view model =
    case model of
        Wait ->
            p [] [ text "Fetching teas" ]

        Failure reason ->
            p [] [ text reason, button [ onClick Load ] [ text "Try again" ] ]

        Success teas ->
            ul [] (List.map viewTea teas)


viewTea : Tea -> Html Msg
viewTea { name, celsius, minutes } =
    li []
        [ strong [] [ text name ]
        , text (" at " ++ String.fromInt celsius ++ " °C for " ++ String.fromInt minutes ++ " min")
        ]


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( Wait, load )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }
