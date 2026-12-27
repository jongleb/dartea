port module Main exposing (main)

import Browser
import Html exposing (Html, div, input, label, p, text)
import Html.Attributes exposing (type_, value)
import Html.Events exposing (onInput)


port ask : Float -> Cmd msg


port answer : (String -> msg) -> Sub msg


type alias Model =
    { amount : String
    , price : String
    }


type Msg
    = Write String
    | Hear String


init : () -> ( Model, Cmd Msg )
init _ =
    ( { amount = "", price = "" }, Cmd.none )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Write amount ->
            ( { model | amount = amount }
            , Maybe.withDefault Cmd.none (Maybe.map ask (String.toFloat amount))
            )

        Hear price ->
            ( { model | price = price }, Cmd.none )


view : Model -> Html Msg
view model =
    div []
        [ label []
            [ text "Write a number "
            , input [ type_ "text", value model.amount, onInput Write ] []
            ]
        , p [] [ text ("In Japanese yen: " ++ model.price) ]
        ]


main : Program () Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> answer Hear
        }
