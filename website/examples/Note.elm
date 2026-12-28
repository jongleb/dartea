port module Main exposing (main)

import Browser
import Html exposing (Html, div, label, node, text, textarea)
import Html.Attributes exposing (attribute, value)
import Html.Events exposing (on, onInput)
import Json.Decode as Decode


port save : String -> Cmd msg


port changed : (String -> msg) -> Sub msg


type alias Flags =
    { note : Maybe String }


type alias Model =
    { note : String
    , colour : String
    }


type Msg
    = Write String
    | Replace String
    | Pick String


init : Flags -> ( Model, Cmd Msg )
init flags =
    ( { note = Maybe.withDefault "" flags.note, colour = "#0b6b50" }, Cmd.none )


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Write note ->
            ( { model | note = note }, save note )

        Replace note ->
            ( { model | note = note }, Cmd.none )

        Pick colour ->
            ( { model | colour = colour }, Cmd.none )


view : Model -> Html Msg
view model =
    div []
        [ label [] [ text "Note ", textarea [ value model.note, onInput Write ] [] ]
        , node "colour-field"
            [ attribute "colour" model.colour
            , on "pick" (Decode.map Pick (Decode.field "detail" Decode.string))
            ]
            []
        , text model.colour
        ]


main : Program Flags Model Msg
main =
    Browser.element
        { init = init
        , update = update
        , view = view
        , subscriptions = \_ -> changed Replace
        }
