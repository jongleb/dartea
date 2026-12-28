module Main exposing (main)

import Browser
import Browser.Events exposing (onAnimationFrameDelta)
import Html exposing (Html, button, div, p, text)
import Html.Events exposing (onClick)
import Svg exposing (Svg, circle, line, svg)
import Svg.Attributes exposing (cx, cy, fill, r, stroke, strokeLinecap, strokeWidth, viewBox, width, x1, x2, y1, y2)


type Model
    = Run Float
    | Rest Float


type Msg
    = Frame Float
    | Toggle
    | Reset


update : Msg -> Model -> Model
update msg model =
    case ( msg, model ) of
        ( Frame delta, Run elapsed ) ->
            Run (elapsed + delta)

        ( Frame _, Rest _ ) ->
            model

        ( Toggle, Run elapsed ) ->
            Rest elapsed

        ( Toggle, Rest elapsed ) ->
            Run elapsed

        ( Reset, _ ) ->
            Rest 0


subscriptions : Model -> Sub Msg
subscriptions model =
    case model of
        Run _ ->
            onAnimationFrameDelta Frame

        Rest _ ->
            Sub.none


view : Model -> Html Msg
view model =
    case model of
        Run elapsed ->
            viewWatch "Stop" elapsed

        Rest elapsed ->
            viewWatch "Start" elapsed


viewWatch : String -> Float -> Html Msg
viewWatch action elapsed =
    let
        seconds =
            elapsed / 1000
    in
    div []
        [ svg [ viewBox "0 0 200 200", width "200" ]
            [ circle [ cx "100", cy "100", r "92", fill "none", stroke "currentColor", strokeWidth "4" ] []
            , hand (seconds / 60)
            ]
        , p [] [ text (String.fromFloat (toFloat (round (seconds * 10)) / 10) ++ " s") ]
        , button [ onClick Toggle ] [ text action ]
        , button [ onClick Reset ] [ text "Reset" ]
        ]


hand : Float -> Svg msg
hand part =
    let
        angle =
            turns (part - 0.25)
    in
    line
        [ x1 "100"
        , y1 "100"
        , x2 (String.fromFloat (100 + 78 * cos angle))
        , y2 (String.fromFloat (100 + 78 * sin angle))
        , stroke "#d97f22"
        , strokeWidth "4"
        , strokeLinecap "round"
        ]
        []


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( Run 0, Cmd.none )
        , update = \msg model -> ( update msg model, Cmd.none )
        , view = view
        , subscriptions = subscriptions
        }
