module Main exposing (main)

import Browser
import Browser.Navigation as Navigation
import Html exposing (Html, a, h1, li, nav, text, ul)
import Html.Attributes exposing (href)
import Url exposing (Url)


type Route
    = Home
    | Tea String


type alias Model =
    { key : Navigation.Key
    , route : Route
    }


type Msg
    = Follow Browser.UrlRequest
    | Arrive Url


routeOf : Url -> Route
routeOf url =
    case url.fragment of
        Nothing ->
            Home

        Just "" ->
            Home

        Just name ->
            Tea name


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Follow (Browser.Internal url) ->
            ( model, Navigation.pushUrl model.key (Url.toString url) )

        Follow (Browser.External address) ->
            ( model, Navigation.load address )

        Arrive url ->
            ( { model | route = routeOf url }, Cmd.none )


view : Model -> Browser.Document Msg
view model =
    { title = "Routes"
    , body =
        [ nav []
            [ ul []
                [ link "#" "All teas"
                , link "#sencha" "Sencha"
                , link "#assam" "Assam"
                ]
            ]
        , page model.route
        ]
    }


link : String -> String -> Html Msg
link address label =
    li [] [ a [ href address ] [ text label ] ]


page : Route -> Html Msg
page route =
    case route of
        Home ->
            h1 [] [ text "All teas" ]

        Tea name ->
            h1 [] [ text ("One tea: " ++ name) ]


main : Program () Model Msg
main =
    Browser.application
        { init = \_ url key -> ( { key = key, route = routeOf url }, Cmd.none )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        , onUrlRequest = Follow
        , onUrlChange = Arrive
        }
