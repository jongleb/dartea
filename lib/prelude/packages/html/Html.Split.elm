module Html.Split exposing (view)

import Html exposing (Html)


view : Html msg -> (a -> Html msg) -> a -> Html msg
view _ screen argument =
    screen argument
