module Platform.Sub exposing (Sub, batch, map, none)

import List


type Raw
    = Raw


type Sub msg
    = None
    | Batch (List (Sub msg))
    | Listen String ((Raw -> ()) -> () -> ()) ((msg -> ()) -> Raw -> ()) Order


type Order
    = Given
    | Reversed


none : Sub msg
none =
    None


batch : List (Sub msg) -> Sub msg
batch =
    Batch


map : (a -> msg) -> Sub a -> Sub msg
map tagger subscription =
    case subscription of
        None ->
            None

        Batch subscriptions ->
            Batch (List.map (map tagger) subscriptions)

        Listen key start deliver order ->
            Listen key start (\dispatch raw -> deliver (\value -> dispatch (tagger value)) raw) order
