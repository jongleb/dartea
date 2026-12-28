module Json.Encode exposing
    ( Value, array, bool, dict, encode, float, int, list, null, object, set, string )

import Array exposing (Array)
import Basics exposing (..)
import Dict exposing (Dict)
import List
import Set exposing (Set)


type Value
    = Value


string : String -> Value
string =
    Elm.Kernel.Json.identity


int : Int -> Value
int =
    Elm.Kernel.Json.identity


float : Float -> Value
float =
    Elm.Kernel.Json.identity


bool : Bool -> Value
bool =
    Elm.Kernel.Json.identity


null : Value
null =
    Elm.Kernel.Json.unsafeParse "null"


list : (a -> Value) -> List a -> Value
list encoder items =
    Elm.Kernel.Json.array (List.map encoder items)


array : (a -> Value) -> Array a -> Value
array encoder items =
    list encoder (Array.toList items)


set : (a -> Value) -> Set a -> Value
set encoder items =
    list encoder (Set.toList items)


object : List ( String, Value ) -> Value
object =
    Elm.Kernel.Json.record


dict : (k -> String) -> (v -> Value) -> Dict k v -> Value
dict toKey toValue dictionary =
    object (List.map (\( key, value ) -> ( toKey key, toValue value )) (Dict.toList dictionary))


encode : Int -> Value -> String
encode =
    Elm.Kernel.Json.stringify
