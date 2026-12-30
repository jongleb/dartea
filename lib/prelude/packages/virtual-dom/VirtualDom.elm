module VirtualDom exposing
    ( Attribute, Handler(..), Node, attribute, attributeNS, keyedNode
    , keyedNodeNS, lazy, lazy2, lazy3, lazy4, lazy5, lazy6, lazy7, lazy8, map
    , mapAttribute, node, nodeNS, on, property, style, text
    )

import Basics exposing (..)
import Json.Decode
import Json.Encode


type Node msg
    = Node


type Attribute msg
    = Attribute


node : String -> List (Attribute msg) -> List (Node msg) -> Node msg
node tag =
    Elm.Kernel.VirtualDom.node (Elm.Kernel.VirtualDom.noScript tag)


nodeNS :
    String
    -> String
    -> List (Attribute msg)
    -> List (Node msg)
    -> Node msg
nodeNS namespace tag =
    Elm.Kernel.VirtualDom.nodeNS namespace (Elm.Kernel.VirtualDom.noScript tag)


keyedNode :
    String
    -> List (Attribute msg)
    -> List ( String, Node msg )
    -> Node msg
keyedNode tag =
    Elm.Kernel.VirtualDom.keyedNode (Elm.Kernel.VirtualDom.noScript tag)


keyedNodeNS :
    String
    -> String
    -> List (Attribute msg)
    -> List ( String, Node msg )
    -> Node msg
keyedNodeNS namespace tag =
    Elm.Kernel.VirtualDom.keyedNodeNS namespace (Elm.Kernel.VirtualDom.noScript tag)


text : String -> Node msg
text =
    Elm.Kernel.VirtualDom.text


attribute : String -> String -> Attribute msg
attribute key value =
    Elm.Kernel.VirtualDom.attribute (Elm.Kernel.VirtualDom.noOnOrFormAction key)
        (Elm.Kernel.VirtualDom.noJavaScriptOrHtmlUri value)


attributeNS : String -> String -> String -> Attribute msg
attributeNS namespace key value =
    Elm.Kernel.VirtualDom.attributeNS namespace (Elm.Kernel.VirtualDom.noOnOrFormAction key)
        (Elm.Kernel.VirtualDom.noJavaScriptOrHtmlUri value)


property : String -> Json.Encode.Value -> Attribute msg
property key value =
    Elm.Kernel.VirtualDom.property (Elm.Kernel.VirtualDom.noInnerHtmlOrFormAction key)
        (Elm.Kernel.VirtualDom.noJavaScriptOrHtmlJson value)


style : String -> String -> Attribute msg
style =
    Elm.Kernel.VirtualDom.style


type Handler msg
    = Normal (Json.Decode.Decoder msg)
    | MayStopPropagation (Json.Decode.Decoder ( msg, Bool ))
    | MayPreventDefault (Json.Decode.Decoder ( msg, Bool ))
    | Custom
        (Json.Decode.Decoder
            { message : msg, stopPropagation : Bool, preventDefault : Bool }
        )


on : String -> Handler msg -> Attribute msg
on =
    Elm.Kernel.VirtualDom.on


map : (a -> msg) -> Node a -> Node msg
map =
    Elm.Kernel.VirtualDom.map


mapAttribute : (a -> b) -> Attribute a -> Attribute b
mapAttribute =
    Elm.Kernel.VirtualDom.mapAttribute


lazy : (a -> Node msg) -> a -> Node msg
lazy =
    Elm.Kernel.VirtualDom.lazy


lazy2 : (a -> b -> Node msg) -> a -> b -> Node msg
lazy2 =
    Elm.Kernel.VirtualDom.lazy2


lazy3 : (a -> b -> c -> Node msg) -> a -> b -> c -> Node msg
lazy3 =
    Elm.Kernel.VirtualDom.lazy3


lazy4 : (a -> b -> c -> d -> Node msg) -> a -> b -> c -> d -> Node msg
lazy4 =
    Elm.Kernel.VirtualDom.lazy4


lazy5 : (a -> b -> c -> d -> e -> Node msg) -> a -> b -> c -> d -> e -> Node msg
lazy5 =
    Elm.Kernel.VirtualDom.lazy5


lazy6 :
    (a -> b -> c -> d -> e -> f -> Node msg)
    -> a
    -> b
    -> c
    -> d
    -> e
    -> f
    -> Node msg
lazy6 =
    Elm.Kernel.VirtualDom.lazy6


lazy7 :
    (a -> b -> c -> d -> e -> f -> g -> Node msg)
    -> a
    -> b
    -> c
    -> d
    -> e
    -> f
    -> g
    -> Node msg
lazy7 =
    Elm.Kernel.VirtualDom.lazy7


lazy8 :
    (a -> b -> c -> d -> e -> f -> g -> h -> Node msg)
    -> a
    -> b
    -> c
    -> d
    -> e
    -> f
    -> g
    -> h
    -> Node msg
lazy8 =
    Elm.Kernel.VirtualDom.lazy8
