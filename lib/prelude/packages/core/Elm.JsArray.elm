{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/core -- https://github.com/elm/core
   Copyright 2014-present Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Elm.JsArray
    exposing
        ( JsArray
        , empty
        , singleton
        , length
        , initialize
        , initializeFromList
        , unsafeGet
        , unsafeSet
        , push
        , foldl
        , foldr
        , map
        , indexedMap
        , slice
        , appendN
        )


import Basics exposing (..)


type JsArray a
    = JsArray a


empty : JsArray a
empty =
    Elm.Kernel.JsArray.empty


singleton : a -> JsArray a
singleton =
    Elm.Kernel.JsArray.singleton


length : JsArray a -> Int
length =
    Elm.Kernel.JsArray.length


initialize : Int -> Int -> (Int -> a) -> JsArray a
initialize =
    Elm.Kernel.JsArray.initialize


initializeFromList : Int -> List a -> ( JsArray a, List a )
initializeFromList =
    Elm.Kernel.JsArray.initializeFromList


unsafeGet : Int -> JsArray a -> a
unsafeGet =
    Elm.Kernel.JsArray.unsafeGet


unsafeSet : Int -> a -> JsArray a -> JsArray a
unsafeSet =
    Elm.Kernel.JsArray.unsafeSet


push : a -> JsArray a -> JsArray a
push =
    Elm.Kernel.JsArray.push


foldl : (a -> b -> b) -> b -> JsArray a -> b
foldl =
    Elm.Kernel.JsArray.foldl


foldr : (a -> b -> b) -> b -> JsArray a -> b
foldr =
    Elm.Kernel.JsArray.foldr


map : (a -> b) -> JsArray a -> JsArray b
map =
    Elm.Kernel.JsArray.map


indexedMap : (Int -> a -> b) -> Int -> JsArray a -> JsArray b
indexedMap =
    Elm.Kernel.JsArray.indexedMap


slice : Int -> Int -> JsArray a -> JsArray a
slice =
    Elm.Kernel.JsArray.slice


appendN : Int -> JsArray a -> JsArray a -> JsArray a
appendN =
    Elm.Kernel.JsArray.appendN
