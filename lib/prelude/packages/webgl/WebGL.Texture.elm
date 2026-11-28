{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/webgl -- https://github.com/elm-explorations/webgl
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module WebGL.Texture
    exposing
        ( Bigger
        , Error(..)
        , Options
        , Resize
        , Smaller
        , Texture
        , Wrap
        , clampToEdge
        , defaultOptions
        , linear
        , linearMipmapLinear
        , linearMipmapNearest
        , load
        , loadWith
        , mirroredRepeat
        , nearest
        , nearestMipmapLinear
        , nearestMipmapNearest
        , nonPowerOfTwoOptions
        , repeat
        , size
        )


import Task exposing (Task)


type Texture
    = Texture


load : String -> Task Error Texture
load =
    loadWith defaultOptions


type Error
    = LoadError
    | SizeError Int Int


loadWith : Options -> String -> Task Error Texture
loadWith { magnify, minify, horizontalWrap, verticalWrap, flipY } url =
    let
        expand (Resize mag) (Resize min) (Wrap hor) (Wrap vert) =
            Elm.Kernel.Texture.load mag min hor vert flipY url
    in
    expand magnify minify horizontalWrap verticalWrap


type alias Options =
    { magnify : Resize Bigger
    , minify : Resize Smaller
    , horizontalWrap : Wrap
    , verticalWrap : Wrap
    , flipY : Bool
    }


defaultOptions : Options
defaultOptions =
    { magnify = linear
    , minify = nearestMipmapLinear
    , horizontalWrap = repeat
    , verticalWrap = repeat
    , flipY = True
    }


nonPowerOfTwoOptions : Options
nonPowerOfTwoOptions =
    { magnify = linear
    , minify = nearest
    , horizontalWrap = clampToEdge
    , verticalWrap = clampToEdge
    , flipY = True
    }


-- RESIZING


type Resize a
    = Resize Int


linear : Resize a
linear =
    Resize 9729


nearest : Resize a
nearest =
    Resize 9728


nearestMipmapNearest : Resize Smaller
nearestMipmapNearest =
    Resize 9984


linearMipmapNearest : Resize Smaller
linearMipmapNearest =
    Resize 9985


nearestMipmapLinear : Resize Smaller
nearestMipmapLinear =
    Resize 9986


linearMipmapLinear : Resize Smaller
linearMipmapLinear =
    Resize 9987


type Bigger
    = Bigger


type Smaller
    = Smaller


type Wrap
    = Wrap Int


repeat : Wrap
repeat =
    Wrap 10497


clampToEdge : Wrap
clampToEdge =
    Wrap 33071


mirroredRepeat : Wrap
mirroredRepeat =
    Wrap 33648


size : Texture -> ( Int, Int )
size =
    Elm.Kernel.Texture.size
