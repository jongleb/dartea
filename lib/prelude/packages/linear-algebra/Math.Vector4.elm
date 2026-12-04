{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/linear-algebra -- https://github.com/elm-explorations/linear-algebra
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module Math.Vector4
    exposing
        ( Vec4
        , add
        , direction
        , distance
        , distanceSquared
        , dot
        , fromRecord
        , getW
        , getX
        , getY
        , getZ
        , length
        , lengthSquared
        , negate
        , normalize
        , scale
        , setW
        , setX
        , setY
        , setZ
        , sub
        , toRecord
        , vec4
        )


type Vec4
    = Vec4


vec4 : Float -> Float -> Float -> Float -> Vec4
vec4 =
    Elm.Kernel.MJS.v4


getX : Vec4 -> Float
getX =
    Elm.Kernel.MJS.v4getX


getY : Vec4 -> Float
getY =
    Elm.Kernel.MJS.v4getY


getZ : Vec4 -> Float
getZ =
    Elm.Kernel.MJS.v4getZ


getW : Vec4 -> Float
getW =
    Elm.Kernel.MJS.v4getW


setX : Float -> Vec4 -> Vec4
setX =
    Elm.Kernel.MJS.v4setX


setY : Float -> Vec4 -> Vec4
setY =
    Elm.Kernel.MJS.v4setY


setZ : Float -> Vec4 -> Vec4
setZ =
    Elm.Kernel.MJS.v4setZ


setW : Float -> Vec4 -> Vec4
setW =
    Elm.Kernel.MJS.v4setW


toRecord : Vec4 -> { x : Float, y : Float, z : Float, w : Float }
toRecord =
    Elm.Kernel.MJS.v4toRecord


fromRecord : { x : Float, y : Float, z : Float, w : Float } -> Vec4
fromRecord =
    Elm.Kernel.MJS.v4fromRecord


add : Vec4 -> Vec4 -> Vec4
add =
    Elm.Kernel.MJS.v4add


sub : Vec4 -> Vec4 -> Vec4
sub =
    Elm.Kernel.MJS.v4sub


negate : Vec4 -> Vec4
negate =
    Elm.Kernel.MJS.v4negate


direction : Vec4 -> Vec4 -> Vec4
direction =
    Elm.Kernel.MJS.v4direction


length : Vec4 -> Float
length =
    Elm.Kernel.MJS.v4length


lengthSquared : Vec4 -> Float
lengthSquared =
    Elm.Kernel.MJS.v4lengthSquared


distance : Vec4 -> Vec4 -> Float
distance =
    Elm.Kernel.MJS.v4distance


distanceSquared : Vec4 -> Vec4 -> Float
distanceSquared =
    Elm.Kernel.MJS.v4distanceSquared


normalize : Vec4 -> Vec4
normalize =
    Elm.Kernel.MJS.v4normalize


scale : Float -> Vec4 -> Vec4
scale =
    Elm.Kernel.MJS.v4scale


dot : Vec4 -> Vec4 -> Float
dot =
    Elm.Kernel.MJS.v4dot
