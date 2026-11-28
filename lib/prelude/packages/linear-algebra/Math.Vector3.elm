{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/linear-algebra -- https://github.com/elm-explorations/linear-algebra
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module Math.Vector3
    exposing
        ( Vec3
        , add
        , cross
        , direction
        , distance
        , distanceSquared
        , dot
        , fromRecord
        , getX
        , getY
        , getZ
        , i
        , j
        , k
        , length
        , lengthSquared
        , negate
        , normalize
        , scale
        , setX
        , setY
        , setZ
        , sub
        , toRecord
        , vec3
        )


type Vec3
    = Vec3


vec3 : Float -> Float -> Float -> Vec3
vec3 =
    Elm.Kernel.MJS.v3


i : Vec3
i =
    Elm.Kernel.MJS.v3 1 0 0


j : Vec3
j =
    Elm.Kernel.MJS.v3 0 1 0


k : Vec3
k =
    Elm.Kernel.MJS.v3 0 0 1


getX : Vec3 -> Float
getX =
    Elm.Kernel.MJS.v3getX


getY : Vec3 -> Float
getY =
    Elm.Kernel.MJS.v3getY


getZ : Vec3 -> Float
getZ =
    Elm.Kernel.MJS.v3getZ


setX : Float -> Vec3 -> Vec3
setX =
    Elm.Kernel.MJS.v3setX


setY : Float -> Vec3 -> Vec3
setY =
    Elm.Kernel.MJS.v3setY


setZ : Float -> Vec3 -> Vec3
setZ =
    Elm.Kernel.MJS.v3setZ


toRecord : Vec3 -> { x : Float, y : Float, z : Float }
toRecord =
    Elm.Kernel.MJS.v3toRecord


fromRecord : { x : Float, y : Float, z : Float } -> Vec3
fromRecord =
    Elm.Kernel.MJS.v3fromRecord


add : Vec3 -> Vec3 -> Vec3
add =
    Elm.Kernel.MJS.v3add


sub : Vec3 -> Vec3 -> Vec3
sub =
    Elm.Kernel.MJS.v3sub


negate : Vec3 -> Vec3
negate =
    Elm.Kernel.MJS.v3negate


direction : Vec3 -> Vec3 -> Vec3
direction =
    Elm.Kernel.MJS.v3direction


length : Vec3 -> Float
length =
    Elm.Kernel.MJS.v3length


lengthSquared : Vec3 -> Float
lengthSquared =
    Elm.Kernel.MJS.v3lengthSquared


distance : Vec3 -> Vec3 -> Float
distance =
    Elm.Kernel.MJS.v3distance


distanceSquared : Vec3 -> Vec3 -> Float
distanceSquared =
    Elm.Kernel.MJS.v3distanceSquared


normalize : Vec3 -> Vec3
normalize =
    Elm.Kernel.MJS.v3normalize


scale : Float -> Vec3 -> Vec3
scale =
    Elm.Kernel.MJS.v3scale


dot : Vec3 -> Vec3 -> Float
dot =
    Elm.Kernel.MJS.v3dot


cross : Vec3 -> Vec3 -> Vec3
cross =
    Elm.Kernel.MJS.v3cross
