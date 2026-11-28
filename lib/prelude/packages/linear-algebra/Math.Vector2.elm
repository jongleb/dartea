{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/linear-algebra -- https://github.com/elm-explorations/linear-algebra
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module Math.Vector2
    exposing
        ( Vec2
        , add
        , direction
        , distance
        , distanceSquared
        , dot
        , fromRecord
        , getX
        , getY
        , length
        , lengthSquared
        , negate
        , normalize
        , scale
        , setX
        , setY
        , sub
        , toRecord
        , vec2
        )


type Vec2
    = Vec2


vec2 : Float -> Float -> Vec2
vec2 =
    Elm.Kernel.MJS.v2


getX : Vec2 -> Float
getX =
    Elm.Kernel.MJS.v2getX


getY : Vec2 -> Float
getY =
    Elm.Kernel.MJS.v2getY


setX : Float -> Vec2 -> Vec2
setX =
    Elm.Kernel.MJS.v2setX


setY : Float -> Vec2 -> Vec2
setY =
    Elm.Kernel.MJS.v2setY


toRecord : Vec2 -> { x : Float, y : Float }
toRecord =
    Elm.Kernel.MJS.v2toRecord


fromRecord : { x : Float, y : Float } -> Vec2
fromRecord =
    Elm.Kernel.MJS.v2fromRecord


add : Vec2 -> Vec2 -> Vec2
add =
    Elm.Kernel.MJS.v2add


sub : Vec2 -> Vec2 -> Vec2
sub =
    Elm.Kernel.MJS.v2sub


negate : Vec2 -> Vec2
negate =
    Elm.Kernel.MJS.v2negate


direction : Vec2 -> Vec2 -> Vec2
direction =
    Elm.Kernel.MJS.v2direction


length : Vec2 -> Float
length =
    Elm.Kernel.MJS.v2length


lengthSquared : Vec2 -> Float
lengthSquared =
    Elm.Kernel.MJS.v2lengthSquared


distance : Vec2 -> Vec2 -> Float
distance =
    Elm.Kernel.MJS.v2distance


distanceSquared : Vec2 -> Vec2 -> Float
distanceSquared =
    Elm.Kernel.MJS.v2distanceSquared


normalize : Vec2 -> Vec2
normalize =
    Elm.Kernel.MJS.v2normalize


scale : Float -> Vec2 -> Vec2
scale =
    Elm.Kernel.MJS.v2scale


dot : Vec2 -> Vec2 -> Float
dot =
    Elm.Kernel.MJS.v2dot
