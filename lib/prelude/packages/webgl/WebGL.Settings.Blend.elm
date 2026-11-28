{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/webgl -- https://github.com/elm-explorations/webgl
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module WebGL.Settings.Blend
    exposing
        ( Blender
        , Factor
        , add
        , constantAlpha
        , constantColor
        , custom
        , customAdd
        , customReverseSubtract
        , customSubtract
        , dstAlpha
        , dstColor
        , one
        , oneMinusConstantAlpha
        , oneMinusConstantColor
        , oneMinusDstAlpha
        , oneMinusDstColor
        , oneMinusSrcAlpha
        , oneMinusSrcColor
        , reverseSubtract
        , srcAlpha
        , srcAlphaSaturate
        , srcColor
        , subtract
        , zero
        )


import WebGL.Internal as I
import WebGL.Settings exposing (Setting)


add : Factor -> Factor -> Setting
add factor1 factor2 =
    custom
        { r = 0
        , g = 0
        , b = 0
        , a = 0
        , color = customAdd factor1 factor2
        , alpha = customAdd factor1 factor2
        }


subtract : Factor -> Factor -> Setting
subtract factor1 factor2 =
    custom
        { r = 0
        , g = 0
        , b = 0
        , a = 0
        , color = customSubtract factor1 factor2
        , alpha = customSubtract factor1 factor2
        }


reverseSubtract : Factor -> Factor -> Setting
reverseSubtract factor1 factor2 =
    custom
        { r = 0
        , g = 0
        , b = 0
        , a = 0
        , color = customReverseSubtract factor1 factor2
        , alpha = customReverseSubtract factor1 factor2
        }


type Factor
    = Factor Int


zero : Factor
zero =
    Factor 0


one : Factor
one =
    Factor 1


srcColor : Factor
srcColor =
    Factor 768


oneMinusSrcColor : Factor
oneMinusSrcColor =
    Factor 769


dstColor : Factor
dstColor =
    Factor 774


oneMinusDstColor : Factor
oneMinusDstColor =
    Factor 775


srcAlpha : Factor
srcAlpha =
    Factor 770


oneMinusSrcAlpha : Factor
oneMinusSrcAlpha =
    Factor 771


dstAlpha : Factor
dstAlpha =
    Factor 772


oneMinusDstAlpha : Factor
oneMinusDstAlpha =
    Factor 773


srcAlphaSaturate : Factor
srcAlphaSaturate =
    Factor 776


-- BLENDING WITH CONSTANT COLORS


custom :
    { r : Float
    , g : Float
    , b : Float
    , a : Float
    , color : Blender
    , alpha : Blender
    }
    -> Setting
custom { r, g, b, a, color, alpha } =
    let
        expand (Blender eq1 f11 f12) (Blender eq2 f21 f22) =
            I.Blend eq1 f11 f12 eq2 f21 f22 r g b a
    in
    expand color alpha


type Blender
    = Blender Int Int Int


customAdd : Factor -> Factor -> Blender
customAdd (Factor factor1) (Factor factor2) =
    Blender 32774 factor1 factor2


customSubtract : Factor -> Factor -> Blender
customSubtract (Factor factor1) (Factor factor2) =
    Blender 32778 factor1 factor2


customReverseSubtract : Factor -> Factor -> Blender
customReverseSubtract (Factor factor1) (Factor factor2) =
    Blender 32779 factor1 factor2


constantColor : Factor
constantColor =
    Factor 32769


oneMinusConstantColor : Factor
oneMinusConstantColor =
    Factor 32770


constantAlpha : Factor
constantAlpha =
    Factor 32771


oneMinusConstantAlpha : Factor
oneMinusConstantAlpha =
    Factor 32772
