{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/linear-algebra -- https://github.com/elm-explorations/linear-algebra
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module Math.Matrix4
    exposing
        ( Mat4
        , fromRecord
        , identity
        , inverse
        , inverseOrthonormal
        , makeBasis
        , makeFrustum
        , makeLookAt
        , makeOrtho
        , makeOrtho2D
        , makePerspective
        , makeRotate
        , makeScale
        , makeScale3
        , makeTranslate
        , makeTranslate3
        , mul
        , mulAffine
        , rotate
        , scale
        , scale3
        , toRecord
        , transform
        , translate
        , translate3
        , transpose
        )


import Math.Vector3 exposing (Vec3)


type Mat4
    = Mat4


transform : Mat4 -> Vec3 -> Vec3
transform =
    Elm.Kernel.MJS.v3mul4x4


identity : Mat4
identity =
    Elm.Kernel.MJS.m4x4identity


inverse : Mat4 -> Maybe Mat4
inverse =
    Elm.Kernel.MJS.m4x4inverse


inverseOrthonormal : Mat4 -> Mat4
inverseOrthonormal =
    Elm.Kernel.MJS.m4x4inverseOrthonormal


makeFrustum : Float -> Float -> Float -> Float -> Float -> Float -> Mat4
makeFrustum =
    Elm.Kernel.MJS.m4x4makeFrustum


makePerspective : Float -> Float -> Float -> Float -> Mat4
makePerspective =
    Elm.Kernel.MJS.m4x4makePerspective


makeOrtho : Float -> Float -> Float -> Float -> Float -> Float -> Mat4
makeOrtho =
    Elm.Kernel.MJS.m4x4makeOrtho


makeOrtho2D : Float -> Float -> Float -> Float -> Mat4
makeOrtho2D =
    Elm.Kernel.MJS.m4x4makeOrtho2D


mul : Mat4 -> Mat4 -> Mat4
mul =
    Elm.Kernel.MJS.m4x4mul


mulAffine : Mat4 -> Mat4 -> Mat4
mulAffine =
    Elm.Kernel.MJS.m4x4mulAffine


makeRotate : Float -> Vec3 -> Mat4
makeRotate =
    Elm.Kernel.MJS.m4x4makeRotate


rotate : Float -> Vec3 -> Mat4 -> Mat4
rotate =
    Elm.Kernel.MJS.m4x4rotate


makeScale3 : Float -> Float -> Float -> Mat4
makeScale3 =
    Elm.Kernel.MJS.m4x4makeScale3


makeScale : Vec3 -> Mat4
makeScale =
    Elm.Kernel.MJS.m4x4makeScale


scale3 : Float -> Float -> Float -> Mat4 -> Mat4
scale3 =
    Elm.Kernel.MJS.m4x4scale3


scale : Vec3 -> Mat4 -> Mat4
scale =
    Elm.Kernel.MJS.m4x4scale


makeTranslate3 : Float -> Float -> Float -> Mat4
makeTranslate3 =
    Elm.Kernel.MJS.m4x4makeTranslate3


makeTranslate : Vec3 -> Mat4
makeTranslate =
    Elm.Kernel.MJS.m4x4makeTranslate


translate3 : Float -> Float -> Float -> Mat4 -> Mat4
translate3 =
    Elm.Kernel.MJS.m4x4translate3


translate : Vec3 -> Mat4 -> Mat4
translate =
    Elm.Kernel.MJS.m4x4translate


makeLookAt : Vec3 -> Vec3 -> Vec3 -> Mat4
makeLookAt =
    Elm.Kernel.MJS.m4x4makeLookAt


transpose : Mat4 -> Mat4
transpose =
    Elm.Kernel.MJS.m4x4transpose


makeBasis : Vec3 -> Vec3 -> Vec3 -> Mat4
makeBasis =
    Elm.Kernel.MJS.m4x4makeBasis


toRecord : Mat4 -> { m11 : Float, m21 : Float, m31 : Float, m41 : Float, m12 : Float, m22 : Float, m32 : Float, m42 : Float, m13 : Float, m23 : Float, m33 : Float, m43 : Float, m14 : Float, m24 : Float, m34 : Float, m44 : Float }
toRecord =
    Elm.Kernel.MJS.m4x4toRecord


fromRecord : { m11 : Float, m21 : Float, m31 : Float, m41 : Float, m12 : Float, m22 : Float, m32 : Float, m42 : Float, m13 : Float, m23 : Float, m33 : Float, m43 : Float, m14 : Float, m24 : Float, m34 : Float, m44 : Float } -> Mat4
fromRecord =
    Elm.Kernel.MJS.m4x4fromRecord
