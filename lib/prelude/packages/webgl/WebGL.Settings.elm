{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/webgl -- https://github.com/elm-explorations/webgl
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module WebGL.Settings
    exposing
        ( FaceMode
        , Setting
        , back
        , colorMask
        , cullFace
        , front
        , frontAndBack
        , polygonOffset
        , sampleAlphaToCoverage
        , sampleCoverage
        , scissor
        )


import WebGL.Internal as I


type alias Setting =
    I.Setting


scissor : Int -> Int -> Int -> Int -> Setting
scissor =
    I.Scissor


colorMask : Bool -> Bool -> Bool -> Bool -> Setting
colorMask =
    I.ColorMask


polygonOffset : Float -> Float -> Setting
polygonOffset =
    I.PolygonOffset


sampleAlphaToCoverage : Setting
sampleAlphaToCoverage =
    I.SampleAlphaToCoverage


sampleCoverage : Float -> Bool -> Setting
sampleCoverage =
    I.SampleCoverage


cullFace : FaceMode -> Setting
cullFace (FaceMode faceMode) =
    I.CullFace faceMode


type FaceMode
    = FaceMode Int


front : FaceMode
front =
    FaceMode 1028


back : FaceMode
back =
    FaceMode 1029


frontAndBack : FaceMode
frontAndBack =
    FaceMode 1032
