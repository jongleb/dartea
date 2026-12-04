{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/webgl -- https://github.com/elm-explorations/webgl
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module WebGL exposing
    ( Mesh, triangles
    , Shader
    , Entity, entity
    , toHtml
    , entityWith, toHtmlWith, Option, alpha, depth, stencil, antialias
    , clearColor, preserveDrawingBuffer
    , indexedTriangles, lines, lineStrip, lineLoop, points, triangleFan
    , triangleStrip
    )


import Html exposing (Attribute, Html)
import WebGL.Internal as I
import WebGL.Settings exposing (Setting)
import WebGL.Settings.DepthTest as DepthTest


type Mesh attributes
    = Mesh1 RenderInfo (List attributes)
    | Mesh2 RenderInfo (List ( attributes, attributes ))
    | Mesh3 RenderInfo (List ( attributes, attributes, attributes ))
    | MeshIndexed3 RenderInfo (List attributes) (List ( Int, Int, Int ))


type alias RenderInfo =
    { mode : Int
    , elemSize : Int
    , indexSize : Int
    }


triangles : List ( attributes, attributes, attributes ) -> Mesh attributes
triangles =
    Mesh3 { mode = 0x04, elemSize = 3, indexSize = 0 }


triangleStrip : List attributes -> Mesh attributes
triangleStrip =
    Mesh1 { mode = 0x05, elemSize = 1, indexSize = 0 }


triangleFan : List attributes -> Mesh attributes
triangleFan =
    Mesh1 { mode = 0x06, elemSize = 1, indexSize = 0 }


indexedTriangles : List attributes -> List ( Int, Int, Int ) -> Mesh attributes
indexedTriangles =
    MeshIndexed3 { mode = 0x04, elemSize = 1, indexSize = 3 }


lines : List ( attributes, attributes ) -> Mesh attributes
lines =
    Mesh2 { mode = 0x01, elemSize = 2, indexSize = 0 }


lineStrip : List attributes -> Mesh attributes
lineStrip =
    Mesh1 { mode = 0x03, elemSize = 1, indexSize = 0 }


lineLoop : List attributes -> Mesh attributes
lineLoop =
    Mesh1 { mode = 0x02, elemSize = 1, indexSize = 0 }


points : List attributes -> Mesh attributes
points =
    Mesh1 { mode = 0x00, elemSize = 1, indexSize = 0 }


type Shader attributes uniforms varyings
    = Shader


type Entity
    = Entity


entity :
    Shader attributes uniforms varyings
    -> Shader {} uniforms varyings
    -> Mesh attributes
    -> uniforms
    -> Entity
entity =
    entityWith [ DepthTest.default ]


entityWith :
    List Setting
    -> Shader attributes uniforms varyings
    -> Shader {} uniforms varyings
    -> Mesh attributes
    -> uniforms
    -> Entity
entityWith =
    Elm.Kernel.WebGL.entity


toHtml : List (Attribute msg) -> List Entity -> Html msg
toHtml =
    toHtmlWith [ alpha True, antialias, depth 1 ]


toHtmlWith : List Option -> List (Attribute msg) -> List Entity -> Html msg
toHtmlWith options attributes entities =
    Elm.Kernel.WebGL.toHtml I.enableOption I.enableSetting options attributes entities


type alias Option =
    I.Option


alpha : Bool -> Option
alpha =
    I.Alpha


depth : Float -> Option
depth =
    I.Depth


stencil : Int -> Option
stencil =
    I.Stencil


antialias : Option
antialias =
    I.Antialias


clearColor : Float -> Float -> Float -> Float -> Option
clearColor =
    I.ClearColor


preserveDrawingBuffer : Option
preserveDrawingBuffer =
    I.PreserveDrawingBuffer
