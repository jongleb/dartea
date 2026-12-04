{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/webgl -- https://github.com/elm-explorations/webgl
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module WebGL.Settings.DepthTest exposing
    ( default
    , Options, less, never, always, equal, greater, notEqual
    , lessOrEqual, greaterOrEqual
    )


import WebGL.Internal as I
import WebGL.Settings exposing (Setting)


default : Setting
default =
    less { write = True, near = 0, far = 1 }


type alias Options =
    { write : Bool
    , near : Float
    , far : Float
    }


less : Options -> Setting
less { write, near, far } =
    I.DepthTest 513 write near far


never : Options -> Setting
never { write, near, far } =
    I.DepthTest 512 write near far


always : Options -> Setting
always { write, near, far } =
    I.DepthTest 519 write near far


equal : Options -> Setting
equal { write, near, far } =
    I.DepthTest 514 write near far


greater : Options -> Setting
greater { write, near, far } =
    I.DepthTest 516 write near far


notEqual : Options -> Setting
notEqual { write, near, far } =
    I.DepthTest 517 write near far


lessOrEqual : Options -> Setting
lessOrEqual { write, near, far } =
    I.DepthTest 515 write near far


greaterOrEqual : Options -> Setting
greaterOrEqual { write, near, far } =
    I.DepthTest 518 write near far
