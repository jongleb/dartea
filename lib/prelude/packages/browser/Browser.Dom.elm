{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.

   Derived from elm/browser -- https://github.com/elm/browser
   Copyright 2017-present Evan Czaplicki, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}


module Browser.Dom exposing
    ( focus, blur, Error(..)
    , getViewport, Viewport, getViewportOf
    , setViewport, setViewportOf
    , getElement, Element
    )


import Task exposing (Task)


focus : String -> Task Error ()
focus =
    Elm.Kernel.Browser.call "focus"


blur : String -> Task Error ()
blur =
    Elm.Kernel.Browser.call "blur"


type Error
    = NotFound String


getViewport : Task x Viewport
getViewport =
    Elm.Kernel.Browser.withWindow Elm.Kernel.Browser.getViewport


type alias Viewport =
    { scene :
        { width : Float
        , height : Float
        }
    , viewport :
        { x : Float
        , y : Float
        , width : Float
        , height : Float
        }
    }


getViewportOf : String -> Task Error Viewport
getViewportOf =
    Elm.Kernel.Browser.getViewportOf


setViewport : Float -> Float -> Task x ()
setViewport =
    Elm.Kernel.Browser.setViewport


setViewportOf : String -> Float -> Float -> Task Error ()
setViewportOf =
    Elm.Kernel.Browser.setViewportOf


getElement : String -> Task Error Element
getElement =
    Elm.Kernel.Browser.getElement


type alias Element =
    { scene :
        { width : Float
        , height : Float
        }
    , viewport :
        { x : Float
        , y : Float
        , width : Float
        , height : Float
        }
    , element :
        { x : Float
        , y : Float
        , width : Float
        , height : Float
        }
    }
