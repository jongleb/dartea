module Platform exposing (ProcessId, Program, Task, worker)

import Platform.Cmd exposing (Cmd)
import Platform.Sub exposing (Sub)


type alias Headless flags model msg =
    { init : flags -> ( model, Cmd msg )
    , update : msg -> model -> ( model, Cmd msg )
    , subscriptions : model -> Sub msg
    }


type Program flags model msg
    = Program
    | Worker (Headless flags model msg)


worker : Headless flags model msg -> Program flags model msg
worker =
    Worker


type Task err ok
    = Task


type ProcessId
    = ProcessId
