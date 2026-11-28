{- Vendored by dartea, an independent compiler. Not affiliated with or
   endorsed by the Elm project.
   Derived from elm-explorations/webgl -- https://github.com/elm-explorations/webgl
   Copyright (c) 2014, John P Mayer, Jr, BSD 3-Clause License.
   dartea's LICENSE carries the full text and the file-by-file list.
-}
module WebGL.Settings.StencilTest exposing
    ( test
    , Test, always, equal, never, less, greater, notEqual
    , lessOrEqual, greaterOrEqual
    , Operation, replace, keep, zero, increment, decrement, invert
    , incrementWrap, decrementWrap
    , testSeparate
    )


import WebGL.Internal as I
import WebGL.Settings exposing (Setting)


test :
    { ref : Int
    , mask : Int
    , test : Test
    , fail : Operation
    , zfail : Operation
    , zpass : Operation
    , writeMask : Int
    }
    -> Setting
test stencilTest =
    testSeparate
        { ref = stencilTest.ref, mask = stencilTest.mask, writeMask = stencilTest.writeMask }
        { test = stencilTest.test, fail = stencilTest.fail, zfail = stencilTest.zfail, zpass = stencilTest.zpass }
        { test = stencilTest.test, fail = stencilTest.fail, zfail = stencilTest.zfail, zpass = stencilTest.zpass }


type Test
    = Test Int


always : Test
always =
    Test 519


equal : Test
equal =
    Test 514


never : Test
never =
    Test 512


less : Test
less =
    Test 513


greater : Test
greater =
    Test 516


notEqual : Test
notEqual =
    Test 517


lessOrEqual : Test
lessOrEqual =
    Test 515


greaterOrEqual : Test
greaterOrEqual =
    Test 518


type Operation
    = Operation Int


replace : Operation
replace =
    Operation 7681


keep : Operation
keep =
    Operation 7680


zero : Operation
zero =
    Operation 0


increment : Operation
increment =
    Operation 7682


decrement : Operation
decrement =
    Operation 7683


invert : Operation
invert =
    Operation 5386


incrementWrap : Operation
incrementWrap =
    Operation 34055


decrementWrap : Operation
decrementWrap =
    Operation 34056


testSeparate :
    { ref : Int, mask : Int, writeMask : Int }
    -> { test : Test, fail : Operation, zfail : Operation, zpass : Operation }
    -> { test : Test, fail : Operation, zfail : Operation, zpass : Operation }
    -> Setting
testSeparate { ref, mask, writeMask } options1 options2 =
    let
        expandTest (Test expandedTest) fn =
            fn expandedTest

        expandOp (Operation op) fn =
            fn op

        expand options =
            expandTest options.test
                >> expandOp options.fail
                >> expandOp options.zfail
                >> expandOp options.zpass
    in
    I.StencilTest ref mask writeMask
        |> expand options1
        |> expand options2
