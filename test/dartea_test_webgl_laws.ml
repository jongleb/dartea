open QCheck2

type kind = Int | Float | Vec2 | Vec3 | Vec4 | Mat4 | Texture

let elm_type = function
  | Int -> "Int"
  | Float -> "Float"
  | Vec2 -> "Vec2"
  | Vec3 -> "Vec3"
  | Vec4 -> "Vec4"
  | Mat4 -> "Mat4"
  | Texture -> "Texture"

let rec gen_value ~n kind =
  let number =
    Gen.oneof [ Gen.oneof_list [ "0"; "1"; "0.5"; "2.25"; "(-3)" ]; Gen.return (Printf.sprintf "(toFloat %s)" n); Gen.map (fun by -> Printf.sprintf "(toFloat %s * %s)" n by) (Gen.oneof_list [ "0.1"; "7" ]) ]
  in
  match kind with
  | Int -> Gen.oneof_list [ "0"; "3"; n; Printf.sprintf "(modBy 2 %s)" n ]
  | Float -> number
  | Vec2 -> Gen.map2 (Printf.sprintf "(vec2 %s %s)") number number
  | Vec3 ->
      Gen.oneof
        [
          Gen.map3 (Printf.sprintf "(vec3 %s %s %s)") number number number;
          Gen.map2 (Printf.sprintf "(V3.cross (vec3 1 %s 2) (vec3 %s 0 1))") number number;
          Gen.map2 (fun by from -> Printf.sprintf "(V3.scale %s (V3.normalize (vec3 1 2 %s)))" by from) number number;
        ]
  | Vec4 -> Gen.map2 (Printf.sprintf "(vec4 %s 1 %s 0)") number number
  | Mat4 ->
      let basic =
        Gen.oneof
          [
            Gen.return "M4.identity";
            Gen.map3 (Printf.sprintf "(M4.makeTranslate3 %s %s %s)") number number number;
            Gen.map (Printf.sprintf "(M4.makeRotate %s (vec3 0 1 0))") number;
            Gen.map (Printf.sprintf "(M4.makeScale3 2 %s 1)") number;
            Gen.return "(M4.makePerspective 45 1.5 0.01 100)";
            Gen.map (Printf.sprintf "(M4.makeLookAt (vec3 %s 1 5) (vec3 0 0 0) (vec3 0 1 0))") number;
          ]
      in
      Gen.oneof
        [
          basic;
          Gen.map2 (Printf.sprintf "(M4.mul %s %s)") basic basic;
          Gen.map (Printf.sprintf "(Maybe.withDefault M4.identity (M4.inverse %s))") basic;
          Gen.map (Printf.sprintf "(M4.transpose %s)") basic;
        ]
  | Texture -> Gen.oneof_list [ "one"; "two" ]

and gen_record ~n fields =
  Gen.map
    (fun values -> "{ " ^ String.concat ", " values ^ " }")
    (Gen.flatten_list (List.map (fun (name, kind) -> Gen.map (Printf.sprintf "%s = %s" name) (gen_value ~n kind)) fields))

let gen_fields ~prefix kinds =
  Gen.map (List.mapi (fun at kind -> (Printf.sprintf "%s%d" prefix at, kind))) (Gen.list_size (Gen.int_range 1 4) (Gen.oneof_list kinds))

let gen_some items =
  Gen.map (List.filter_map Fun.id) (Gen.flatten_list (List.map (fun item -> Gen.map (function `Kept -> Some item | `Left -> None) (Gen.oneof_list [ `Kept; `Kept; `Left ])) items))

let gen_shaders ~vertex ~uniforms at =
  let glsl kind =
    match kind with Texture -> "sampler2D" | Int | Float | Vec2 | Vec3 | Vec4 | Mat4 -> String.lowercase_ascii (elm_type kind)
  in
  let declared word = List.map (fun (name, kind) -> Printf.sprintf "%s %s %s;" word (glsl kind) name) in
  let shader ~name ~typ ~lines ~body =
    Printf.sprintf "%s%d : Shader %s\n%s%d =\n    [glsl|\nprecision mediump float;\n%s\nvoid main () {\n    %s\n}\n|]\n" name at typ name at (String.concat "\n" lines) body
  in
  Gen.map3
    (fun attributes (first, second) varyings ->
      let varying = "{ " ^ String.concat ", " (List.map (fun (name, kind) -> name ^ " : " ^ elm_type kind) varyings) ^ " }" in
      shader ~name:"vertex" ~typ:("Vertex Uniforms " ^ varying)
        ~lines:(declared "attribute" attributes @ declared "uniform" first @ declared "varying" varyings)
        ~body:"gl_Position = vec4(0.0, 0.0, 0.0, 1.0);"
      ^ "\n\n"
      ^ shader ~name:"fragment" ~typ:("{} Uniforms " ^ varying)
          ~lines:(declared "uniform" second @ declared "varying" varyings)
          ~body:"gl_FragColor = vec4(1.0);")
    (gen_some vertex)
    (Gen.pair (gen_some uniforms) (gen_some uniforms))
    (Gen.oneof_list [ []; [ ("tint", Vec3) ]; [ ("shade", Float); ("spot", Vec2) ] ])

let gen_mesh ~vertex at =
  let point = gen_record ~n:"n" vertex in
  let listed low high gen = Gen.map (fun all -> "[ " ^ String.concat ", " all ^ " ]") (Gen.list_size (Gen.int_range low high) gen) in
  let tuple gen count = Gen.map (fun all -> "( " ^ String.concat ", " all ^ " )") (Gen.list_size (Gen.return count) gen) in
  let index = Gen.map string_of_int (Gen.int_range 0 3) in
  Gen.map
    (fun body -> Printf.sprintf "mesh%d : Int -> Mesh Vertex\nmesh%d n =\n    %s\n\n\nkept%d : Mesh Vertex\nkept%d =\n    mesh%d %d\n" at at body at at at at)
    (Gen.oneof
       [
         Gen.map (Printf.sprintf "WebGL.triangles %s") (listed 0 2 (tuple point 3));
         Gen.map (Printf.sprintf "WebGL.lines %s") (listed 0 2 (tuple point 2));
         Gen.map2 (Printf.sprintf "WebGL.%s %s") (Gen.oneof_list [ "triangleStrip"; "triangleFan"; "lineStrip"; "lineLoop"; "points" ]) (listed 0 4 point);
         Gen.map2 (Printf.sprintf "WebGL.indexedTriangles %s %s") (listed 0 4 point) (listed 0 3 (tuple index 3));
       ])

let gen_setting =
  let truth = Gen.oneof_list [ "True"; "False"; "(modBy 2 model.n == 0)" ] in
  let share = Gen.oneof_list [ "0"; "0.5"; "1"; "(toFloat model.n / 10)" ] in
  let whole = Gen.oneof_list [ "0"; "1"; "255"; "model.n" ] in
  let factor =
    Gen.map (( ^ ) "Blend.")
      (Gen.oneof_list [ "zero"; "one"; "srcColor"; "oneMinusSrcColor"; "dstColor"; "srcAlpha"; "oneMinusSrcAlpha"; "dstAlpha"; "srcAlphaSaturate"; "constantColor"; "oneMinusConstantAlpha" ])
  in
  let blender = Gen.map3 (Printf.sprintf "(Blend.%s %s %s)") (Gen.oneof_list [ "customAdd"; "customSubtract"; "customReverseSubtract" ]) factor factor in
  let tests = [ "less"; "never"; "always"; "equal"; "greater"; "notEqual"; "lessOrEqual"; "greaterOrEqual" ] in
  let side =
    Gen.map2
      (fun test operations ->
        Printf.sprintf "test = Stencil.%s, %s" test
          (String.concat ", " (List.map2 (fun name operation -> Printf.sprintf "%s = Stencil.%s" name operation) [ "fail"; "zfail"; "zpass" ] operations)))
      (Gen.oneof_list tests)
      (Gen.list_size (Gen.return 3) (Gen.oneof_list [ "replace"; "keep"; "zero"; "increment"; "decrement"; "invert"; "incrementWrap"; "decrementWrap" ]))
  in
  let masks = Gen.map3 (Printf.sprintf "ref = %s, mask = %s, writeMask = %s") whole whole whole in
  Gen.oneof
    [
      Gen.map3 (Printf.sprintf "Blend.%s %s %s") (Gen.oneof_list [ "add"; "subtract"; "reverseSubtract" ]) factor factor;
      Gen.map3 (fun red (color, alpha) blue -> Printf.sprintf "Blend.custom { r = %s, g = 0.5, b = %s, a = 1, color = %s, alpha = %s }" red blue color alpha) share (Gen.pair blender blender) share;
      Gen.return "Depth.default";
      Gen.map3 (fun test write near -> Printf.sprintf "Depth.%s { write = %s, near = %s, far = 1 }" test write near) (Gen.oneof_list tests) truth share;
      Gen.map2 (Printf.sprintf "Stencil.test { %s, %s }") masks side;
      Gen.map3 (Printf.sprintf "Stencil.testSeparate { %s } { %s } { %s }") masks side side;
      Gen.map2 (fun one two -> Printf.sprintf "Settings.scissor %s 1 %s 40" one two) whole whole;
      Gen.map3 (Printf.sprintf "Settings.colorMask %s %s True %s") truth truth truth;
      Gen.map2 (Printf.sprintf "Settings.polygonOffset %s %s") share share;
      Gen.map2 (Printf.sprintf "Settings.sampleCoverage %s %s") share truth;
      Gen.return "Settings.sampleAlphaToCoverage";
      Gen.map (Printf.sprintf "Settings.cullFace Settings.%s") (Gen.oneof_list [ "front"; "back"; "frontAndBack" ]);
    ]

let gen_scenario =
  let fields_of name fields = Printf.sprintf "type alias %s =\n    { %s }\n" name (String.concat ", " (List.map (fun (name, kind) -> name ^ " : " ^ elm_type kind) fields)) in
  let listed gen = Gen.map (fun all -> "[ " ^ String.concat ", " all ^ " ]") gen in
  let gen_condition = Gen.map2 (Printf.sprintf "modBy %d model.n == %d") (Gen.int_range 2 3) (Gen.int_range 0 1) in
  let gen_entity uniforms =
    let mesh = Gen.map2 (fun kept at -> match kept with `Kept -> Printf.sprintf "kept%d" at | `Fresh -> Printf.sprintf "(mesh%d model.n)" at) (Gen.oneof_list [ `Kept; `Kept; `Fresh ]) (Gen.int_range 0 1) in
    Gen.map3
      (fun settings (at, mesh) given -> Printf.sprintf "WebGL.entityWith %s vertex%d fragment%d %s %s" settings at at mesh given)
      (listed (Gen.list_size (Gen.int_range 0 3) gen_setting))
      (Gen.pair (Gen.int_range 0 1) mesh)
      (gen_record ~n:"model.n" uniforms)
  in
  let gen_entities uniforms =
    let some = listed (Gen.list_size (Gen.oneof_list [ 0; 1; 2; 2; 3; 4 ]) (gen_entity uniforms)) in
    Gen.oneof [ some; Gen.map3 (Printf.sprintf "(%s ++ (if %s then %s else []))") some gen_condition some ]
  in
  let gen_option =
    Gen.oneof
      [
        Gen.oneof_list [ "WebGL.alpha True"; "WebGL.alpha False"; "WebGL.antialias"; "WebGL.preserveDrawingBuffer"; "WebGL.depth 1"; "WebGL.depth 0.5"; "WebGL.stencil 0"; "WebGL.stencil 3" ];
        Gen.map (Printf.sprintf "WebGL.clearColor %s 0 0.5 1") (Gen.oneof_list [ "0"; "0.25" ]);
      ]
  in
  let gen_canvas uniforms =
    let shown =
      Gen.map3 (Printf.sprintf "WebGL.toHtmlWith %s %s %s")
        (listed (Gen.list_size (Gen.int_range 0 3) gen_option))
        (Gen.oneof_list [ "[]"; "[ A.width 30, A.height model.n ]"; "[ onClick (Add 1) ]" ])
        (gen_entities uniforms)
    in
    Gen.oneof [ shown; Gen.map (Printf.sprintf "WebGL.toHtml [] %s") (gen_entities uniforms); Gen.map2 (Printf.sprintf "(if %s then %s else text \"none\")") gen_condition shown ]
  in
  let gen_load =
    Gen.map3
      (fun (magnify, minify) (across, down, flip) address ->
        Printf.sprintf "Texture.loadWith { magnify = Texture.%s, minify = Texture.%s, horizontalWrap = Texture.%s, verticalWrap = Texture.%s, flipY = %s } \"%s\"" magnify minify across down flip address)
      (Gen.pair (Gen.oneof_list [ "linear"; "nearest" ]) (Gen.oneof_list [ "linear"; "nearest"; "nearestMipmapLinear"; "linearMipmapLinear" ]))
      (let wrap = Gen.oneof_list [ "repeat"; "clampToEdge"; "clampToEdge"; "mirroredRepeat" ] in
       Gen.triple wrap wrap (Gen.oneof_list [ "True"; "False" ]))
      (Gen.oneof_weighted [ (24, Gen.oneof_list [ "4x4.png"; "8x2.png"; "data:16x16" ]); (1, Gen.return "3x5.png"); (1, Gen.return "lost.png") ])
  in
  let source (vertex, uniforms) pieces (loads, canvases) =
    Printf.sprintf
      {|module Main exposing (main)

import Browser
import Html exposing (Html, node, text)
import Html.Attributes as A
import Html.Events exposing (onClick)
import Math.Matrix4 as M4 exposing (Mat4)
import Math.Vector2 exposing (Vec2, vec2)
import Math.Vector3 as V3 exposing (Vec3, vec3)
import Math.Vector4 exposing (Vec4, vec4)
import Task
import WebGL exposing (Mesh, Shader)
import WebGL.Settings as Settings
import WebGL.Settings.Blend as Blend
import WebGL.Settings.DepthTest as Depth
import WebGL.Settings.StencilTest as Stencil
import WebGL.Texture as Texture exposing (Texture)


%s

%s

type alias Model =
    { n : Int, one : Maybe Texture, two : Maybe Texture, log : List String }


type Msg
    = Add Int
    | One (Result Texture.Error Texture)
    | Two (Result Texture.Error Texture)


told : Result Texture.Error Texture -> String
told loaded =
    case loaded of
        Ok texture ->
            String.fromInt (Tuple.first (Texture.size texture)) ++ "/" ++ String.fromInt (Tuple.second (Texture.size texture))

        Err Texture.LoadError ->
            "lost"

        Err (Texture.SizeError width height) ->
            "wrong " ++ String.fromInt width ++ " " ++ String.fromInt height


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Add by ->
            ( { model | n = model.n + by }, Cmd.none )

        One loaded ->
            ( { model | one = Result.toMaybe loaded, log = ("one " ++ told loaded) :: model.log }, Cmd.none )

        Two loaded ->
            ( { model | two = Result.toMaybe loaded, log = ("two " ++ told loaded) :: model.log }, Cmd.none )


%s

scene : Model -> Texture -> Texture -> List (Html Msg)
scene model one two =
    [ %s ]


view : Model -> Html Msg
view model =
    node "main"
        []
        [ node "pre" [] [ text (String.join "," (String.fromInt model.n :: List.sort model.log)) ]
        , node "button" [ onClick (Add 1) ] []
        , node "button" [ onClick (Add 2) ] []
        , node "div" [] (List.concatMap (\whole -> Maybe.withDefault [] (Maybe.map2 (scene whole) whole.one whole.two)) [ model ])
        ]


main : Program () Model Msg
main =
    Browser.element
        { init = \_ -> ( { n = 1, one = Nothing, two = Nothing, log = [] }, Cmd.batch [ Task.attempt One (%s), Task.attempt Two (%s) ] )
        , update = update
        , view = view
        , subscriptions = \_ -> Sub.none
        }
|}
      (fields_of "Vertex" vertex) (fields_of "Uniforms" uniforms) (String.concat "\n\n" pieces) (String.concat ", " canvases) (fst loads) (snd loads)
  in
  Gen.bind
    (Gen.pair (gen_fields ~prefix:"at" [ Float; Vec2; Vec3; Vec4; Mat4 ]) (gen_fields ~prefix:"of" [ Int; Float; Vec2; Vec3; Vec4; Mat4; Texture ]))
    (fun (vertex, uniforms) ->
      Gen.map2
        (fun source touches -> { Dartea_test_page_laws.source; touches })
        (Gen.map3 source
           (Gen.return (vertex, uniforms))
           (Gen.flatten_list [ gen_shaders ~vertex ~uniforms 0; gen_shaders ~vertex ~uniforms 1; gen_mesh ~vertex 0; gen_mesh ~vertex 1 ])
           (Gen.pair (Gen.pair gen_load gen_load) (Gen.list_size (Gen.int_range 1 2) (gen_canvas uniforms))))
        (Gen.list_size (Gen.int_range 1 6)
           (Gen.map (fun place -> { Dartea_test_page_laws.place; event = "click"; settle = `Wait }) (Gen.int_range 0 6))))

let suite =
  Dartea_test_page_laws.against_elm [ ("a scene draws what Elm's scene draws", `Prompt, gen_scenario) ]
  |> QCheck_ounit.to_ounit2_test_list
