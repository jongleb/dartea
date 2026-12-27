open OUnit2
module Blocks = Codegen_js.Blocks

let main_of folder =
  let outcome = Sample.compiled_in ~entry:None (Filename.concat Sample.playground_root folder) in
  match outcome.errors with
  | [] ->
      List.find
        (fun (module_ : Dartea.Compiler.linkable) ->
          String.equal module_.module_name "Main")
        outcome.modules
  | errors -> Sample.refused (Reporting.Sources.of_list outcome.sources) errors

let declaration ~name folder =
  let main = main_of folder in
  List.find
    (fun (d : Optimized.Declaration.t) ->
      String.equal (Data.Located.unwrap d.name) name)
    main.declarations

let declared_in (module_ : Dartea.Compiler.linkable) name =
  List.find_opt
    (fun (d : Optimized.Declaration.t) -> Data.Name.equal (Optimized.Declaration.name_of d) name)
    module_.declarations

let forms_in ~name folder =
  Blocks.forms ~declared:(declared_in (main_of folder)) (declaration ~name folder).body

let count named holes =
  List.length
    (List.filter
       (fun (hole : Blocks.hole) -> String.equal
           (Codegen_js.Forms.Kind.to_string (Codegen_js.Forms.Kind.of_hole hole.kind))
           named)
       holes)

let show (forms : (Blocks.t * Blocks.hole list) list) =
  let holes = List.concat_map snd forms in
  Printf.sprintf
    "forms %d, nodes %d, text %d, attribute %d, attributes %d, slot %d, event %d, children %d, rows %d, subtree %d"
    (List.length forms)
    (List.fold_left (fun total (form, _) -> total + Blocks.size form) 0 forms)
    (count "text" holes) (count "attribute" holes) (count "attributes" holes) (count "slot" holes) (count "event" holes)
    (count "children" holes) (count "rows" holes) (count "subtree" holes)

let assert_shape ~expected forms =
  assert_equal ~printer:Fun.id expected (show forms)

let test_counter_view _ =
  assert_shape
    ~expected:"forms 1, nodes 3, text 1, attribute 0, attributes 0, slot 0, event 2, children 0, rows 0, subtree 0"
    (forms_in ~name:"view" "counter")

let test_todomvc_view _ =
  assert_shape
    ~expected:"forms 1, nodes 2, text 0, attribute 0, attributes 0, slot 0, event 0, children 0, rows 0, subtree 3"
    (forms_in ~name:"view" "todomvc")

let test_todomvc_view_input _ =
  assert_shape
    ~expected:"forms 1, nodes 3, text 0, attribute 3, attributes 0, slot 1, event 0, children 0, rows 0, subtree 0"
    (forms_in ~name:"viewInput" "todomvc")

let test_todomvc_view_entries _ =
  assert_shape
    ~expected:"forms 1, nodes 4, text 0, attribute 0, attributes 0, slot 2, event 1, children 0, rows 1, subtree 0"
    (forms_in ~name:"viewEntries" "todomvc")

let test_todomvc_view_entry _ =
  assert_shape
    ~expected:"forms 1, nodes 6, text 1, attribute 3, attributes 0, slot 3, event 4, children 0, rows 0, subtree 0"
    (forms_in ~name:"viewEntry" "todomvc")

let test_todomvc_view_controls _ =
  assert_shape
    ~expected:"forms 1, nodes 1, text 0, attribute 1, attributes 0, slot 0, event 0, children 0, rows 0, subtree 3"
    (forms_in ~name:"viewControls" "todomvc")

let test_bench_view_row _ =
  assert_shape
    ~expected:"forms 1, nodes 7, text 2, attribute 0, attributes 0, slot 1, event 2, children 0, rows 0, subtree 0"
    (forms_in ~name:"viewRow" "bench")

let test_bench_view _ =
  assert_shape
    ~expected:"forms 1, nodes 11, text 0, attribute 0, attributes 0, slot 0, event 6, children 0, rows 1, subtree 0"
    (forms_in ~name:"view" "bench")

let compile source =
  let outcome = Dartea.Compiler.compile_source source in
  match outcome.errors with
  | [] ->
      List.find
        (fun (module_ : Dartea.Compiler.linkable) ->
          String.equal module_.module_name "Main")
        outcome.modules
  | errors -> Sample.refused (Reporting.Sources.of_list outcome.sources) errors

let body_of ~name source =
  let main = compile source in
  (List.find
     (fun (d : Optimized.Declaration.t) ->
       String.equal (Data.Located.unwrap d.name) name)
     main.declarations)
    .body

let test_refuse_dynamic_tag _ =
  let source =
    {|import Html exposing (Html)

view : String -> Html msg
view tag =
    Html.node tag [] []
|}
  in
  assert_bool "a dynamic tag is not a form"
    (Option.is_none (Blocks.of_expression ~declared:(Fun.const None) (body_of ~name:"view" source)))

let test_refuse_dynamic_attributes _ =
  let source =
    {|import Html exposing (Html, Attribute, div)

attrs : Int -> List (Attribute msg)
attrs model =
    if model > 0 then
        []

    else
        attrs (model + 1)

view : Int -> Html msg
view model =
    div (attrs model) []
|}
  in
  assert_bool "a dynamic attribute list is not a form"
    (Option.is_none (Blocks.of_expression ~declared:(Fun.const None) (body_of ~name:"view" source)))

let forms_of_source ~name source =
  let outcome = Dartea.Compiler.compile_source source in
  let main =
    List.find
      (fun (module_ : Dartea.Compiler.linkable) -> String.equal module_.module_name "Main")
      outcome.modules
  in
  Blocks.forms ~declared:(declared_in main)
    (List.find
       (fun (d : Optimized.Declaration.t) -> String.equal (Data.Located.unwrap d.name) name)
       main.declarations)
      .body

let properties_on tag =
  Printf.sprintf
    {|module Main exposing (custom, builtin)

import Html exposing (node, text)
import Html.Attributes exposing (property)
import Json.Encode as Encode

custom label =
    node "div" [] [ node "x-probe" [ property "label" (Encode.string "constant"), property "title" (Encode.string label) ] [] ]

builtin label =
    node "div" [] [ node "%s" [ property "label" (Encode.string "constant"), property "title" (Encode.string label) ] [ text "" ] ]
|}
    tag

let test_custom_element_properties_land_after_cloning _ =
  assert_shape
    ~expected:"forms 1, nodes 2, text 0, attribute 0, attributes 0, slot 2, event 0, children 0, rows 0, subtree 0"
    (forms_of_source ~name:"custom" (properties_on "option"));
  assert_shape
    ~expected:"forms 1, nodes 2, text 0, attribute 0, attributes 0, slot 1, event 0, children 0, rows 0, subtree 0"
    (forms_of_source ~name:"builtin" (properties_on "option"))

let suite =
  [
    "custom_element_properties_land_after_cloning" >:: test_custom_element_properties_land_after_cloning;
    "counter_view" >:: test_counter_view;
    "todomvc_view" >:: test_todomvc_view;
    "todomvc_view_input" >:: test_todomvc_view_input;
    "todomvc_view_entries" >:: test_todomvc_view_entries;
    "todomvc_view_entry" >:: test_todomvc_view_entry;
    "todomvc_view_controls" >:: test_todomvc_view_controls;
    "bench_view_row" >:: test_bench_view_row;
    "bench_view" >:: test_bench_view;
    "refuse_dynamic_tag" >:: test_refuse_dynamic_tag;
    "refuse_dynamic_attributes" >:: test_refuse_dynamic_attributes;
  ]
