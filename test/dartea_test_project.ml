open OUnit2

let loaded folder =
  Project.Sources.load ~provided:Prelude.packages (Fpath.v folder)

let sources_of folder =
  match loaded folder with
  | Ok sources -> sources
  | Error error ->
      assert_failure
        (Sample.rendered Reporting.Sources.empty
           (Reporting.Error.of_failure error))

let unexpected problem = assert_failure (Reporting.Error.show_problem problem)

let refused folder =
  match loaded folder with
  | Ok _ -> assert_failure "the folder loaded without an error"
  | Error failure -> failure.problem

let names sources =
  Sample.sorted
    (List.map
       (fun (source : Project.Elm_file.t) -> source.name)
       (Project.Sources.files sources))

let paths sources =
  Sample.sorted
    (List.map
       (fun (source : Project.Elm_file.t) -> source.path)
       (Project.Sources.files sources))

let thing = {|module Deep.Thing exposing (answer)


answer : Int
answer =
    42
|}

let main = {|module Main exposing (total)

import Deep.Thing


total : Int
total =
    Deep.Thing.answer + 1
|}

let compiled sources =
  let outcome = Dartea.Compiler.compile_modules ~entry:None sources in
  match outcome.errors with
  | [] ->
      Sample.sorted
        (List.map
           (fun (module_ : Dartea.Compiler.artifact) -> module_.module_name)
           (Node_runner.output_of outcome))
  | error :: _ ->
      assert_failure
        (Sample.rendered (Reporting.Sources.of_list outcome.sources) error)

let application directories =
  Printf.sprintf {|{ "type": "application", "source-directories": [%s] }|}
    (String.concat ", " (List.map (Printf.sprintf {|"%s"|}) directories))

let depending_on packages =
  let entry (name, version) = Printf.sprintf {|"%s": "%s"|} name version in
  Printf.sprintf
    {|{ "type": "application"
      , "source-directories": ["src"]
      , "dependencies":
          { "direct": {%s}, "indirect": {} }
      }|}
    (String.concat ", " (List.map entry packages))

let vendored ~folder ~package ~path contents =
  Sample.written ~folder
    ~path:(Printf.sprintf ".dartea/packages/%s/src/%s" package path)
    contents

let roots_of sources =
  let outcome = Dartea.Compiler.compile_modules ~entry:None sources in
  match outcome.errors with
  | [] -> Sample.sorted outcome.written
  | error :: _ ->
      assert_failure
        (Sample.rendered (Reporting.Sources.of_list outcome.sources) error)

let project_with elm_json =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json" elm_json;
  Sample.written ~folder ~path:"src/Main.elm" main;
  folder

let test_source_folder _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"src/Main.elm" main;
  Sample.written ~folder ~path:"src/Deep/Thing.elm" thing;
  let sources = sources_of folder in
  assert_equal ~printer:Sample.names [ "Deep.Thing"; "Main" ] (names sources);
  assert_equal ~printer:Sample.names
    [ "src/Deep/Thing.elm"; "src/Main.elm" ]
    (paths sources);
  assert_bool "the project did not compile"
    (List.mem "Deep.Thing" (compiled sources))

let test_folder_without_src _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"Main.elm" main;
  Sample.written ~folder ~path:"Deep/Thing.elm" thing;
  let sources = sources_of folder in
  assert_equal ~printer:Sample.names [ "Deep.Thing"; "Main" ] (names sources);
  assert_equal ~printer:Sample.names
    [ "Deep/Thing.elm"; "Main.elm" ]
    (paths sources);
  assert_bool "the project did not compile"
    (List.mem "Deep.Thing" (compiled sources))

let test_hidden_folders_are_skipped _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"Main.elm" "total : Int\ntotal =\n    1\n";
  Sample.written ~folder ~path:".hidden/Other.elm"
    "other : Int\nother =\n    2\n";
  assert_equal ~printer:Sample.names [ "Main" ] (names (sources_of folder))

let test_name_must_match_the_path _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"src/Deep/Other.elm" thing;
  let mismatched (error : Reporting.Error.t) =
    match error.problem with
    | Syntax (Module_name_mismatch { expected }) ->
        assert_equal ~printer:Fun.id "Deep.Other" expected
    | problem -> unexpected problem
  in
  match Dartea.Compiler.compile_modules ~entry:None (sources_of folder) with
  | outcome -> (
      match outcome.errors with
      | [] -> assert_failure "the mismatch compiled without an error"
      | error :: _ -> mismatched error)
  | exception Reporting.Error.Found error -> mismatched error

let test_empty_folder_is_refused _ =
  let folder = Sample.folder () in
  match refused folder with
  | No_sources _ -> ()
  | problem -> unexpected (Project problem)

let test_source_directories _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json" (application [ "app"; "vendor" ]);
  Sample.written ~folder ~path:"app/Main.elm" main;
  Sample.written ~folder ~path:"vendor/Deep/Thing.elm" thing;
  let sources = sources_of folder in
  assert_equal ~printer:Sample.names [ "Deep.Thing"; "Main" ] (names sources);
  assert_equal ~printer:Sample.names
    [ "app/Main.elm"; "vendor/Deep/Thing.elm" ]
    (paths sources);
  assert_bool "the project did not compile"
    (List.mem "Deep.Thing" (compiled sources))

let test_package_looks_in_src _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    {|{ "type": "package", "name": "gleb/thing" }|};
  Sample.written ~folder ~path:"src/Deep/Thing.elm" thing;
  assert_equal ~printer:Sample.names [ "Deep.Thing" ]
    (names (sources_of folder))

let test_broken_json _ =
  match refused (project_with {|{ "type": "application", }|}) with
  | Bad_json _ -> ()
  | problem -> unexpected (Project problem)

let test_missing_type _ =
  match refused (project_with {|{ "source-directories": ["src"] }|}) with
  | Bad_field { field; _ } -> assert_equal ~printer:Fun.id "type" field
  | problem -> unexpected (Project problem)

let test_source_directories_must_be_strings _ =
  match
    refused
      (project_with {|{ "type": "application", "source-directories": [1] }|})
  with
  | Bad_value { expected; _ } ->
      assert_equal ~printer:Fun.id "a non-empty array of folder names" expected
  | problem -> unexpected (Project problem)

let test_source_directory_must_exist _ =
  match refused (project_with (application [ "src"; "vendor" ])) with
  | Missing_source_directory { folder; _ } ->
      assert_equal ~printer:Fun.id "vendor" folder
  | problem -> unexpected (Project problem)

let test_one_module_per_name _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json" (application [ "app"; "vendor" ]);
  Sample.written ~folder ~path:"app/Deep/Thing.elm" thing;
  Sample.written ~folder ~path:"vendor/Deep/Thing.elm" thing;
  match refused folder with
  | Duplicate_module { name; one; other } ->
      assert_equal ~printer:Fun.id "Deep.Thing" name;
      assert_equal ~printer:Sample.names
        [ "app/Deep/Thing.elm"; "vendor/Deep/Thing.elm" ]
        [ one; other ]
  | problem -> unexpected (Project problem)

let test_dependency_is_taken_from_disk _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    (depending_on [ ("gleb/thing", "1.0.0") ]);
  Sample.written ~folder ~path:"src/Main.elm" main;
  vendored ~folder ~package:"gleb/thing/1.0.0" ~path:"Deep/Thing.elm" thing;
  let sources = sources_of folder in
  assert_equal ~printer:Sample.names [ "Deep.Thing"; "Main" ] (names sources);
  assert_equal ~printer:Sample.names
    [ ".dartea/packages/gleb/thing/1.0.0/src/Deep/Thing.elm"; "src/Main.elm" ]
    (paths sources);
  assert_bool "the project did not compile"
    (List.mem "Deep.Thing" (compiled sources))

let test_a_package_is_not_a_root _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    (depending_on [ ("gleb/thing", "1.0.0") ]);
  Sample.written ~folder ~path:"src/Main.elm" main;
  vendored ~folder ~package:"gleb/thing/1.0.0" ~path:"Deep/Thing.elm" thing;
  assert_equal ~printer:Sample.names [ "Main" ] (roots_of (sources_of folder))

let test_our_own_packages_are_skipped _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    (depending_on [ ("elm/core", "1.0.5"); ("elm/json", "1.1.3") ]);
  Sample.written ~folder ~path:"src/Main.elm" Sample.starter;
  assert_equal ~printer:Sample.names [ "Main" ] (names (sources_of folder))

let test_a_package_file_nobody_imports_is_not_read _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    (depending_on [ ("gleb/thing", "1.0.0") ]);
  Sample.written ~folder ~path:"src/Main.elm" main;
  vendored ~folder ~package:"gleb/thing/1.0.0" ~path:"Deep/Thing.elm" thing;
  vendored ~folder ~package:"gleb/thing/1.0.0" ~path:"Old/Syntax.elm"
    "module Old.Syntax exposing (..)\n\nimport Regex exposing (HowMany(All))\n";
  vendored ~folder ~package:"gleb/thing/1.0.0" ~path:"Main.elm"
    "module Main exposing (total)\n\ntotal = 0\n";
  assert_bool "the project did not compile"
    (List.mem "Deep.Thing" (compiled (sources_of folder)))

let test_an_imported_broken_package_file_is_reported _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    (depending_on [ ("gleb/thing", "1.0.0") ]);
  Sample.written ~folder ~path:"src/Main.elm" main;
  vendored ~folder ~package:"gleb/thing/1.0.0" ~path:"Deep/Thing.elm"
    "module Deep.Thing exposing (answer)\n\nanswer = (\n";
  let outcome =
    Dartea.Compiler.compile_modules ~entry:None (sources_of folder)
  in
  match outcome.errors with
  | { problem = Syntax _; region; _ } :: _ ->
      assert_equal ~printer:Fun.id
        ".dartea/packages/gleb/thing/1.0.0/src/Deep/Thing.elm" region.file
  | _ -> assert_failure "the broken package file was not reported"

let test_an_alias_expands_through_a_hidden_alias _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json" (depending_on []);
  Sample.written ~folder ~path:"src/Grid.elm"
    {|module Grid exposing (Grid, origin)


type alias Cell a =
    { val : a, pos : ( Int, Int ) }


type alias Grid a =
    List (Cell a)


origin : a -> Grid a
origin value =
    [ Cell value ( 0, 0 ) ]
|};
  Sample.written ~folder ~path:"src/Main.elm"
    {|module Main exposing (total)

import Grid exposing (Grid)


cells : List (Grid Int)
cells =
    [ [ { val = 1, pos = ( 2, 3 ) } ], Grid.origin 4 ]


total : Int
total =
    List.length cells
|};
  assert_bool "the hidden alias was not expanded"
    (List.mem "Main" (compiled (sources_of folder)))

let test_an_alias_expands_from_a_module_not_imported_here _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json" (depending_on []);
  Sample.written ~folder ~path:"src/Channel.elm"
    {|module Channel exposing (Channel, silent)


type alias Channel =
    { volume : Int }


silent : Channel
silent =
    { volume = 0 }
|};
  Sample.written ~folder ~path:"src/Sound.elm"
    {|module Sound exposing (Sound, quiet)

import Channel exposing (Channel)


type alias Sound =
    { left : Channel, right : Channel }


quiet : Sound
quiet =
    { left = Channel.silent, right = Channel.silent }
|};
  Sample.written ~folder ~path:"src/Main.elm"
    {|module Main exposing (total)

import Sound exposing (Sound)


louder : Sound -> Sound
louder sound =
    { sound | left = { volume = sound.left.volume + 1 } }


total : Int
total =
    (louder Sound.quiet).left.volume
|};
  assert_bool "the alias from a module not imported here was not expanded"
    (List.mem "Main" (compiled (sources_of folder)))

let test_two_modules_can_share_an_alias _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json" (depending_on []);
  Sample.written ~folder ~path:"src/Codec/Encode.elm"
    "module Codec.Encode exposing (encode)\n\n\nencode : Int -> Int\nencode n =\n    n + 1\n";
  Sample.written ~folder ~path:"src/Codec/Decode.elm"
    "module Codec.Decode exposing (decode)\n\n\ndecode : Int -> Int\ndecode n =\n    n - 1\n";
  Sample.written ~folder ~path:"src/Main.elm"
    "module Main exposing (total)\n\nimport Codec.Decode as Codec\nimport Codec.Encode as Codec\n\n\ntotal : Int\ntotal =\n    Codec.decode (Codec.encode 1)\n";
  assert_bool "one alias over two modules did not resolve"
    (List.mem "Main" (compiled (sources_of folder)))

let test_a_missing_package_is_refused _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    (depending_on [ ("gleb/thing", "1.0.0") ]);
  Sample.written ~folder ~path:"src/Main.elm" Sample.starter;
  match refused folder with
  | Missing_package { package; version; looked; _ } ->
      assert_equal ~printer:Fun.id "gleb/thing" package;
      assert_equal ~printer:Fun.id "1.0.0" version;
      assert_equal ~printer:Fun.id ".dartea/packages/gleb/thing/1.0.0/src"
        looked
  | problem -> unexpected (Project problem)

let manifest packages =
  let entry (name, range) = Printf.sprintf {|"%s": "%s"|} name range in
  Printf.sprintf {|{ "name": "app", "dependencies": {%s} }|}
    (String.concat ", " (List.map entry packages))

let lock packages =
  let entry (name, version) = Printf.sprintf {|"%s": "%s"|} name version in
  Printf.sprintf {|{ "packages": {%s} }|}
    (String.concat ", " (List.map entry packages))

let test_a_manifest_and_a_lock_bring_a_package_in _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:Packages.Manifest.file_name
    (manifest [ ("@dartea/thing", "^1.0.0") ]);
  Sample.written ~folder ~path:Packages.Lock.file_name
    (lock [ ("@dartea/thing", "1.2.0") ]);
  Sample.written ~folder ~path:"src/Main.elm" main;
  vendored ~folder ~package:"@dartea/thing/1.2.0" ~path:"Deep/Thing.elm" thing;
  let sources = sources_of folder in
  assert_equal ~printer:Sample.names [ "Deep.Thing"; "Main" ] (names sources);
  assert_bool "the project did not compile"
    (List.mem "Deep.Thing" (compiled sources))

let hides_the_secret ~folder ~package =
  vendored ~folder ~package ~path:"Deep/Secret.elm"
    {|module Deep.Secret exposing (value)


value : Int
value =
    41
|};
  vendored ~folder ~package ~path:"Deep/Thing.elm"
    {|module Deep.Thing exposing (answer)

import Deep.Secret


answer : Int
answer =
    Deep.Secret.value + 1
|};
  Sample.written ~folder ~path:"src/Main.elm" main;
  assert_bool "the exposed module did not compile"
    (List.mem "Deep.Thing" (compiled (sources_of folder)));
  Sample.written ~folder ~path:"src/Main.elm"
    {|module Main exposing (total)

import Deep.Secret


total : Int
total =
    Deep.Secret.value
|};
  let outcome =
    Dartea.Compiler.compile_modules ~entry:None (sources_of folder)
  in
  match outcome.errors with
  | { problem = Name (Unknown_module { qualifier; near }); _ } :: _ ->
      assert_equal ~printer:Fun.id "Deep.Secret" qualifier;
      assert_bool "the hidden module was suggested"
        (not (List.mem "Deep.Secret" near))
  | errors ->
      assert_failure
        (String.concat "\n"
           (List.map
              (Sample.rendered (Reporting.Sources.of_list outcome.sources))
              errors))

let test_a_package_hides_what_it_does_not_expose _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:Packages.Manifest.file_name
    (manifest [ ("@dartea/thing", "^1.0.0") ]);
  Sample.written ~folder ~path:Packages.Lock.file_name
    (lock [ ("@dartea/thing", "1.2.0") ]);
  Sample.written ~folder
    ~path:".dartea/packages/@dartea/thing/1.2.0/dartea.json"
    {|{ "type": "package", "name": "@dartea/thing", "version": "1.2.0",
        "summary": "A thing", "license": "BSD-3-Clause",
        "exposed-modules": ["Deep.Thing"] }|};
  hides_the_secret ~folder ~package:"@dartea/thing/1.2.0"

let test_an_elm_package_hides_what_it_does_not_expose _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    (depending_on [ ("gleb/thing", "1.0.0") ]);
  Sample.written ~folder ~path:".dartea/packages/gleb/thing/1.0.0/elm.json"
    {|{ "type": "package", "name": "gleb/thing", "version": "1.0.0",
        "exposed-modules": { "Things": ["Deep.Thing"] } }|};
  hides_the_secret ~folder ~package:"gleb/thing/1.0.0"

let test_a_manifest_without_a_lock_is_refused _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:Packages.Manifest.file_name
    (manifest [ ("@dartea/thing", "^1.0.0") ]);
  Sample.written ~folder ~path:"src/Main.elm" Sample.starter;
  match refused folder with
  | Missing_lock { file; lock } ->
      assert_equal ~printer:Fun.id Packages.Manifest.file_name
        (Filename.basename file);
      assert_equal ~printer:Fun.id Packages.Lock.file_name lock
  | problem -> unexpected (Project problem)

let test_a_manifest_without_dependencies_needs_no_lock _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:Packages.Manifest.file_name (manifest []);
  Sample.written ~folder ~path:"src/Main.elm" Sample.starter;
  assert_equal ~printer:Sample.names [ "Main" ] (names (sources_of folder))

let test_the_manifest_wins_over_elm_json _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json" (application [ "app" ]);
  Sample.written ~folder ~path:Packages.Manifest.file_name
    {|{ "name": "app", "source-directories": ["vendor"] }|};
  Sample.written ~folder ~path:"app/Main.elm" Sample.starter;
  Sample.written ~folder ~path:"vendor/Deep/Thing.elm" thing;
  assert_equal ~printer:Sample.names [ "Deep.Thing" ]
    (names (sources_of folder))

let entry_of ~entry sources =
  let outcome = Dartea.Compiler.compile_modules ~entry:(Some entry) sources in
  match outcome.errors with
  | [] -> outcome.entry
  | error :: _ ->
      assert_failure
        (Sample.rendered (Reporting.Sources.of_list outcome.sources) error)

let test_entry_is_the_main_declaration _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"src/Main.elm" Sample.starter;
  match entry_of ~entry:"Main" (sources_of folder) with
  | None -> assert_failure "the entry point was not found"
  | Some (entry : Infer.Entry.t) ->
      assert_equal ~printer:Fun.id "Main" entry.module_name;
      assert_bool "the entry is not a still page"
        (match entry.start with Infer.Entry.Still -> true | Program _ -> false)

let test_entry_need_not_be_exposed _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"src/Main.elm"
    {|module Main exposing (answer)

import Html


answer : Int
answer =
    1


main =
    Html.text "hi"
|};
  assert_bool "the entry point was not found"
    (Option.is_some (entry_of ~entry:"Main" (sources_of folder)))

let test_module_without_main _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"src/Main.elm" "answer : Int\nanswer =\n    1\n";
  let outcome =
    Dartea.Compiler.compile_modules ~entry:(Some "Main") (sources_of folder)
  in
  match outcome.errors with
  | [ { problem = Project (No_entry { module_name; declaration }); _ } ] ->
      assert_equal ~printer:Fun.id "Main" module_name;
      assert_equal ~printer:Fun.id "main" declaration
  | [] -> assert_failure "the module compiled without an entry point"
  | error :: _ -> unexpected error.problem

let driver = Filename.concat ".." (Filename.concat "bin" "main.exe")

let exit_code = function
  | Unix.WEXITED code -> code
  | Unix.WSIGNALED code | Unix.WSTOPPED code -> -code

let ran ?(output = "/dev/null") ~inside argument =
  let command =
    Printf.sprintf "cd %s && NO_COLOR=1 %s make %s --output=%s 2>&1"
      (Filename.quote inside)
      (Filename.quote (Filename.concat (Sys.getcwd ()) driver))
      (Filename.quote argument)
      (Filename.quote output)
  in
  let channel = Unix.open_process_in command in
  let printed = Node_runner.read_all channel in
  (exit_code (Unix.close_process_in channel), printed)

let test_empty_folder_stops_the_driver _ =
  let folder = Sample.folder () in
  let code, printed = ran ~inside:folder Filename.current_dir_name in
  assert_equal ~printer:string_of_int 1 code;
  assert_bool printed (Node_runner.contains ~needle:"NO SOURCE FILES" printed)

let test_driver_takes_the_entry_file _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"src/Main.elm" Sample.starter;
  let code, printed = ran ~inside:folder "src/Main.elm" in
  assert_equal ~printer:Fun.id "" printed;
  assert_equal ~printer:string_of_int 0 code

let test_driver_refuses_an_unknown_entry_file _ =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"src/Main.elm" Sample.starter;
  let code, printed = ran ~inside:folder "src/Nope.elm" in
  assert_equal ~printer:string_of_int 1 code;
  assert_bool printed (Node_runner.contains ~needle:"UNKNOWN ENTRY" printed)

let gen_name = QCheck2.Gen.(string_size ~gen:(char_range 'a' 'z') (int_range 1 8))

let gen_build =
  let open QCheck2.Gen in
  let* folders = list_size (int_range 0 2) gen_name and+ last = gen_name in
  let+ target, extension =
    oneof
      [
        pair (oneof_list [ "src"; "./src"; "." ]) (return "");
        pair (return "src/Main.elm") (oneof_list [ ""; ".js"; ".html" ]);
      ]
  in
  (target, String.concat Filename.dir_sep (folders @ [ last ^ extension ]))

let output_lands_where_the_command_runs =
  QCheck2.Test.make ~count:20
    ~name:"the output lands where the command runs, whatever the target"
    ~print:QCheck2.Print.(pair Fun.id Fun.id)
    gen_build
    (fun (target, output) ->
      let folder = Sample.folder () in
      Sample.written ~folder ~path:"src/Main.elm" Sample.program;
      let code, printed = ran ~output ~inside:folder target in
      let there path = Sys.file_exists (Filename.concat folder path) in
      let written =
        match Filename.extension output with
        | "" -> Filename.concat output "Main.mjs"
        | _ -> output
      in
      (Int.equal code 0 && there written
      && Array.length (Sys.readdir (Filename.concat folder "src")) = 1)
      || QCheck2.Test.fail_report printed)

let a_file_is_found_however_its_path_is_written =
  let open QCheck2 in
  let gen_name = Gen.oneof_list [ "Main"; "Page"; "Deep" ] in
  let gen_detour =
    Gen.oneof [ Gen.return "./"; Gen.return "/"; Gen.map (Printf.sprintf "%s/../") gen_name ]
  in
  let gen_path =
    Gen.bind (Gen.list_size (Gen.int_range 0 3) gen_name) (fun folders ->
        let parts = ("src" :: folders) @ [ "Main.elm" ] in
        let step at part =
          let detours = if Int.equal at 0 then Gen.oneof_list [ ""; "./"; "x/../" ] else Gen.map (String.concat "") (Gen.list_size (Gen.int_range 0 2) gen_detour) in
          Gen.map (fun detours -> detours ^ part) detours
        in
        Gen.map (fun written -> (String.concat "/" parts, String.concat "/" written)) (Gen.flatten_list (List.mapi step parts)))
  in
  Test.make ~name:"a file is found however its path is written" ~count:200
    ~print:(fun (path, written) -> path ^ " as " ^ written)
    gen_path
    (fun (path, written) ->
      let sources = Project.Sources.of_list [ Node_runner.source path "module Main exposing (..)"; Node_runner.source "src/Other.elm" "" ] in
      Option.fold ~none:false ~some:(fun (source : Project.Elm_file.t) -> String.equal source.path path) (Project.Sources.at ~path:written sources))

let suite =
  [
    QCheck_ounit.to_ounit2_test a_file_is_found_however_its_path_is_written;
    QCheck_ounit.to_ounit2_test output_lands_where_the_command_runs;
    "source_folder" >:: test_source_folder;
    "folder_without_src" >:: test_folder_without_src;
    "hidden_folders_are_skipped" >:: test_hidden_folders_are_skipped;
    "name_must_match_the_path" >:: test_name_must_match_the_path;
    "empty_folder_is_refused" >:: test_empty_folder_is_refused;
    "source_directories" >:: test_source_directories;
    "package_looks_in_src" >:: test_package_looks_in_src;
    "broken_json" >:: test_broken_json;
    "missing_type" >:: test_missing_type;
    "source_directories_must_be_strings"
    >:: test_source_directories_must_be_strings;
    "source_directory_must_exist" >:: test_source_directory_must_exist;
    "one_module_per_name" >:: test_one_module_per_name;
    "dependency_is_taken_from_disk" >:: test_dependency_is_taken_from_disk;
    "a_package_is_not_a_root" >:: test_a_package_is_not_a_root;
    "our_own_packages_are_skipped" >:: test_our_own_packages_are_skipped;
    "a_missing_package_is_refused" >:: test_a_missing_package_is_refused;
    "a_package_file_nobody_imports_is_not_read"
    >:: test_a_package_file_nobody_imports_is_not_read;
    "an_imported_broken_package_file_is_reported"
    >:: test_an_imported_broken_package_file_is_reported;
    "an_alias_expands_through_a_hidden_alias"
    >:: test_an_alias_expands_through_a_hidden_alias;
    "an_alias_expands_from_a_module_not_imported_here"
    >:: test_an_alias_expands_from_a_module_not_imported_here;
    "two_modules_can_share_an_alias" >:: test_two_modules_can_share_an_alias;
    "a_manifest_and_a_lock_bring_a_package_in"
    >:: test_a_manifest_and_a_lock_bring_a_package_in;
    "a_manifest_without_a_lock_is_refused"
    >:: test_a_manifest_without_a_lock_is_refused;
    "a_package_hides_what_it_does_not_expose"
    >:: test_a_package_hides_what_it_does_not_expose;
    "an_elm_package_hides_what_it_does_not_expose"
    >:: test_an_elm_package_hides_what_it_does_not_expose;
    "a_manifest_without_dependencies_needs_no_lock"
    >:: test_a_manifest_without_dependencies_needs_no_lock;
    "the_manifest_wins_over_elm_json" >:: test_the_manifest_wins_over_elm_json;
    "entry_is_the_main_declaration" >:: test_entry_is_the_main_declaration;
    "entry_need_not_be_exposed" >:: test_entry_need_not_be_exposed;
    "module_without_main" >:: test_module_without_main;
    "empty_folder_stops_the_driver" >:: test_empty_folder_stops_the_driver;
    "driver_takes_the_entry_file" >:: test_driver_takes_the_entry_file;
    "driver_refuses_an_unknown_entry_file"
    >:: test_driver_refuses_an_unknown_entry_file;
  ]
