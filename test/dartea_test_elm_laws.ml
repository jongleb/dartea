open QCheck2

type verdict = Refused of string | Printed of string | Set_apart

let output command =
  let channel = Unix.open_process_in command in
  let text = Node_runner.read_all channel in
  match Unix.close_process_in channel with
  | WEXITED 0 -> Ok text
  | WEXITED _ | WSIGNALED _ | WSTOPPED _ -> Error text

let answers_source ({ functions; answers } : Dartea_test_program_laws.program) =
  Printf.sprintf
    "module Answers exposing (answers)\n\n\n%s\n\n%s\n\nanswers : Int -> String\nanswers model =\n    String.join \"|\"\n        [ %s\n        ]\n"
    Dartea_test_program_laws.shapes_source
    (Dartea_test_program_laws.functions_source One_module functions)
    (String.concat "\n        , "
       (List.map
          (fun (typ, answer) ->
            Dartea_test_program_laws.elm_shown 0 typ (Dartea_test_program_laws.elm 12 answer))
          answers))

let by_elm ~elm =
  let folder =
    lazy
      (let folder = Sample.folder () in
       Sample.written ~folder ~path:"elm.json"
         {|{ "type": "application", "source-directories": ["src"], "elm-version": "0.19.1",
  "dependencies": { "direct": { "elm/core": "1.0.5", "elm/json": "1.1.3" }, "indirect": {} },
  "test-dependencies": { "direct": {}, "indirect": {} } }|};
       Unix.mkdir (Filename.concat folder "src") 0o755;
       Sample.written ~folder ~path:"src/Worker.elm"
         {|port module Worker exposing (main)

import Answers


port told : List String -> Cmd msg


main : Program () () ()
main =
    Platform.worker
        { init = \_ -> ( (), told (List.map Answers.answers [ 0, 1, 2 ]) )
        , update = \_ model -> ( model, Cmd.none )
        , subscriptions = \_ -> Sub.none
        }
|};
       Sample.written ~folder ~path:"run.js"
         {|console.warn = () => {};
const { Elm } = require("./elm.js");
Elm.Worker.init().ports.told.subscribe((words) => console.log(JSON.stringify(words)));
|};
       folder)
  in
  fun sources ->
    let folder = Lazy.force folder in
    List.iter (fun (name, source) -> Sample.written ~folder ~path:("src/" ^ name) source) sources;
    let here command = Printf.sprintf "cd %s && %s 2>&1" (Filename.quote folder) command in
    match output (here (Filename.quote elm ^ " make src/Worker.elm --output=elm.js")) with
    | Error report ->
        let bug = Str.regexp_string "bypassed the normal error reporting process" in
        Option.fold ~none:(Refused report) ~some:(Fun.const Set_apart)
          (List.nth_opt (Str.bounded_split_delim bug report 2) 1)
    | Ok _ ->
        Printed
          (String.trim
             (Result.fold ~ok:Fun.id ~error:(Fun.const "crash")
                (output (here "perl -e 'alarm 5; exec @ARGV' node run.js"))))

let by_dartea sources =
  let outcome =
    Dartea.Compiler.compile_modules ~entry:None
      (Project.Sources.of_list (List.map (fun (name, source) -> Node_runner.source name source) sources))
  in
  let warnings =
    List.concat_map (fun (linkable : Dartea.Compiler.linkable) -> linkable.warnings) outcome.modules
  in
  match (outcome.errors, warnings) with
  | { problem = Syntax (Number_too_big _); _ } :: _, _ -> Set_apart
  | error :: _, _ ->
      Refused
        (Reporting.Report.to_string ~colours:false
           (Reporting.Sources.report (Reporting.Sources.of_list outcome.sources) error))
  | [], warning :: _ -> Refused (Reporting.Warning.show warning)
  | [], [] ->
      let folder = Sample.folder () in
      List.iter
        (fun (file : Dartea.Delivery.file) -> Sample.written ~folder ~path:file.path file.content)
        (Dartea.Delivery.Esm_folder.files ~entry:None ~output:"." ~size:Readable ~chunks:[]
           (Node_runner.output_of outcome));
      Sample.written ~folder ~path:"run.mjs"
        (Printf.sprintf
           "import { answers } from \"./%s\";\nconsole.log(JSON.stringify([0, 1, 2].map((model) => answers(model))));\n"
           (Codegen_js.Of_optimized.module_file "Answers"));
      Printed
        (String.trim
           (Result.fold ~ok:Fun.id ~error:(Fun.const "crash")
              (output
                 (Printf.sprintf "cd %s && perl -e 'alarm 5; exec @ARGV' node run.mjs 2>&1"
                    (Filename.quote folder)))))

let count = Sample.setting "DARTEA_ELM_LAWS" ~default:40

let prints wanted verdict =
  let wanted = Printf.sprintf "[%s]" (String.concat "," (List.init 3 (fun _ -> Dartea_test_codec_laws.quoted wanted))) in
  match verdict with
  | Printed found when String.equal found wanted -> true
  | Printed found -> Test.fail_reportf "wanted:\n%s\nfound:\n%s" wanted found
  | Refused report -> Test.fail_reportf "refused:\n%s" report
  | Set_apart -> Test.fail_report "the compiler broke"

let shown sources = String.concat "\n\n" (List.map snd sources)

let in_elm laws = Option.fold ~none:[] ~some:(fun elm -> laws (by_elm ~elm)) (Sys.getenv_opt "DARTEA_ELM")

let agree_on ~elm ~name ~count gen ~sources =
  let by_elm = by_elm ~elm in
  let print program = shown (sources program) in
  Test.make ~name ~count ~print gen (fun program ->
      match (by_elm (sources program), by_dartea (sources program)) with
      | Set_apart, _ | _, Set_apart | Refused _, Refused _ -> true
      | Printed one, Printed other when String.equal one other -> true
      | Printed one, Printed other -> Test.fail_reportf "elm prints:\n%s\ndartea prints:\n%s" one other
      | Refused report, Printed _ -> Test.fail_reportf "only elm refuses:\n%s" report
      | Printed _, Refused report -> Test.fail_reportf "only dartea refuses:\n%s" report)

let agree = agree_on ~count ~sources:(fun source -> [ ("Answers.elm", source) ])

let gen_lexeme =
  let joined low high pieces =
    Gen.map (String.concat "") (Gen.list_size (Gen.int_range low high) (Gen.oneof_list pieces))
  in
  let quoted quote = Gen.map (fun inside -> quote ^ inside ^ quote) in
  Gen.oneof
    [
      joined 1 5 [ "0"; "1"; "7"; "."; "e"; "E"; "-"; "+"; "_"; "x"; "0x"; "A"; "f"; "00"; "12"; " " ];
      quoted "\"" (joined 0 3 [ "a"; "\\n"; "\\"; "\\\""; "\\t"; "\\b"; "\\ "; "\\'"; "\\r"; "\\0"; "\\\\"; "'"; "\n"; "\t"; "é"; "\\u{41}"; "\\u{0041}"; "\\u{1F600}"; "\\u{110000}"; "\\u{0001F600}"; "\\u{}"; "{-"; "--" ]);
      Gen.map (Printf.sprintf "String.fromChar %s") (quoted "'" (joined 0 2 [ "a"; "\\n"; "\\'"; "\\\""; "\""; "\\t"; "\\\\"; "\n"; "\t"; "é"; "😀"; "\\u{0041}"; "\\u{1F600}"; " " ]));
      quoted "\"\"\"" (joined 0 3 [ "a"; "\""; "\"\""; "\n"; "\\n"; "\\\""; "\t"; "é"; "'"; "\\" ]);
      joined 1 4 [ "x"; "_"; "X"; "1"; "'"; "."; "$" ];
      Gen.map (fun inside -> "1 " ^ inside) (joined 1 3 [ "{-"; "-}"; "--"; "\n"; " "; "a"; "\t"; "{"; "}"; "-" ]);
      Gen.map (fun operator -> "4 " ^ operator ^ " 2") (joined 1 3 [ "+"; "-"; "*"; "/"; "//"; "^"; "<"; ">"; "="; "|"; "&"; " "; ":"; "."; "," ]);
      Gen.map (fun inside -> "f" ^ inside) (joined 1 4 [ " "; "-"; "x"; "1"; "("; ")"; "."; "a"; "r"; "+" ]);
    ]

let gen_lexemes =
  Gen.map
    (Printf.sprintf
       "module Answers exposing (answers)\n\n\nx =\n    7\n\n\nr =\n    { a = 3, x = 4 }\n\n\nf n =\n    n\n\n\nanswers : Int -> String\nanswers model =\n    Debug.toString ( model, tested )\n\n\ntested =\n    %s\n")
    gen_lexeme

let suite =
  Option.fold ~none:[]
    ~some:(fun elm ->
      QCheck_ounit.to_ounit2_test_list
        [
          agree ~elm ~name:"a program means what Elm says it means"
            (Gen.map answers_source Dartea_test_program_laws.gen_program);
          agree ~elm ~name:"a program over the library means what Elm says it means"
            Dartea_test_rich_program.gen_source;
          agree ~elm ~name:"a program with broken text is refused exactly when Elm refuses it"
            (Gen.map2
               (fun program edits -> Dartea_test_program_laws.applied (answers_source program) edits)
               Dartea_test_program_laws.gen_program Dartea_test_program_laws.gen_edits);
          agree ~elm ~name:"a literal is read as Elm reads it" gen_lexemes;
          agree ~elm ~name:"a signature is accepted exactly when Elm accepts it"
            Dartea_test_signature_laws.gen_any;
          agree ~elm ~name:"a broken program over the library is refused exactly when Elm refuses it"
            (Gen.map2 Dartea_test_program_laws.applied Dartea_test_rich_program.gen_source
               Dartea_test_program_laws.gen_edits);
        ])
    (Sys.getenv_opt "DARTEA_ELM")
