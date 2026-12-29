open QCheck2
module Names = Set.Make (String)

type slip = Shadow | Mismatch | Unbound

type health = Sound | Slip of slip

(** A module with the numbers of the modules it imports, all lower than its own. *)
type module_ = { number : int; imports : int list; health : health }

(** A module that is told off, with the title of its report. *)
type blame = { culprit : string; title : string }

let name number = Printf.sprintf "M%d" number

let text { number; imports; health } =
  let count = Option.fold ~none:"Int" ~some:(fun first -> Printf.sprintf "M%d.Count%d" first first) (List.nth_opt imports 0) in
  let calls = List.map (fun other -> Printf.sprintf " + M%d.count%d n" other other) imports |> String.concat "" in
  let body =
    match health with
    | Sound -> "n" ^ calls
    | Slip Shadow -> Printf.sprintf "let\n        twice n =\n            n * 2\n    in\n    twice n%s" calls
    | Slip Mismatch -> "\"\""
    | Slip Unbound -> "n + nowhere" ^ calls
  in
  Printf.sprintf
    "module M%d exposing (..)\n\n%s\n\n\ntype alias Count%d =\n    %s\n\n\ncount%d : Int -> Count%d\ncount%d n =\n    %s\n" number
    (String.concat "\n" (List.map (fun other -> "import " ^ name other) imports))
    number count number number number body

let main modules =
  Printf.sprintf "module Main exposing (main)\n\nimport Html\n%s\n\n\nmain =\n    Html.text \"\"\n"
    (String.concat "\n" (List.map (fun { number; _ } -> "import " ^ name number) modules))

let files modules =
  ("Main.elm", main modules) :: List.map (fun module_ -> (name module_.number ^ ".elm", text module_)) modules

let show blames = String.concat "\n" (List.map (fun { culprit; title } -> culprit ^ ": " ^ title) blames)

let in_order blames = List.sort (fun one other -> String.compare one.culprit other.culprit) blames

let expected modules =
  let title = function Shadow -> "SHADOWING" | Mismatch -> "TYPE MISMATCH" | Unbound -> "NAMING ERROR" in
  List.fold_left
    (fun (broken, blames) { number; imports; health } ->
      let culprit = name number in
      if List.exists (fun other -> Names.mem (name other) broken) imports then (Names.add culprit broken, blames)
      else
        match health with
        | Sound -> (broken, blames)
        | Slip slip -> (Names.add culprit broken, { culprit; title = title slip } :: blames))
    (Names.empty, []) modules
  |> snd |> in_order

let by_dartea modules =
  let outcome =
    Dartea.Compiler.compile_modules ~entry:(Some "Main")
      (Project.Sources.of_list (List.map (fun (path, text) -> Node_runner.source path text) (files modules)))
  in
  let sources = Reporting.Sources.of_list outcome.sources in
  List.map (Reporting.Sources.report sources) outcome.errors
  |> List.map (fun (report : Reporting.Report.t) ->
         { culprit = Filename.remove_extension report.region.file; title = report.title })
  |> in_order

let by_elm ~elm modules =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json" Dartea_test_page_laws.elm_json;
  Sample.written ~folder ~path:"told.cjs"
    {|const report = JSON.parse(require("node:fs").readFileSync("report", "utf8") || '{"errors":[]}');
if (report.errors === undefined) throw new Error(JSON.stringify(report));
for (const { name, problems } of report.errors) for (const { title } of problems) console.log([name, title].join("\t"));
|};
  List.iter (fun (path, text) -> Sample.written ~folder ~path:("src/" ^ path) text) (files modules);
  Printf.sprintf "cd %s && { %s make src/Main.elm --output=/dev/null --report=json > log 2> report; node told.cjs 2>&1; }"
    (Filename.quote folder) (Filename.quote elm)
  |> Dartea_test_elm_laws.output
  |> Result.map (fun told ->
         String.split_on_char '\n' told
         |> List.filter_map (fun line ->
                match String.split_on_char '\t' line with [ culprit; title ] -> Some { culprit; title } | _ -> None)
         |> in_order)

let gen_modules ~most =
  let open Gen in
  let gen_health = oneof_weighted [ (4, return Sound); (1, map (fun slip -> Slip slip) (oneof_list [ Shadow; Mismatch; Unbound ])) ] in
  let* size = int_range 1 most and* density = int_range 1 9 in
  flatten_list
    (List.init size (fun number ->
         let+ kept = list_size (return number) (int_range 1 9) and+ health = gen_health in
         let imports = List.mapi (fun other roll -> (other, roll)) kept |> List.filter (fun (_, roll) -> roll <= density) |> List.map fst in
         { number; imports; health }))

let agree ~wanted ~found =
  String.equal (show wanted) (show found) || Test.fail_reportf "wanted\n%s\n\nfound\n%s" (show wanted) (show found)

let print modules = String.concat "\n" (List.map (fun (path, text) -> "==== " ^ path ^ "\n" ^ text) (files modules))

let laws =
  [
    Test.make ~name:"only a module with a slip of its own is told off, once" ~print
      ~count:(Sample.setting "DARTEA_BLAME_LAWS" ~default:60)
      (gen_modules ~most:12)
      (fun modules -> agree ~wanted:(expected modules) ~found:(by_dartea modules));
    Test.make ~name:"a sound project of many modules that all import each other compiles" ~print
      ~count:(Sample.setting "DARTEA_BLAME_LAWS" ~default:3)
      (Gen.map (List.map (fun module_ -> { module_ with health = Sound })) (gen_modules ~most:60))
      (fun modules -> agree ~wanted:[] ~found:(by_dartea modules));
  ]

let elm_law ~elm =
  Test.make ~name:"the same modules are told off as by Elm" ~print
    ~count:(Sample.setting "DARTEA_BLAME_LAWS" ~default:10)
    (gen_modules ~most:12)
    (fun modules ->
      by_elm ~elm modules
      |> Result.fold
           ~ok:(fun wanted -> agree ~wanted ~found:(by_dartea modules))
           ~error:(Test.fail_reportf "elm did not judge:\n%s"))

let suite =
  laws @ Option.fold ~none:[] ~some:(fun elm -> [ elm_law ~elm ]) (Sys.getenv_opt "DARTEA_ELM")
  |> Sample.seeded
