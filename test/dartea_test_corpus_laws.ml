open QCheck2

type verdict = Accepted | Refused of { title : string; line : int }

(** One change of a written file, at a token counted from the start. *)
type edit = Drop | Twice | Swap | Borrow of int | Write of string | Indent of int

type sample = { origin : string; written : string; edited : string }

let token =
  Str.regexp
    {|{-\([^-]\|-[^}]\)*-}\|--[^
]*\|"""\|"\([^"\\
]\|\\.\)*"\|'\([^'\\
]\|\\[^u]\|\\u{[^}]*}\)'\|[A-Za-z_][A-Za-z0-9_]*\(\.[A-Za-z_][A-Za-z0-9_]*\)*\|[0-9][0-9A-Za-z.]*\|
 *\| +\|[-+/*=.<>:&|^?%!~$]+\|[^A-Za-z0-9]|}

let tokens text =
  Str.full_split token text |> List.map (function Str.Text piece | Str.Delim piece -> piece) |> Array.of_list

let applied written edits =
  List.fold_left
    (fun pieces (place, edit) ->
      let matters at =
        let piece = pieces.(at) in
        match edit with
        | Indent _ -> String.starts_with ~prefix:"\n" piece && String.length piece > 1
        | Drop | Twice | Swap | Borrow _ | Write _ -> not (String.equal (String.trim piece) "")
      in
      let targets = List.filter matters (List.init (Array.length pieces) Fun.id) |> Array.of_list in
      if Array.length targets < 2 then pieces
      else
        let nth place = targets.(place mod Array.length targets) in
        let at = nth place in
        let changed = Array.copy pieces in
        let () =
          match edit with
          | Drop -> changed.(at) <- ""
          | Twice -> changed.(at) <- pieces.(at) ^ " " ^ pieces.(at)
          | Swap ->
              let other = nth (place + 1) in
              changed.(at) <- pieces.(other);
              changed.(other) <- pieces.(at)
          | Borrow from -> changed.(at) <- pieces.(nth from)
          | Write text -> changed.(at) <- text
          | Indent by -> changed.(at) <- "\n" ^ String.make (max 0 (String.length pieces.(at) - 1 + by)) ' '
        in
        changed)
    (tokens written) edits
  |> Array.to_list |> String.concat ""

let gen_edits =
  let gen_edit =
    Gen.oneof
      [
        Gen.oneof_list [ Drop; Twice; Swap ];
        Gen.map (fun from -> Borrow from) (Gen.int_bound 1_000_000);
        Gen.map (fun by -> Indent by) (Gen.oneof_list [ -4; -2; -1; 1; 2; 4 ]);
        Gen.map
          (fun text -> Write text)
          (Gen.oneof_list
             [ "case"; "of"; "let"; "in"; "if"; "then"; "else"; "->"; "="; ":"; "|"; "\\"; "("; ")"; "["; "]"; "{"; "}"; ",";
               "::"; "++"; ".."; "_"; "-"; "."; "type"; "alias"; "import"; "exposing"; "as"; "()"; "1"; "\"s\""; "'c'"; "|>"; "==" ]);
      ]
  in
  Gen.list_size (Gen.oneof_weighted [ (1, Gen.return 0); (12, Gen.return 1); (3, Gen.return 2) ]) (Gen.pair (Gen.int_bound 1_000_000) gen_edit)

let named at text =
  Str.replace_first
    (Str.regexp {|^\(port module\|module\) +[A-Za-z0-9_.]+|})
    (Printf.sprintf "\\1 Sample%d" at) text

let by_dartea at written =
  let outcome =
    Dartea.Compiler.compile_modules ~entry:None
      (Project.Sources.of_list [ Node_runner.source (Printf.sprintf "Sample%d.elm" at) (named at written) ])
  in
  let sources = Reporting.Sources.of_list outcome.sources in
  let warned =
    List.concat_map (fun (linkable : Dartea.Compiler.linkable) -> linkable.warnings) outcome.modules
    |> List.map (Reporting.Sources.warning sources)
  in
  match List.map (Reporting.Sources.report sources) outcome.errors @ warned with
  | [] -> Accepted
  | report :: _ -> Refused { title = report.title; line = report.region.start.line }

let by_elm ~elm =
  let folder =
    lazy
      (let folder = Sample.folder () in
       Sample.written ~folder ~path:"elm.json" Dartea_test_page_laws.elm_json;
       Unix.mkdir (Filename.concat folder "src") 0o755;
       Sample.written ~folder ~path:"told.cjs"
         {|const report = JSON.parse(require("node:fs").readFileSync("report", "utf8") || '{"errors":[]}');
if (report.errors === undefined) throw new Error(JSON.stringify(report));
for (const { name, problems: [first] } of report.errors) console.log([name, first.title, first.region.start.line].join("\t"));
|};
       folder)
  in
  fun texts ->
    let folder = Lazy.force folder in
    let names = List.mapi (fun at _ -> Printf.sprintf "Sample%d" at) texts in
    List.iter2 (fun name (at, text) -> Sample.written ~folder ~path:(Printf.sprintf "src/%s.elm" name) (named at text)) names
      (List.mapi (fun at text -> (at, text)) texts);
    Sample.written ~folder ~path:"src/Main.elm"
      (Printf.sprintf "module Main exposing (main)\n\nimport Html\n%s\n\n\nmain =\n    Html.text \"\"\n"
         (String.concat "\n" (List.map (( ^ ) "import ") names)));
    let command =
      Printf.sprintf "cd %s && { %s make src/Main.elm --output=/dev/null --report=json > log 2> report; node told.cjs 2>&1; }"
        (Filename.quote folder) (Filename.quote elm)
    in
    Result.map
      (fun told ->
        let verdicts =
          String.split_on_char '\n' told
          |> List.filter_map (fun line ->
                 match String.split_on_char '\t' line with
                 | [ name; title; line ] -> Some (name, Refused { title; line = int_of_string line })
                 | _ -> None)
        in
        List.map (fun name -> Option.value ~default:Accepted (List.assoc_opt name verdicts)) names)
      (Dartea_test_elm_laws.output command)

let corpus ~elm =
  lazy
    (let rec files folder =
       Sys.readdir folder |> Array.to_list |> List.sort String.compare
       |> List.concat_map (fun entry ->
              let path = Filename.concat folder entry in
              if Sys.is_directory path then files path else if Filename.check_suffix path ".elm" then [ path ] else [])
     in
     let installed = Option.fold ~none:[] ~some:files (Sys.getenv_opt "ELM_HOME") in
     let texts =
       List.map (fun path -> (path, Sample.read path)) (files Sample.playground_root @ installed)
       |> List.filter (fun (_, text) ->
              String.length text < 40_000
              && Str.string_match (Str.regexp {|\({-\(-[^}]\|[^-]\)*-}[ \n]*\)?module |}) text 0)
     in
     let rec judged = function
       | [] -> []
       | texts ->
           let now, later = (List.take 60 texts, List.drop 60 texts) in
           let verdicts = by_elm ~elm (List.map snd now) |> Result.fold ~ok:Fun.id ~error:failwith in
           List.combine now verdicts @ judged later
     in
     List.filter_map (fun (file, verdict) -> match verdict with Accepted -> Some file | Refused _ -> None) (judged texts))

let shown = function
  | Accepted -> "accepts"
  | Refused { title; line } -> Printf.sprintf "says %s on line %d" title line

let changes { origin; written; edited } =
  let lines = String.split_on_char '\n' in
  let numbered = List.mapi (fun at line -> (at + 1, line)) in
  let rec apart = function
    | (at, one) :: rest, (_, other) :: rest' ->
        if String.equal one other then apart (rest, rest')
        else Printf.sprintf "%d - %s\n%d + %s" at one at other :: (if List.compare_lengths rest rest' = 0 then apart (rest, rest') else [])
    | _, _ -> []
  in
  origin ^ "\n" ^ String.concat "\n" (List.take 4 (apart (numbered (lines written), numbered (lines edited))))

(** Every text with what to show of it and what Elm says of it. *)
let agree judged =
  let differ =
    List.mapi (fun at (label, wanted, text) -> (label, wanted, by_dartea at text)) judged
    |> List.filter (fun (_, wanted, found) ->
           match (wanted, found) with
           | Accepted, Accepted | Refused _, Refused _ -> false
           | Accepted, Refused _ | Refused _, Accepted -> true)
  in
  List.is_empty differ
  || Test.fail_reportf "%s"
       (String.concat "\n\n"
          (List.map
             (fun (label, wanted, found) -> Printf.sprintf "%s\nelm %s\ndartea %s" label (shown wanted) (shown found))
             differ))

let law ~elm =
  let corpus = corpus ~elm in
  let gen =
    Gen.list_size (Gen.return 40)
      (Gen.map2
         (fun place edits ->
           let files = Lazy.force corpus in
           let origin, written = List.nth files (place mod List.length files) in
           { origin; written; edited = applied written edits })
         (Gen.int_bound 1_000_000) gen_edits)
    |> Gen.no_shrink
  in
  let count = Option.fold ~none:2 ~some:int_of_string (Sys.getenv_opt "DARTEA_CORPUS_LAWS") in
  let by_elm = by_elm ~elm in
  Test.make ~name:"a written file with a slip is refused exactly when Elm refuses it" ~count
    ~print:(fun samples -> String.concat "\n" (List.map changes samples))
    gen
    (fun samples ->
      match by_elm (List.map (fun sample -> sample.edited) samples) with
      | Error report -> Test.fail_reportf "elm did not judge:\n%s" report
      | Ok verdicts ->
          agree (List.map2 (fun sample wanted -> (changes sample, wanted, sample.edited)) samples verdicts))

let suite =
  let seed = Option.fold ~none:0 ~some:int_of_string (Sys.getenv_opt "DARTEA_SEED") in
  Option.fold ~none:[] ~some:(fun elm -> [ law ~elm ]) (Sys.getenv_opt "DARTEA_ELM")
  |> QCheck_ounit.to_ounit2_test_list ~rand:(Random.State.make [| seed |])
