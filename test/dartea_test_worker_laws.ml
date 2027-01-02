open QCheck2

(** What the programs of a law stand on: packages of Elm, and JavaScript that runs before them. *)
type ground = { packages : (string * string) list; indirect : (string * string) list; opening : string; pause : int  (** Milliseconds. *) }

(** A program without a page, and what JavaScript does with it. *)
type worker = { program : string; script : string }

let gen_worker name =
  let choose = Gen.oneof_weighted in
  let words = Printf.sprintf in
  let gen_number inside =
    choose
      [
        (2, Gen.map string_of_int (Gen.int_range 0 20));
        (3, Gen.oneof_list inside);
        (2, Gen.map2 (words "(modBy 97 (%s * 3 + %s))") (Gen.oneof_list inside) (Gen.oneof_list inside));
      ]
  in
  let gen_send inside = Gen.map2 (fun port number -> words "%s%s %s" port name number) (Gen.oneof_list [ "low"; "high" ]) (gen_number inside) in
  let gen_batch gen = Gen.map (fun commands -> words "Cmd.batch [ %s ]" (String.concat ", " commands)) (Gen.list_size (Gen.int_range 0 3) gen) in
  let gen_sends inside = choose [ (1, Gen.return "Cmd.none"); (3, gen_send inside); (1, gen_batch (gen_send inside)) ] in
  let gen_command inside =
    let gen_task =
      Gen.map3
        (fun shape one other -> words shape one other)
        (Gen.oneof_list
           [
             format_of_string "Task.perform Kept (Task.map2 (+) (Task.succeed %s) (Task.succeed %s))";
             "Task.perform Kept (Task.succeed %s |> Task.andThen (\\found -> Task.succeed (found + %s)))";
             "Task.attempt (Result.withDefault %s >> Kept) (Task.fail %s)";
             "Cmd.map (\\found -> Kept (found + %s)) (Task.perform identity (Task.succeed %s))";
           ])
        (gen_number inside) (gen_number inside)
    in
    Gen.sized_size (Gen.int_range 0 2)
      (Gen.fix (fun self size ->
           let leaf = choose [ (1, Gen.return "Cmd.none"); (4, gen_send inside); (2, gen_task) ] in
           if size = 0 then leaf else choose [ (2, leaf); (3, gen_batch (self (size - 1))) ]))
  in
  let gen_watch =
    let gen_port =
      Gen.map2
        (fun port tagger -> words "%s%s %s" port name tagger)
        (Gen.oneof_list [ "one"; "two" ])
        (Gen.oneof_list [ "Came"; "Went"; "(\\n -> Came (n + 1))" ])
    in
    Gen.sized_size (Gen.int_range 0 2)
      (Gen.fix (fun self size ->
           if size = 0 then choose [ (1, Gen.return "Sub.none"); (6, gen_port) ]
           else
             choose
               [
                 (2, gen_port);
                 (1, Gen.map (words "Sub.map identity (%s)") (self (size - 1)));
                 ( 3,
                   Gen.map
                     (fun watched -> words "Sub.batch [ %s ]" (String.concat ", " watched))
                     (Gen.list_size (Gen.int_range 0 3) (self (size - 1))) );
               ]))
  in
  let gen_step gen_sent = Gen.map2 (words "( modBy 97 (total + %s), %s )") (gen_number [ "n" ]) (gen_sent [ "n" ]) in
  let gen_program =
    Gen.map3
      (fun (opening, came) (went, kept) (one, other, limit) ->
        words
          {|port module %s exposing (main)

import Task


port low%s : Int -> Cmd msg


port high%s : Int -> Cmd msg


port one%s : (Int -> msg) -> Sub msg


port two%s : (Int -> msg) -> Sub msg


port ask%s : (Int -> msg) -> Sub msg


port poke%s : (Int -> msg) -> Sub msg


type Msg
    = Came Int
    | Went Int
    | Kept Int
    | Asked Int


main : Program Int Int Msg
main =
    Platform.worker
        { init = \flags -> ( flags, %s )
        , update =
            \msg total ->
                case msg of
                    Came n ->
                        %s

                    Went n ->
                        %s

                    Kept n ->
                        %s

                    Asked n ->
                        ( total, low%s (1000 * n + total) )
        , subscriptions =
            \total ->
                Sub.batch
                    [ ask%s Asked
                    , poke%s Kept
                    , if modBy 7 total < %d then
                        %s

                      else
                        %s
                    ]
        }
|}
          name name name name name name name opening came went kept name name name limit one other)
      (Gen.pair (gen_command [ "flags" ]) (gen_step gen_command))
      (Gen.pair (gen_step gen_command) (gen_step gen_sends))
      (Gen.triple gen_watch gen_watch (Gen.int_range 0 7))
  in
  let gen_script =
    let gen_app = Gen.oneof_list [ "a"; "b" ] in
    let gen_out = Gen.map (fun port -> port ^ name) (Gen.oneof_list [ "low"; "high" ]) in
    let gen_in = Gen.map (fun port -> port ^ name) (Gen.oneof_list [ "one"; "two" ]) in
    let gen_hear = Gen.oneof_list [ "hear"; "hearA"; "hearB" ] in
    let gen_act =
      choose
        [
          (6, Gen.map3 (words "%s.ports.%s?.send(%d);") gen_app gen_in (Gen.int_range 0 50));
          (1, Gen.map3 (words "%s.ports.%s?.unsubscribe(%s);") gen_app gen_out gen_hear);
          (1, Gen.map3 (words "%s.ports.%s?.subscribe(%s);") gen_app gen_out gen_hear);
          ( 1,
            Gen.map3
              (fun app out sent ->
                words
                  "let relayed = false;\nconst once = () => { %s.ports.%s?.unsubscribe(once); if (!relayed) { relayed = true; %s.ports.poke%s.send(%d); } };\n%s.ports.%s?.subscribe(once);"
                  app out app name sent app out)
              gen_app gen_out (Gen.int_range 3 9) );
        ]
    in
    let listen app =
      Gen.map
        (fun outs ->
          String.concat ""
            (List.map (fun out -> words "%s.ports.%s%s?.subscribe(hear%s);\n" app out name (String.uppercase_ascii app)) outs))
        (Gen.oneof_list [ [ "low"; "high" ]; [ "low"; "high" ]; [ "low" ]; [] ])
    in
    Gen.map3
      (fun flags (listen_a, listen_b) acts ->
        words
          "const a = Program.init({ flags: %d });\nconst b = Program.init({ flags: %d });\nconst hearA = (n) => heard.push(\"a\" + n);\nconst hearB = (n) => heard.push(\"b\" + n);\n%s%s%s"
          (fst flags) (snd flags) listen_a listen_b
          (String.concat ""
             (List.map (fun act -> words "await settled();\n{\n%s\n}\nawait settled();\na.ports.ask%s.send(1);\nb.ports.ask%s.send(2);\n" act name name) acts)))
      (Gen.pair (Gen.int_range 0 20) (Gen.int_range 0 20))
      (Gen.pair (listen "a") (listen "b"))
      (Gen.list_size (Gen.int_range 1 5) gen_act)
  in
  Gen.map2 (fun program script -> { program; script }) gen_program gen_script

let count = Sample.setting "DARTEA_WORKER_LAWS" ~default:20

let names = List.init count (Printf.sprintf "W%d")

let heard ~ground ~folder ~opened workers =
  Sample.written ~folder ~path:"run.js"
    (Printf.sprintf
       {|console.warn = console.error = () => {};
const main = async () => {
%s
const tick = () => new Promise((settle) => setTimeout(settle, %d));
const run = async (Program, script) => {
  const heard = [];
  const told = [];
  const settled = async () => {
    await tick();
    told.push(heard.sort().join(" "));
    heard.length = 0;
  };
  try {
    await script(Program, heard, settled);
    await settled();
  } catch (thrown) {
    told.push(String(thrown).split("\n")[0]);
  }
  return told.join(" | ");
};
return Promise.all([
%s]);
};
main().then((all) => { console.log(all.join("\n")); process.exit(0); });
|}
       ground.opening ground.pause
       (String.concat ""
          (List.map2
             (fun name { script; _ } ->
               Printf.sprintf "run(%s, async (Program, heard, settled) => {\nconst hear = (n) => heard.push(n);\n%s}),\n" (opened name) script)
             names workers)));
  Dartea_test_elm_laws.output (Printf.sprintf "cd %s && perl -e 'alarm 20; exec @ARGV' node run.js 2>&1" (Filename.quote folder))
  |> Result.fold ~ok:(String.split_on_char '\n') ~error:(Test.fail_reportf "%s")

let by_elm ~elm ~ground workers =
  let folder = Sample.folder () in
  Sample.written ~folder ~path:"elm.json"
    (let listed packages =
       String.concat ", " (List.map (fun (package, version) -> Printf.sprintf "%S: %S" package version) packages)
     in
     Printf.sprintf
       {|{ "type": "application", "source-directories": ["src"], "elm-version": "0.19.1",
  "dependencies": { "direct": { "elm/core": "1.0.5", "elm/json": "1.1.3"%s }, "indirect": { %s } },
  "test-dependencies": { "direct": {}, "indirect": {} } }|}
       (String.concat "" (List.map (fun package -> ", " ^ listed [ package ]) ground.packages))
       (listed ground.indirect));
  let file name = Printf.sprintf "src/%s.elm" name in
  List.iter2 (fun name { program; _ } -> Sample.written ~folder ~path:(file name) program) names workers;
  Dartea_test_elm_laws.output
    (Printf.sprintf "cd %s && %s make %s --output=elm.js 2>&1" (Filename.quote folder) (Filename.quote elm)
       (String.concat " " (List.map file names)))
  |> Result.iter_error (Test.fail_reportf "%s");
  heard ~ground ~folder ~opened:(Printf.sprintf "require(\"./elm.js\").Elm.%s") workers

let by_dartea ~size ~ground workers =
  let folder = Sample.folder () in
  List.iter2
    (fun name { program; _ } ->
      let outcome =
        Dartea.Compiler.compile_modules ~entry:(Some name)
          (Project.Sources.of_list [ Node_runner.source (name ^ ".elm") program ])
      in
      List.iter
        (fun error -> Test.fail_reportf "%s" (Sample.rendered (Reporting.Sources.of_list outcome.sources) error))
        outcome.errors;
      outcome
      |> Dartea.Delivery.produce ~delivery:(module Dartea.Delivery.Script) ~output:(name ^ ".js") ~size
      |> List.iter (fun (file : Dartea.Delivery.file) -> Sample.written ~folder ~path:file.path file.content))
    names workers;
  heard ~ground ~folder
    ~opened:(fun name -> Printf.sprintf "(require(\"./%s.js\"), globalThis.Dartea.%s)" name name)
    workers

let agree ~name ~gen_worker one other =
  let gen = Gen.no_shrink (Gen.flatten_list (List.map gen_worker names)) in
  Test.make ~name ~count:1 gen (fun workers ->
      List.combine workers (List.combine (one workers) (other workers) |> List.filteri (fun at _ -> at < count))
      |> List.iter (fun ({ program; script }, (wanted, told)) ->
             if not (String.equal wanted told) then
               Test.fail_reportf "%s\n%s\nwanted: %s\ngot:    %s" program script wanted told);
      true)

let laws ~subject ~gen_worker ground =
  let by_dartea size = by_dartea ~size ~ground in
  Sample.seeded
    (agree ~name:(subject ^ " the same when minified") ~gen_worker (by_dartea Readable) (by_dartea Minified)
    :: Option.fold ~none:[]
         ~some:(fun elm -> [ agree ~name:(subject ^ " as Elm's do") ~gen_worker (by_elm ~elm ~ground) (by_dartea Readable) ])
         (Sys.getenv_opt "DARTEA_ELM"))

let suite = laws ~subject:"workers answer" ~gen_worker { packages = []; indirect = []; opening = ""; pause = 100 }
