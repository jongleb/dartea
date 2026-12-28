open QCheck2

let gen_worker name =
  let words = Printf.sprintf in
  let gen_time = Gen.map (fun micros -> words "%d.%03d" (micros / 1000) (micros mod 1000)) (Gen.int_range 1000 60000) in
  let gen_number inside =
    Gen.oneof_weighted
      [ (1, Gen.map string_of_int (Gen.int_range 0 99)); (2, Gen.oneof_list inside); (1, Gen.map (words "(%s * 7 + 1)") (Gen.oneof_list inside)) ]
  in
  let rec gen_task size inside =
    let gen_leaf =
      Gen.oneof_weighted
        [
          (2, Gen.map (words "Task.succeed %s") (gen_number inside));
          (4, Gen.map (words "say name %s") (gen_number inside));
          (1, Gen.map (words "Task.fail (String.fromInt %s)") (gen_number inside));
          (1, Gen.return "Task.map Time.posixToMillis Time.now");
        ]
    in
    if size = 0 then gen_leaf
    else
      let fresh = words "v%d" (List.length inside) in
      let gen_inner = gen_task (size / 2) inside in
      let gen_rest = gen_task (size / 2) (fresh :: inside) in
      let gen_nap = Gen.map2 (words "nap %s (\\_ -> %s)") gen_time (gen_task (size - 1) inside) in
      Gen.oneof_weighted
        [
          (1, gen_leaf);
          (4, gen_nap);
          (3, Gen.map2 (fun first rest -> words "((%s) |> Task.andThen (\\%s -> %s))" first fresh rest) gen_inner gen_rest);
          (2, Gen.map2 (words "((%s) |> Task.onError (heal name (%s)))") gen_inner gen_inner);
          (1, Gen.map2 (words "Task.map2 (+) (%s) (%s)") gen_inner gen_inner);
          (2, Gen.map2 (words "(Process.spawn (%s) |> Task.andThen (\\_ -> %s))") gen_inner gen_inner);
          ( 4,
            Gen.map3
              (words "(Process.spawn (%s) |> Task.andThen (stop %s) |> Task.andThen (\\_ -> %s))")
              gen_inner gen_time gen_inner );
          (1, Gen.map2 (words "(Process.spawn (%s) |> Task.andThen Process.kill |> Task.andThen (\\_ -> %s))") gen_nap gen_inner);
        ]
  in
  let gen_command =
    let gen_whole = Gen.bind (Gen.int_range 1 12) (fun size -> gen_task size [ "seed" ]) in
    Gen.oneof
      [
        Gen.map (words "Task.attempt Done (%s)") gen_whole;
        Gen.map (words "Task.perform Kept (Process.spawn (%s))") gen_whole;
      ]
  in
  let gen_roll =
    Gen.map2 words
      (Gen.oneof_list
         [
           format_of_string "Random.generate Rolled (Random.int 0 %d)";
           "Random.generate Rolled (Random.map2 (+) (Random.int 0 %d) (Random.int 0 9))";
           "Cmd.map identity (Random.generate Rolled (Random.int 0 %d))";
         ])
      (Gen.int_range 1 999)
  in
  let gen_commands =
    Gen.map2
      (fun roll commands -> String.concat "\n        , " (roll :: commands))
      gen_roll
      (Gen.list_size (Gen.int_range 0 4) gen_command)
  in
  let gen_program =
    Gen.map3
      (fun opening rolled time ->
        words
          {|module %s exposing (main)

import Process
import Random
import Task exposing (Task)
import Time


type Msg
    = Done (Result String Int)
    | Kept Process.Id
    | Rolled Int
    | Enough
    | Idle


type alias Model =
    { name : String, seed : Int, kept : List Process.Id, turns : Int }


say : String -> Int -> Task x Int
say name number =
    Task.succeed number |> Task.andThen (\found -> Task.succeed (Debug.log ("%s " ++ name) found))


nap : Float -> (() -> Task x a) -> Task x a
nap time next =
    Process.sleep time |> Task.andThen next


heal : String -> Task x Int -> String -> Task x Int
heal name task word =
    say (name ++ word) 0 |> Task.andThen (\_ -> task)


stop : Float -> Process.Id -> Task x ()
stop time id =
    nap time (\_ -> Process.kill id)


started : String -> Int -> Cmd Msg
started name seed =
    Cmd.batch
        [ Task.perform (\_ -> Enough) (Process.sleep %s)
        , %s
        ]


again : String -> Int -> Cmd Msg
again name seed =
    Cmd.batch
        [ %s
        ]


update : Msg -> Model -> ( Model, Cmd Msg )
update msg model =
    case msg of
        Done result ->
            ( model, Task.perform (\_ -> Idle) (say (model.name ++ "done") (Result.withDefault -1 result)) )

        Kept id ->
            ( { model | kept = id :: model.kept }, Cmd.none )

        Rolled number ->
            ( { model | turns = model.turns + 1 }
            , Cmd.batch
                [ Task.perform (\_ -> Idle) (say (model.name ++ "rolled") number)
                , if model.turns < 2 then
                    again model.name number

                  else
                    Cmd.none
                ]
            )

        Enough ->
            ( { model | kept = [] }, Task.perform (\_ -> Idle) (Task.sequence (List.map Process.kill model.kept)) )

        Idle ->
            ( model, Cmd.none )


main : Program String Model Msg
main =
    Platform.worker
        { init = \name -> ( { name = name, seed = 0, kept = [], turns = 0 }, started name 0 )
        , update = update
        , subscriptions = \_ -> Sub.none
        }
|}
          name name time opening rolled)
      gen_commands gen_commands gen_time
  in
  Gen.map
    (fun (program, later) ->
      {
        Dartea_test_worker_laws.program;
        script =
          words
            {|await clock.alone(async () => {
  clock.hear("%s");
  Program.init({ flags: "a" });
  await clock.pass(%d);
  Program.init({ flags: "b" });
  await clock.pass(5000);
  heard.push(clock.told());
});
|}
            name later;
      })
    (Gen.pair gen_program (Gen.int_range 1 80))

let clock =
  {|const setTimeout = globalThis.setTimeout;
const print = console.log;
const clock = (() => {
  let now = 0;
  let count = 0;
  let timers = [];
  let lines = [];
  let instant = [];
  let name;
  let turn = Promise.resolve();
  const quiet = () => new Promise((settle) => setImmediate(() => setImmediate(settle)));
  const close = () => {
    if (instant.length > 0) lines.push(now + ":" + instant.sort().join(","));
    instant = [];
  };
  globalThis.setTimeout = (run, wait = 0, ...given) => {
    count += 1;
    timers.push({ id: count, due: now + wait, run: () => run(...given) });
    return count;
  };
  globalThis.requestAnimationFrame = (run) => globalThis.setTimeout(() => run(now - 3), 16 - (now % 16));
  globalThis.cancelAnimationFrame = (id) => globalThis.clearTimeout(id);
  globalThis.clearTimeout = (id) => {
    timers = timers.filter((timer) => timer.id !== id);
  };
  Date.now = () => 1700000000000 + Math.floor(now);
  console.log = (line) => {
    if (line.startsWith(name + " ")) instant.push(line.slice(name.length + 1));
    else if (!/^W\d+ /.test(line)) print(line);
  };
  return {
    alone: (run) => (turn = turn.then(run)),
    hear: (heard) => {
      now = 0;
      timers = [];
      lines = [];
      name = heard;
    },
    pass: async (time) => {
      const end = now + time;
      await quiet();
      for (;;) {
        const [next] = timers.filter((timer) => timer.due <= end).sort((one, other) => one.due - other.due || one.id - other.id);
        if (next === undefined) break;
        if (next.due > now) close();
        now = next.due;
        clearTimeout(next.id);
        next.run();
        await quiet();
      }
      close();
      now = end;
    },
    say: (line) => instant.push(line),
    told: () => lines.join("  "),
  };
})();|}

let suite =
  let ground =
    {
      Dartea_test_worker_laws.packages = [ ("elm/random", "1.0.0"); ("elm/time", "1.0.0") ];
      indirect = [];
      opening = clock;
      pause = 1;
    }
  in
  let by_dartea size = Dartea_test_worker_laws.by_dartea ~size ~ground in
  Sample.seeded
    (Dartea_test_worker_laws.agree ~gen_worker ~name:"processes sleep, spawn and die the same when minified" (by_dartea Readable) (by_dartea Minified)
    :: Option.fold ~none:[]
         ~some:(fun elm ->
           [
             Dartea_test_worker_laws.agree ~gen_worker ~name:"processes sleep, spawn and die as Elm's do"
               (Dartea_test_worker_laws.by_elm ~elm ~ground)
               (by_dartea Readable);
           ])
         (Sys.getenv_opt "DARTEA_ELM"))
