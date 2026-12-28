open QCheck2

type moment = { seconds : int; offset : int; eras : (int * int) list }

let source =
  {|module Main exposing (..)

import Time


told millis offset eras =
    let
        zone =
            Time.customZone offset (List.map (\( start, moved ) -> { start = start, offset = moved }) eras)

        at =
            Time.millisToPosix millis
    in
    List.map (\part -> part zone at) [ Time.toYear, Time.toDay, Time.toHour, Time.toMinute, Time.toSecond ]
        ++ [ month (Time.toMonth zone at), weekday (Time.toWeekday zone at) ]


month at =
    case at of
        Time.Jan -> 0
        Time.Feb -> 1
        Time.Mar -> 2
        Time.Apr -> 3
        Time.May -> 4
        Time.Jun -> 5
        Time.Jul -> 6
        Time.Aug -> 7
        Time.Sep -> 8
        Time.Oct -> 9
        Time.Nov -> 10
        Time.Dec -> 11


weekday at =
    case at of
        Time.Sun -> 0
        Time.Mon -> 1
        Time.Tue -> 2
        Time.Wed -> 3
        Time.Thu -> 4
        Time.Fri -> 5
        Time.Sat -> 6
|}

let gen_moment =
  let gen_offset = Gen.int_range (-840) 840 in
  Gen.map3
    (fun seconds offset eras ->
      { seconds; offset; eras = List.sort (fun (one, _) (other, _) -> Int.compare other one) eras })
    (Gen.int_range (-6_000_000_000) 20_000_000_000)
    gen_offset
    (Gen.list_size (Gen.int_range 0 3) (Gen.pair (Gen.int_range (-100_000_000) 300_000_000) gen_offset))

let civil { seconds; offset; eras } =
  let minutes = if seconds >= 0 then seconds / 60 else (seconds - 59) / 60 in
  let moved = List.find_opt (fun (start, _) -> start < minutes) eras |> Option.fold ~none:offset ~some:snd in
  let parts = Unix.gmtime (float_of_int (seconds + (moved * 60))) in
  [ parts.tm_year + 1900; parts.tm_mday; parts.tm_hour; parts.tm_min; parts.tm_sec; parts.tm_mon; parts.tm_wday ]

let written items = "[" ^ String.concat "," items ^ "]"

let law =
  Test.make ~name:"a moment falls on the day and hour that the calendar of the system gives" ~count:3
    ~print:(fun moments ->
      String.concat "\n" (List.map (fun { seconds; offset; _ } -> Printf.sprintf "%d at %d" seconds offset) moments))
    (Gen.list_size (Gen.return 400) gen_moment)
    (fun moments ->
      let compiled =
        Node_runner.output_of
          (Dartea.Compiler.compile_modules ~entry:None (Project.Sources.of_list [ Node_runner.source "Main.elm" source ]))
      in
      let asked { seconds; offset; eras } =
        let list = List.fold_right (fun (start, moved) rest -> Printf.sprintf "{hd:[%d,%d],tl:%s}" start moved rest) eras "0" in
        Printf.sprintf "[%d,%d,%s]" (seconds * 1000) offset list
      in
      let expr =
        Printf.sprintf
          "%s.map((asked) => { const parts = []; for (let rest = Main.told(...asked); rest !== 0; rest = rest.tl) parts.push(rest.hd); return parts; })"
          (written (List.map asked moments))
      in
      let wanted = written (List.map (fun moment -> written (List.map string_of_int (civil moment))) moments) in
      let told = Node_runner.evaluate ~compiled ~expr in
      String.equal told wanted || Test.fail_reportf "told   %s\nwanted %s" told wanted)

let suite = QCheck_ounit.to_ounit2_test_list ~rand:(Random.State.make [| 0 |]) [ law ]
