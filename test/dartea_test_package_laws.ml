open QCheck2

type release = { version : Packages.Version.t; needs : (string * Packages.Version.Range.t) list }
type world = { shelf : (string * release list) list; wanted : (string * Packages.Version.Range.t) list }

let names = [ "ant"; "bee"; "cat"; "dog" ]

let gen_version =
  Gen.map3
    (fun major minor patch : Packages.Version.t -> { major; minor; patch })
    (Gen.int_range 1 2) (Gen.int_range 0 1) (Gen.int_range 0 1)

let gen_range =
  Gen.oneof_weighted
    [
      (1, Gen.map (fun version -> Packages.Version.Range.Exactly version) gen_version);
      (4, Gen.map (fun version -> Packages.Version.Range.Upward version) gen_version);
    ]

let gen_needs count = Gen.map2
    (fun names ranges -> List.combine names (List.filteri (fun at _ -> at < List.length names) ranges))
    (Gen.map2
       (fun count names -> List.filteri (fun at _ -> at < count) names)
       (Gen.int_range 0 count) (Gen.shuffle_list names))
    (Gen.list_size (Gen.return 4) gen_range)

let gen_world =
  let gen_release = Gen.map2 (fun version needs -> { version; needs }) gen_version (gen_needs 2) in
  let once releases =
    List.sort_uniq (fun one other -> Packages.Version.compare one.version other.version) releases
  in
  Gen.map2
    (fun shelves wanted -> { shelf = List.combine names shelves; wanted })
    (Gen.list_size (Gen.return 4) (Gen.map once (Gen.list_size (Gen.int_range 0 4) gen_release)))
    (gen_needs 3)

let fits range (version : Packages.Version.t) =
  match range with
  | Packages.Version.Range.Exactly wanted -> Packages.Version.compare wanted version = 0
  | Upward wanted -> wanted.major = version.major && Packages.Version.compare version wanted >= 0

let law_solver_finds_an_answer_when_there_is_one =
  let written { shelf; wanted } =
    let shown needs =
      String.concat ", "
        (List.map (fun (name, range) -> name ^ " " ^ Packages.Version.Range.show range) needs)
    in
    String.concat "\n"
      (("wanted: " ^ shown wanted)
      :: List.concat_map
           (fun (name, releases) ->
             List.map
               (fun { version; needs } ->
                 Printf.sprintf "%s %s needs %s" name (Packages.Version.show version) (shown needs))
               releases)
           shelf)
  in
  Test.make ~name:"the solver answers exactly when some choice of versions fits" ~count:1500 ~print:written
    gen_world
    (fun { shelf; wanted } ->
      let needs_of name version =
        List.find_map
          (fun release ->
            if Packages.Version.compare release.version version = 0 then Some release.needs else None)
          (List.assoc name shelf)
        |> Option.value ~default:[]
      in
      let holds chosen =
        let met = List.for_all (fun (name, range) -> Option.fold ~none:false ~some:(fits range) (List.assoc_opt name chosen)) in
        met wanted && List.for_all (fun (name, version) -> met (needs_of name version)) chosen
      in
      let choices =
        List.fold_left
          (fun built (name, releases) ->
            List.concat_map
              (fun chosen ->
                chosen :: List.map (fun { version; _ } -> (name, version) :: chosen) releases)
              built)
          [ [] ] shelf
        |> List.filter holds
      in
      let view : Packages.Solver.view =
        {
          versions = (fun name -> List.map (fun { version; _ } -> version) (List.assoc name shelf));
          dependencies = needs_of;
        }
      in
      match (Packages.Solver.solve view wanted, choices) with
      | Error _, [] -> true
      | Error _, _ :: _ -> Test.fail_report "gave up, but there is an answer"
      | Ok picks, _ ->
          let chosen = List.map (fun (pick : Packages.Pick.t) -> (pick.package, pick.version)) picks in
          if not (holds chosen) then Test.fail_report "the answer breaks a range";
          if
            List.exists (fun (name, _) -> holds (List.remove_assoc name chosen)) chosen
          then Test.fail_report "the answer holds a package nobody needs";
          List.for_all
            (fun (name, _) ->
              let best =
                List.filter_map (List.assoc_opt name) choices
                |> List.fold_left Packages.Version.later (List.assoc name chosen)
              in
              Packages.Version.compare best (List.assoc name chosen) = 0
              || Test.fail_report "the first package asked for could be newer")
            (List.filteri (fun at _ -> at = 0) wanted))

let law_versions_survive_writing =
  Test.make ~name:"versions, ranges and locks read back what they wrote" ~count:1000
    ~print:(fun packages -> Packages.Lock.shown packages)
    (Gen.map
       (List.map (fun (package, version) : Packages.Pick.t -> { package; version }))
       (Gen.map2
          (fun names versions -> List.combine names (List.filteri (fun at _ -> at < 4) versions))
          (Gen.shuffle_list names)
          (Gen.list_size (Gen.return 4)
             (Gen.map3
                (fun major minor patch : Packages.Version.t -> { major; minor; patch })
                Gen.nat_small Gen.nat Gen.nat_small))))
    (fun picks ->
      let read = (Packages.Lock.decode ~file:"dartea.lock" (Packages.Lock.shown picks)).packages in
      read = List.sort Packages.Pick.by_name picks
      && List.for_all
           (fun (pick : Packages.Pick.t) ->
             Packages.Version.of_string (Packages.Version.show pick.version) = Some pick.version
             && List.for_all
                  (fun range ->
                    Packages.Version.Range.of_string (Packages.Version.Range.show range) = Some range)
                  [ Packages.Version.Range.Exactly pick.version; Upward pick.version ])
           picks)

type parser =
  | Symbol of string
  | Letter of char
  | Many of char
  | Commit
  | Backtrack of parser
  | Follow of parser * parser
  | Choice of parser list

type spent = Consumed | Untouched

type step = Good of spent * int | Bad of spent * int list

let gen_parser_question =
  let gen_parser =
    Gen.sized_size (Gen.int_range 0 12)
    @@ Gen.fix (fun self size ->
           let leaf =
             Gen.oneof
               [
                 Gen.map (fun text -> Symbol text) (Gen.oneof_list [ "a"; "ab"; "b"; "\n"; "a\nb"; "ba" ]);
                 Gen.map (fun letter -> Letter letter) (Gen.oneof_list [ 'a'; 'b'; '\n' ]);
                 Gen.map (fun letter -> Many letter) (Gen.oneof_list [ 'a'; 'b'; '\n' ]);
                 Gen.return Commit;
               ]
           in
           if size <= 0 then leaf
           else
             Gen.oneof_weighted
               [
                 (1, leaf);
                 (2, Gen.map (fun inside -> Backtrack inside) (self (size - 1)));
                 (4, Gen.map2 (fun one other -> Follow (one, other)) (self (size / 2)) (self (size / 2)));
                 (3, Gen.map (fun choices -> Choice choices) (Gen.list_size (Gen.int_range 0 3) (self (size / 3))));
               ])
  in
  let quoted text = "\"" ^ String.concat "\\n" (String.split_on_char '\n' text) ^ "\"" in
  let letter value = if Char.equal value '\n' then "'\\n'" else Printf.sprintf "'%c'" value in
  let rec elm parser =
    match parser with
    | Symbol text -> Printf.sprintf "(Parser.symbol %s)" (quoted text)
    | Letter value -> Printf.sprintf "(Parser.chompIf (\\c -> c == %s))" (letter value)
    | Many value -> Printf.sprintf "(Parser.chompWhile (\\c -> c == %s))" (letter value)
    | Commit -> "(Parser.commit ())"
    | Backtrack inside -> Printf.sprintf "(Parser.backtrackable %s)" (elm inside)
    | Follow (one, other) -> Printf.sprintf "(%s |. %s)" (elm one) (elm other)
    | Choice choices -> Printf.sprintf "(Parser.oneOf [ %s ])" (String.concat ", " (List.map elm choices))
  in
  let either one other =
    match (one, other) with Untouched, Untouched -> Untouched | Consumed, _ | _, Consumed -> Consumed
  in
  let rec run subject at parser =
    let sees text =
      at + String.length text <= String.length subject
      && String.equal (String.sub subject at (String.length text)) text
    in
    match parser with
    | Symbol text -> if sees text then Good (Consumed, at + String.length text) else Bad (Untouched, [ at ])
    | Letter value ->
        if sees (String.make 1 value) then Good (Consumed, at + 1) else Bad (Untouched, [ at ])
    | Many value ->
        let rec stop at =
          if at < String.length subject && Char.equal subject.[at] value then stop (at + 1) else at
        in
        Good ((if stop at > at then Consumed else Untouched), stop at)
    | Commit -> Good (Consumed, at)
    | Backtrack inside -> begin
        match run subject at inside with
        | Good (_, at) -> Good (Untouched, at)
        | Bad (_, dead) -> Bad (Untouched, dead)
      end
    | Follow (one, other) -> begin
        match run subject at one with
        | Bad _ as bad -> bad
        | Good (spent, at) -> begin
            match run subject at other with
            | Good (more, at) -> Good (either spent more, at)
            | Bad (more, dead) -> Bad (either spent more, dead)
          end
      end
    | Choice choices ->
        let rec first dead choices =
          match choices with
          | [] -> Bad (Untouched, dead)
          | choice :: rest -> begin
              match run subject at choice with
              | Bad (Untouched, more) -> first (dead @ more) rest
              | (Good _ | Bad (Consumed, _)) as step -> step
            end
        in
        first [] choices
  in
  Gen.map2
    (fun parser subject : Dartea_test_library_laws.question ->
      let place at =
        let before = String.sub subject 0 at in
        let lines = String.split_on_char '\n' before in
        Printf.sprintf "%d:%d" (List.length lines) (String.length (List.nth lines (List.length lines - 1)) + 1)
      in
      {
        asked =
          Printf.sprintf
            "case Parser.run (Parser.getChompedString %s) %s of\n        Ok text -> \"ok \" ++ String.fromInt (String.length text)\n        Err dead -> String.join \" \" (List.map (\\end -> String.fromInt end.row ++ \":\" ++ String.fromInt end.col) dead)"
            (elm parser) (quoted subject);
        answer =
          (match run subject 0 parser with
          | Good (_, at) -> "ok " ^ string_of_int at
          | Bad (_, dead) -> String.concat " " (List.map place dead));
      })
    gen_parser
    (Gen.string_size ~gen:(Gen.oneof_weighted [ (3, Gen.return 'a'); (3, Gen.return 'b'); (1, Gen.return '\n') ]) (Gen.int_range 0 8))

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      law_solver_finds_an_answer_when_there_is_one;
      law_versions_survive_writing;
      Dartea_test_library_laws.law ~imports:[ "Parser exposing ((|.))" ] "Parser" gen_parser_question;
    ]
