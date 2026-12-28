open QCheck2

type json =
  | Null
  | Truth of bool
  | Whole of int
  | Half of int
  | Text of string
  | Many of json list
  | Object of (string * json) list

type shape =
  | A_bool
  | An_int
  | A_float
  | A_text
  | A_list of shape
  | A_nullable of shape
  | A_dict of shape
  | A_pair of (string * shape) * (string * shape)
  | One_of of shape * shape

let keys = [ "a"; "b"; "é"; "a b"; "\"" ]

let gen_word =
  Gen.map (String.concat "")
    (Gen.list_size (Gen.int_range 0 4)
       (Gen.oneof_list [ "a"; "b"; "\""; "\\"; "\n"; "\t"; "/"; "é"; "😀"; "\xe2\x80\xa8"; " " ]))

let quoted word =
  let escaped letter =
    match letter with
    | '"' -> "\\\""
    | '\\' -> "\\\\"
    | '\n' -> "\\n"
    | '\t' -> "\\t"
    | letter -> String.make 1 letter
  in
  "\"" ^ String.concat "" (List.map escaped (List.of_seq (String.to_seq word))) ^ "\""

let rec gen_shape depth =
  let base = Gen.oneof_list [ A_bool; An_int; A_float; A_text ] in
  if depth <= 0 then base
  else
    let inside = gen_shape (depth - 1) in
    Gen.oneof
      [
        base;
        Gen.map (fun shape -> A_list shape) inside;
        Gen.map (fun shape -> A_nullable shape) inside;
        Gen.map (fun shape -> A_dict shape) inside;
        Gen.map3
          (fun one other keys ->
            match keys with
            | first :: second :: _ -> A_pair ((first, one), (second, other))
            | [ _ ] | [] -> A_nullable one)
          inside inside (Gen.shuffle_list keys);
        Gen.map2 (fun one other -> One_of (one, other)) inside inside;
      ]

let rec gen_json shape =
  match shape with
  | A_bool -> Gen.map (fun truth -> Truth truth) Gen.bool
  | An_int -> Gen.map (fun number -> Whole number) (Gen.int_range (-99) 99)
  | A_float ->
      Gen.oneof
        [
          Gen.map (fun number -> Whole number) (Gen.int_range (-99) 99);
          Gen.map (fun number -> Half number) (Gen.int_range (-99) 99);
        ]
  | A_text -> Gen.map (fun word -> Text word) gen_word
  | A_list item -> Gen.map (fun items -> Many items) (Gen.list_size (Gen.int_range 0 3) (gen_json item))
  | A_nullable inside -> Gen.oneof [ Gen.return Null; gen_json inside ]
  | A_dict item ->
      Gen.bind (Gen.pair (Gen.shuffle_list keys) (Gen.int_range 0 3)) (fun (keys, count) ->
          Gen.map
            (fun fields -> Object fields)
            (Gen.flatten_list
               (List.map
                  (fun key -> Gen.map (fun value -> (key, value)) (gen_json item))
                  (List.filteri (fun at _ -> at < count) keys))))
  | A_pair ((first, one), (second, other)) ->
      Gen.map2 (fun one other -> Object [ (first, one); (second, other) ]) (gen_json one) (gen_json other)
  | One_of (one, other) -> Gen.oneof [ gen_json one; gen_json other ]

let rec written ~step ~indent json =
  let inner = indent + step in
  let wrapped opened closed items =
    if step = 0 then opened ^ String.concat "," items ^ closed
    else
      let line depth = "\n" ^ String.make depth ' ' in
      opened ^ line inner ^ String.concat ("," ^ line inner) items ^ line indent ^ closed
  in
  match json with
  | Null -> "null"
  | Truth truth -> string_of_bool truth
  | Whole number -> string_of_int number
  | Half number -> Printf.sprintf "%.1f" (Float.of_int number +. 0.5)
  | Text word -> quoted word
  | Many [] -> "[]"
  | Object [] -> "{}"
  | Many items -> wrapped "[" "]" (List.map (written ~step ~indent:inner) items)
  | Object fields ->
      wrapped "{" "}"
        (List.map
           (fun (key, value) ->
             quoted key ^ (if step = 0 then ":" else ": ") ^ written ~step ~indent:inner value)
           fields)

let rec elm_encoded json =
  match json with
  | Null -> "Encode.null"
  | Truth truth -> if truth then "(Encode.bool True)" else "(Encode.bool False)"
  | Whole number -> Printf.sprintf "(Encode.int (%d))" number
  | Half number -> Printf.sprintf "(Encode.float (%.1f))" (Float.of_int number +. 0.5)
  | Text word -> Printf.sprintf "(Encode.string %s)" (quoted word)
  | Many items ->
      Printf.sprintf "(Encode.list identity [ %s ])" (String.concat ", " (List.map elm_encoded items))
  | Object fields ->
      Printf.sprintf "(Encode.object [ %s ])"
        (String.concat ", "
           (List.map
              (fun (key, value) -> Printf.sprintf "( %s, %s )" (quoted key) (elm_encoded value))
              fields))

let rec elm_decoder shape =
  match shape with
  | A_bool -> "(Decode.map Encode.bool Decode.bool)"
  | An_int -> "(Decode.map Encode.int Decode.int)"
  | A_float -> "(Decode.map Encode.float Decode.float)"
  | A_text -> "(Decode.map Encode.string Decode.string)"
  | A_list item -> Printf.sprintf "(Decode.map (Encode.list identity) (Decode.list %s))" (elm_decoder item)
  | A_nullable inside ->
      Printf.sprintf "(Decode.map (Maybe.withDefault Encode.null) (Decode.nullable %s))" (elm_decoder inside)
  | A_dict item ->
      Printf.sprintf "(Decode.map (\\d -> Encode.object (Dict.toList d)) (Decode.dict %s))" (elm_decoder item)
  | A_pair ((first, one), (second, other)) ->
      Printf.sprintf
        "(Decode.map2 (\\a b -> Encode.object [ ( %s, a ), ( %s, b ) ]) (Decode.field %s %s) (Decode.at [ %s ] %s))"
        (quoted first) (quoted second) (quoted first) (elm_decoder one) (quoted second)
        (elm_decoder other)
  | One_of (one, other) -> Printf.sprintf "(Decode.oneOf [ %s, %s ])" (elm_decoder one) (elm_decoder other)

let rec decoded shape json =
  let all decode items =
    List.fold_right
      (fun item rest -> Option.bind rest (fun rest -> Option.map (fun item -> item :: rest) (decode item)))
      items (Some [])
  in
  match (shape, json) with
  | A_bool, Truth _ | An_int, Whole _ | A_float, (Whole _ | Half _) | A_text, Text _ -> Some json
  | A_list item, Many items -> Option.map (fun items -> Many items) (all (decoded item) items)
  | A_nullable _, Null -> Some Null
  | A_nullable inside, _ -> decoded inside json
  | A_dict item, Object fields ->
      all (fun (key, value) -> Option.map (fun value -> (key, value)) (decoded item value)) fields
      |> Option.map (fun fields ->
             Object (List.sort (fun (one, _) (other, _) -> String.compare one other) fields))
  | A_pair ((first, one), (second, other)), Object fields ->
      let field key shape = Option.bind (List.assoc_opt key fields) (decoded shape) in
      Option.bind (field first one) (fun one ->
          Option.map (fun other -> Object [ (first, one); (second, other) ]) (field second other))
  | One_of (one, other), _ -> List.find_map (fun shape -> decoded shape json) [ one; other ]
  | (A_bool | An_int | A_float | A_text | A_list _ | A_dict _ | A_pair _), _ -> None

let gen_json_question : Dartea_test_library_laws.question Gen.t =
  let gen_step = Gen.oneof_list [ 0; 0; 1; 2; 4 ] in
  Gen.oneof
    [
      Gen.map2
        (fun json step : Dartea_test_library_laws.question ->
          {
            asked = Printf.sprintf "Encode.encode %d %s" step (elm_encoded json);
            answer = written ~step ~indent:0 json;
          })
        (Gen.bind (gen_shape 3) gen_json) gen_step;
      Gen.bind (Gen.pair (gen_shape 2) (gen_shape 2)) (fun (shape, stranger) ->
          Gen.map2
            (fun json step : Dartea_test_library_laws.question ->
              {
                asked =
                  Printf.sprintf
                    "Decode.decodeString %s %s |> Result.map (Encode.encode 0) |> Result.withDefault \"refused\""
                    (elm_decoder shape)
                    (quoted (written ~step ~indent:0 json));
                answer =
                  Option.fold ~none:"refused" ~some:(written ~step:0 ~indent:0) (decoded shape json);
              })
            (Gen.oneof_weighted [ (3, gen_json shape); (1, gen_json stranger) ])
            gen_step);
    ]

type segment = Fixed of string | A_number | A_word

let gen_route_question =
  let gen_step = Gen.oneof_list [ "a"; "b"; "7"; "-3"; "7a"; "07" ] in
  let gen_segment =
    Gen.oneof_weighted
      [ (3, Gen.map (fun word -> Fixed word) gen_step); (1, Gen.return A_number); (1, Gen.return A_word) ]
  in
  let whole text =
    let digits =
      if String.starts_with ~prefix:"-" text then String.sub text 1 (String.length text - 1) else text
    in
    if digits <> "" && String.for_all (fun letter -> letter >= '0' && letter <= '9') digits then
      int_of_string_opt text
    else None
  in
  let rec reads route steps =
    match (route, steps) with
    | [], [] -> Some []
    | Fixed word :: route, step :: steps when String.equal word step -> reads route steps
    | A_word :: route, step :: steps -> Option.map (List.cons step) (reads route steps)
    | A_number :: route, step :: steps ->
        Option.bind (whole step) (fun number ->
            Option.map (List.cons (string_of_int number)) (reads route steps))
    | (Fixed _ | A_word | A_number) :: _, _ | [], _ :: _ -> None
  in
  let elm_route index route =
    let taken =
      List.filter_map
        (fun (at, segment) ->
          match segment with
          | Fixed _ -> None
          | A_number -> Some (Printf.sprintf "taken%d" at, Printf.sprintf "String.fromInt taken%d" at)
          | A_word -> Some (Printf.sprintf "taken%d" at, Printf.sprintf "taken%d" at))
        (List.mapi (fun at segment -> (at, segment)) route)
    in
    Printf.sprintf
      "Parser.map (\\%s -> String.join \",\" [ %s ]) (%s <?> Query.string \"q\" <?> Query.int \"n\")"
      (String.concat " " (List.map fst taken @ [ "q"; "n" ]))
      (String.concat ", "
         ((Printf.sprintf "\"%d\"" index :: List.map snd taken)
         @ [ "Maybe.withDefault \"-\" q"; "Maybe.withDefault \"-\" (Maybe.map String.fromInt n)" ]))
      (match route with
      | [] -> "Parser.top"
      | route ->
          String.concat " </> "
            (List.map
               (function
                 | Fixed word -> Printf.sprintf "Parser.s \"%s\"" word
                 | A_number -> "Parser.int"
                 | A_word -> "Parser.string")
               route))
  in
  let gen_parameter =
    Gen.pair (Gen.oneof_list [ "q"; "n"; "other" ]) (Gen.oneof [ gen_word; gen_step ])
  in
  Gen.map3
    (fun routes steps parameters : Dartea_test_library_laws.question ->
      let single name =
        match List.filter (fun (key, _) -> String.equal key name) parameters with
        | [ (_, value) ] -> Some value
        | [] | _ :: _ :: _ -> None
      in
      let answers =
        List.mapi (fun index route -> (index, reads route steps)) routes
        |> List.find_map (fun (index, read) ->
               Option.map
                 (fun taken ->
                   String.concat ","
                     ((string_of_int index :: taken)
                     @ [
                         Option.value ~default:"-" (single "q");
                         Option.fold ~none:"-" ~some:string_of_int (Option.bind (single "n") whole);
                       ]))
                 read)
      in
      {
        asked =
          Printf.sprintf
            "Url.fromString (Builder.crossOrigin \"http://host\" [ %s ] [ %s ]) |> Maybe.andThen (Parser.parse (Parser.oneOf [ %s ])) |> Maybe.withDefault \"lost\""
            (String.concat ", " (List.map quoted steps))
            (String.concat ", "
               (List.map
                  (fun (key, value) -> Printf.sprintf "Builder.string %s %s" (quoted key) (quoted value))
                  parameters))
            (String.concat ", " (List.mapi elm_route routes));
        answer = Option.value ~default:"lost" answers;
      })
    (Gen.list_size (Gen.int_range 1 6) (Gen.list_size (Gen.int_range 0 3) gen_segment))
    (Gen.list_size (Gen.int_range 0 3) gen_step)
    (Gen.list_size (Gen.int_range 0 3) gen_parameter)

type endian = Big | Little

type item =
  | Byte of int
  | Signed_byte of int
  | Short of endian * int
  | Signed_short of endian * int
  | Long of endian * int
  | Signed_long of endian * int
  | Double of endian * int
  | Letters of string

let gen_item =
  let gen_endian = Gen.oneof_list [ Big; Little ] in
  let sized make low high = Gen.map2 make gen_endian (Gen.int_range low high) in
  Gen.oneof
    [
      Gen.map (fun number -> Byte number) (Gen.int_range 0 255);
      Gen.map (fun number -> Signed_byte number) (Gen.int_range (-128) 127);
      sized (fun endian number -> Short (endian, number)) 0 0xffff;
      sized (fun endian number -> Signed_short (endian, number)) (-0x8000) 0x7fff;
      sized (fun endian number -> Long (endian, number)) 0 0xffffffff;
      sized (fun endian number -> Signed_long (endian, number)) (-0x80000000) 0x7fffffff;
      sized (fun endian number -> Double (endian, number)) (-100000) 100000;
      Gen.map (fun word -> Letters word) gen_word;
    ]

let gen_bytes_question =
  let named endian = match endian with Big -> "Bytes.BE" | Little -> "Bytes.LE" in
  let coder ~encoder ~decoder ~show = (encoder, Printf.sprintf "(Decode.map %s %s)" show decoder) in
  let elm item =
    let whole name endian number =
      coder
        ~encoder:(Printf.sprintf "Encode.%s %s (%d)" name (named endian) number)
        ~decoder:(Printf.sprintf "(Decode.%s %s)" name (named endian))
        ~show:"String.fromInt"
    in
    match item with
    | Byte number ->
        coder ~encoder:(Printf.sprintf "Encode.unsignedInt8 %d" number) ~decoder:"Decode.unsignedInt8"
          ~show:"String.fromInt"
    | Signed_byte number ->
        coder ~encoder:(Printf.sprintf "Encode.signedInt8 (%d)" number) ~decoder:"Decode.signedInt8"
          ~show:"String.fromInt"
    | Short (endian, number) -> whole "unsignedInt16" endian number
    | Signed_short (endian, number) -> whole "signedInt16" endian number
    | Long (endian, number) -> whole "unsignedInt32" endian number
    | Signed_long (endian, number) -> whole "signedInt32" endian number
    | Double (endian, number) ->
        coder
          ~encoder:(Printf.sprintf "Encode.float64 %s (%d / 4)" (named endian) number)
          ~decoder:(Printf.sprintf "(Decode.float64 %s)" (named endian))
          ~show:"(\\n -> String.fromFloat (n * 4))"
    | Letters word ->
        coder ~encoder:(Printf.sprintf "Encode.string %s" (quoted word))
          ~decoder:(Printf.sprintf "(Decode.string %d)" (String.length word))
          ~show:"identity"
  in
  let written buffer item =
    match item with
    | Byte number -> Buffer.add_uint8 buffer number
    | Signed_byte number -> Buffer.add_int8 buffer number
    | Short (Big, number) -> Buffer.add_uint16_be buffer number
    | Short (Little, number) -> Buffer.add_uint16_le buffer number
    | Signed_short (Big, number) -> Buffer.add_int16_be buffer number
    | Signed_short (Little, number) -> Buffer.add_int16_le buffer number
    | Long (Big, number) | Signed_long (Big, number) -> Buffer.add_int32_be buffer (Int32.of_int number)
    | Long (Little, number) | Signed_long (Little, number) ->
        Buffer.add_int32_le buffer (Int32.of_int number)
    | Double (Big, number) -> Buffer.add_int64_be buffer (Int64.bits_of_float (Float.of_int number /. 4.))
    | Double (Little, number) ->
        Buffer.add_int64_le buffer (Int64.bits_of_float (Float.of_int number /. 4.))
    | Letters word -> Buffer.add_string buffer word
  in
  let shown item =
    match item with
    | Byte number | Signed_byte number
    | Short (_, number) | Signed_short (_, number)
    | Long (_, number) | Signed_long (_, number)
    | Double (_, number) ->
        string_of_int number
    | Letters word -> word
  in
  Gen.map
    (fun items : Dartea_test_library_laws.question ->
      let encoders = List.map (fun item -> fst (elm item)) items in
      let bytes = Printf.sprintf "(Encode.encode (Encode.sequence [ %s ]))" (String.concat ", " encoders) in
      let buffer = Buffer.create 64 in
      List.iter (written buffer) items;
      let raw = List.map Char.code (List.of_seq (String.to_seq (Buffer.contents buffer))) in
      {
        asked =
          Printf.sprintf
            "Maybe.withDefault \"lost\" (Decode.decode %s %s) ++ \"#\" ++ Maybe.withDefault \"lost\" (Decode.decode (Decode.loop ( Bytes.width %s, [] ) (\\( left, seen ) -> if left <= 0 then Decode.succeed (Decode.Done (shownInts (List.reverse seen))) else Decode.map (\\n -> Decode.Loop ( left - 1, n :: seen )) Decode.unsignedInt8)) %s)"
            (List.fold_right
               (fun item rest ->
                 Printf.sprintf "(Decode.map2 (\\a b -> a ++ \"|\" ++ b) %s %s)" (snd (elm item)) rest)
               items "(Decode.succeed \"\")")
            bytes bytes bytes;
        answer =
          String.concat "" (List.map (fun item -> shown item ^ "|") items)
          ^ "#"
          ^ Dartea_test_library_laws.shown_ints raw;
      })
    (Gen.list_size (Gen.int_range 0 6) gen_item)

let gen_bitwise_question =
  let gen_number =
    Gen.oneof [ Gen.int_range (-20) 20; Gen.int_range (-0x80000000) 0x7fffffff ]
  in
  let word number = Int32.to_int (Int32.of_int number) in
  Gen.map3
    (fun (name, meaning) one other : Dartea_test_library_laws.question ->
      {
        asked = Printf.sprintf "String.fromInt (%s (%d) (%d))" name one other;
        answer = string_of_int (meaning one other);
      })
    (Gen.oneof_list
       [
         ("Bitwise.and", fun one other -> word (one land other));
         ("Bitwise.or", fun one other -> word (one lor other));
         ("Bitwise.xor", fun one other -> word (one lxor other));
         ("Bitwise.shiftLeftBy", fun by number -> word (number lsl (by land 31)));
         ("Bitwise.shiftRightBy", fun by number -> word number asr (by land 31));
         ("Bitwise.shiftRightZfBy", fun by number -> (number land 0xffffffff) lsr (by land 31));
         ("(Bitwise.complement >> (+))", fun one other -> word (lnot one) + other);
       ])
    gen_number gen_number

let gen_url_question =
  let kept letter =
    match letter with
    | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '!' | '~' | '*' | '\'' | '(' | ')' -> true
    | _ -> false
  in
  let percent word =
    String.concat ""
      (List.map
         (fun letter ->
           if kept letter then String.make 1 letter else Printf.sprintf "%%%02X" (Char.code letter))
         (List.of_seq (String.to_seq word)))
  in
  let gen_piece = Gen.string_size ~gen:(Gen.oneof_list [ 'a'; 'b'; '7'; '-'; '.' ]) (Gen.int_range 1 4) in
  let gen_option = Gen.option gen_piece in
  Gen.oneof
    [
      Gen.map
        (fun word : Dartea_test_library_laws.question ->
          {
            asked =
              Printf.sprintf
                "(\\p -> p ++ \"|\" ++ Maybe.withDefault \"lost\" (Url.percentDecode p)) (Url.percentEncode %s)"
                (quoted word);
            answer = percent word ^ "|" ^ word;
          })
        gen_word;
      Gen.map3
        (fun (protocol, host) (port, path) (query, fragment) : Dartea_test_library_laws.question ->
          let optional prefix = Option.fold ~none:"" ~some:(( ^ ) prefix) in
          let url =
            protocol ^ "://" ^ host
            ^ Option.fold ~none:"" ~some:(Printf.sprintf ":%d") port
            ^ String.concat "" (List.map (( ^ ) "/") path)
            ^ optional "?" query ^ optional "#" fragment
          in
          {
            asked =
              Printf.sprintf
                "Url.fromString %s |> Maybe.map (\\u -> String.join \"|\" [ Url.toString u, u.host, Maybe.withDefault \"-\" (Maybe.map String.fromInt u.port_), u.path, Maybe.withDefault \"-\" u.query, Maybe.withDefault \"-\" u.fragment ]) |> Maybe.withDefault \"lost\""
                (quoted url);
            answer =
              String.concat "|"
                [
                  (if path = [] then
                     protocol ^ "://" ^ host
                     ^ Option.fold ~none:"" ~some:(Printf.sprintf ":%d") port
                     ^ "/" ^ optional "?" query ^ optional "#" fragment
                   else url);
                  host;
                  Option.fold ~none:"-" ~some:string_of_int port;
                  (if path = [] then "/" else String.concat "" (List.map (( ^ ) "/") path));
                  Option.value ~default:"-" query;
                  Option.value ~default:"-" fragment;
                ];
          })
        (Gen.pair (Gen.oneof_list [ "http"; "https" ]) gen_piece)
        (Gen.pair (Gen.option (Gen.int_range 1 65535)) (Gen.list_size (Gen.int_range 0 3) gen_piece))
        (Gen.pair gen_option gen_option);
    ]

let gen_regex_question =
  let gen_subject = Gen.string_size ~gen:(Gen.oneof_list [ 'a'; 'b'; 'c'; '-' ]) (Gen.int_range 0 14) in
  let runs subject =
    let rec go at =
      if at >= String.length subject then []
      else if subject.[at] = 'a' || subject.[at] = 'b' then begin
        let stop = ref at in
        while !stop < String.length subject && (subject.[!stop] = 'a' || subject.[!stop] = 'b') do
          incr stop
        done;
        (at, String.sub subject at (!stop - at)) :: go !stop
      end
      else go (at + 1)
    in
    go 0
  in
  let firsts most runs =
    Option.fold ~none:runs ~some:(fun most -> List.filteri (fun at _ -> at < most) runs) most
  in
  let pieces ~between subject runs =
    let last, built =
      List.fold_left
        (fun (from, built) (at, run) ->
          (at + String.length run, built @ [ String.sub subject from (at - from); between at run ]))
        (0, []) runs
    in
    built @ [ String.sub subject last (String.length subject - last) ]
  in
  let regex = "(Maybe.withDefault Regex.never (Regex.fromString \"[ab]+\"))" in
  let limited name most =
    Option.fold ~none:(Printf.sprintf "Regex.%s %s" name regex)
      ~some:(fun most -> Printf.sprintf "Regex.%sAtMost %d %s" name most regex)
      most
  in
  Gen.map3
    (fun ask most subject : Dartea_test_library_laws.question ->
      let found = firsts most (runs subject) in
      match ask with
      | `Find ->
          {
            asked =
              Printf.sprintf
                "%s \"%s\" |> List.map (\\m -> String.fromInt m.index ++ m.match ++ String.fromInt m.number) |> String.join \",\""
                (limited "find" most) subject;
            answer =
              String.concat ","
                (List.mapi (fun number (at, run) -> Printf.sprintf "%d%s%d" at run (number + 1)) found);
          }
      | `Replace ->
          {
            asked =
              Printf.sprintf "%s (\\m -> \"<\" ++ String.reverse m.match ++ \">\") \"%s\""
                (limited "replace" most) subject;
            answer =
              String.concat ""
                (pieces subject found ~between:(fun _ run ->
                     let size = String.length run in
                     "<" ^ String.init size (fun at -> run.[size - 1 - at]) ^ ">"));
          }
      | `Split ->
          {
            asked = Printf.sprintf "%s \"%s\" |> String.join \"|\"" (limited "split" most) subject;
            answer = String.concat "" (pieces subject found ~between:(fun _ _ -> "|"));
          })
    (Gen.oneof_list [ `Find; `Replace; `Split ])
    (Gen.option (Gen.int_range 0 3))
    gen_subject

let suite =
  QCheck_ounit.to_ounit2_test_list
    [
      Dartea_test_library_laws.law
        ~imports:[ "Dict"; "Json.Decode as Decode"; "Json.Encode as Encode" ]
        "Json" gen_json_question;
      Dartea_test_library_laws.law
        ~imports:[ "Bytes"; "Bytes.Decode as Decode"; "Bytes.Encode as Encode" ]
        "Bytes" gen_bytes_question;
      Dartea_test_library_laws.law ~imports:[ "Bitwise" ] "Bitwise" gen_bitwise_question;
      Dartea_test_library_laws.law ~imports:[ "Url" ] "Url" gen_url_question;
      Dartea_test_library_laws.law
        ~imports:
          [
            "Url"; "Url.Builder as Builder"; "Url.Parser as Parser exposing ((</>), (<?>))";
            "Url.Parser.Query as Query";
          ]
        "A route" gen_route_question;
      Dartea_test_library_laws.law ~imports:[ "Regex" ] "Regex" gen_regex_question;
    ]
