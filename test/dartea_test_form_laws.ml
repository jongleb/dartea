open QCheck2
open Dartea_test_corpus_laws

let words = String.concat " "
let lines = String.concat "\n"
let gen_words count gen = Gen.map words (Gen.list_size count gen)
let gen_commas count gen = Gen.map (String.concat ", ") (Gen.list_size count gen)

let exposed_upstream =
  lazy
    (Sys.readdir "upstream" |> Array.to_list |> List.sort String.compare
    |> List.filter_map (fun file ->
           let name = Filename.remove_extension file in
           if
             List.exists
               (fun package -> String.starts_with ~prefix:package name)
               [ "Elm."; "Math."; "WebGL"; "File"; "Bytes"; "Regex"; "Parser"; "Random"; "Svg"; "Http"; "Time"; "Process"; "Platform"; "Html.Split"; "Url.Parser.Internal" ]
           then None
           else
             Some
               ( name,
                 Sample.read (Filename.concat "upstream" file)
                 |> String.split_on_char '\n'
                 |> List.filter (fun item -> not (String.equal item "")) )))

let gen_import =
  Gen.delay (fun () ->
      let modules = Lazy.force exposed_upstream in
      let gen_item own =
        let bare item = List.hd (String.split_on_char '(' item) in
        let types = List.filter (fun item -> Char.uppercase_ascii item.[0] = item.[0] && item.[0] <> '(') own in
        let gen_type =
          if List.is_empty types then Gen.oneof_list own
          else Gen.map2 (fun item suffix -> bare item ^ suffix) (Gen.oneof_list types) (Gen.oneof_list [ ""; "(..)" ])
        in
        Gen.oneof_weighted
          [
            (6, Gen.oneof_list own);
            (5, gen_type);
            (1, Gen.oneof_list [ "True"; "Just"; "Int"; "List"; "List(..)"; "String"; "Char(..)"; "(::)"; "(++)"; "(|>)"; "(+)"; "nope"; "map" ]);
          ]
      in
      Gen.bind (Gen.oneof_list modules) (fun (name, own) ->
          let gen_exposing =
            Gen.oneof_weighted
              [
                (1, Gen.return "");
                (1, Gen.return " exposing (..)");
                (6, Gen.map (Printf.sprintf " exposing (%s)") (gen_commas (Gen.int_range 1 2) (gen_item own)));
              ]
          in
          Gen.map3
            (fun alias exposing used -> (Printf.sprintf "import %s%s%s" name alias exposing, (name, used)))
            (Gen.oneof_weighted [ (4, Gen.return ""); (1, Gen.return " as D"); (1, Gen.return " as List") ])
            gen_exposing (Gen.oneof_list own)))

let gen_imports =
  let gen_use (name, item) =
    let plain = String.starts_with ~prefix:"(" item || Char.uppercase_ascii item.[0] = item.[0] in
    if plain then Gen.return "1"
    else
      Gen.map
        (fun qualifier -> qualifier ^ item)
        (Gen.oneof_list [ name ^ "."; "D."; "List."; ""; "" ])
  in
  Gen.bind (Gen.list_size (Gen.int_range 1 2) gen_import) (fun imports ->
      Gen.map
        (fun uses ->
          Printf.sprintf "module M exposing (..)\n\n%s\n\n%s\n" (lines (List.map fst imports))
            (lines (List.mapi (fun at use -> Printf.sprintf "x%d =\n    %s\n" at use) uses)))
        (Gen.flatten_list (List.map (fun (_, used) -> gen_use used) imports)))

let gen_type =
  Gen.sized_size (Gen.int_range 0 3)
    (Gen.fix (fun self size ->
         let leaf =
           Gen.oneof_weighted
             [
               (5, Gen.oneof_list [ "Int"; "String"; "()"; "Bool"; "Float" ]);
               (3, Gen.oneof_list [ "a"; "b"; "msg" ]);
               (2, Gen.oneof_list [ "A"; "B"; "C"; "Char"; "Basics.Int"; "List"; "Value" ]);
             ]
         in
         if size = 0 then leaf
         else
           let inner = self (size - 1) in
           let applied = Gen.oneof_list [ "List"; "Maybe"; "A"; "B"; "C"; "Result ()"; "Cmd"; "Sub"; "Int" ] in
           Gen.oneof_weighted
             [
               (3, leaf);
               (3, Gen.map2 (Printf.sprintf "(%s %s)") applied inner);
               (1, Gen.map (Printf.sprintf "( %s )") (gen_commas (Gen.int_range 2 4) inner));
               (1, Gen.map2 (Printf.sprintf "(%s -> %s)") inner inner);
               ( 2,
                 Gen.map2
                   (Printf.sprintf "{ %s%s }")
                   (Gen.oneof_weighted [ (5, Gen.return ""); (1, Gen.return "a | ") ])
                   (gen_commas (Gen.int_range 1 2)
                      (Gen.map2 (Printf.sprintf "%s : %s") (Gen.oneof_list [ "x"; "y"; "z" ]) inner)) );
             ]))

let gen_types =
  let gen_parameters = gen_words (Gen.int_range 0 2) (Gen.oneof_list [ "a"; "b"; "a"; "c" ]) in
  let gen_name = Gen.oneof_list [ "A"; "B"; "C"; "D"; "Int"; "Unit"; "Maybe" ] in
  let gen_declaration =
    Gen.oneof
      [
        Gen.map3 (Printf.sprintf "type alias %s %s =\n    %s\n") gen_name gen_parameters gen_type;
        Gen.map3
          (Printf.sprintf "type %s %s\n    = %s\n")
          gen_name gen_parameters
          (Gen.map (String.concat "\n    | ")
             (Gen.list_size (Gen.int_range 1 2)
                (Gen.map2 (Printf.sprintf "%s %s")
                   (Gen.oneof_list [ "A"; "B"; "K"; "L"; "N"; "Just"; "Unit"; "True" ])
                   (gen_words (Gen.int_range 0 2) gen_type))));
        Gen.map (Printf.sprintf "held : %s -> ()\nheld _ =\n    ()\n") gen_type;
      ]
  in
  Gen.map2
    (fun exposing declarations -> Printf.sprintf "module M exposing (%s)\n\n%s\n\nkept =\n    1\n" exposing (lines declarations))
    (Gen.oneof_weighted
       [ (4, Gen.return ".."); (2, gen_commas (Gen.int_range 1 2) (Gen.oneof_list [ "kept"; "A"; "A(..)"; "B(..)"; "held"; "Int" ])) ])
    (Gen.list_size (Gen.int_range 1 3) gen_declaration)

let gen_port =
  Gen.map3
    (fun heading typ shape ->
      let body =
        match shape with
        | `Out -> Printf.sprintf "port out : %s -> Cmd msg" typ
        | `Into -> Printf.sprintf "port into : (%s -> msg) -> Sub msg" typ
        | `Any -> Printf.sprintf "port any : %s" typ
        | `Loud -> Printf.sprintf "port loud : %s -> Cmd Int" typ
        | `Missing -> "kept =\n    1"
      in
      Printf.sprintf "%s M exposing (..)\n\nimport Json.Encode exposing (Value)\n\n\ntype alias A =\n    { x : Int }\n\n\ntype B a\n    = B a\n\n\ntype alias C a =\n    List a\n\n\n%s\n" heading body)
    (Gen.oneof_weighted [ (9, Gen.return "port module"); (1, Gen.return "module") ])
    gen_type
    (Gen.oneof_weighted [ (4, Gen.return `Out); (4, Gen.return `Into); (1, Gen.return `Any); (1, Gen.return `Loud); (1, Gen.return `Missing) ])

let gen_main =
  let gen_plain =
    Gen.oneof_list
      [
        "1"; "\"a\""; "()"; "[]"; "Nothing"; "\\_ -> 1"; "Html.text"; "Cmd.none"; "{ x = 1 }"; "( 1, 2 )";
        "Html.text \"\""; "Svg.text \"\""; "Html.map negate (Html.text \"\")"; "( Html.text \"\", 1 )"; "[ Html.text \"\" ]";
        "Browser.sandbox"; "Browser.sandbox { init = 1, update = \\_ m -> m, view = \\_ -> Html.text \"\" }";
      ]
  in
  let started flags =
    Printf.sprintf
      "started\n\n\nused : (%s) -> Int\nused _ =\n    1\n\n\nstarted =\n    Browser.element { init = \\f -> ( used f, Cmd.none ), update = \\_ m -> ( m, Cmd.none ), subscriptions = \\_ -> Sub.none, view = \\_ -> Html.text \"\" }"
      flags
  in
  Gen.map3
    (fun annotation name body ->
      Printf.sprintf
        "module M exposing (..)\n\nimport Browser\nimport Html exposing (Html)\nimport Json.Encode exposing (Value)\nimport Svg\n\n\ntype alias A =\n    { x : Int }\n\n\ntype B a\n    = B a\n\n\ntype alias C a =\n    List a\n\n\n%s%s =\n    %s\n"
        (Option.fold ~none:"" ~some:(Printf.sprintf "%s : %s\n" name) annotation)
        name body)
    (Gen.oneof_weighted
       [
         (8, Gen.return None);
         (1, Gen.map Option.some (Gen.oneof_list [ "Html msg"; "Html Int"; "Program () Int Int"; "Int"; "a" ]));
         (1, Gen.map (fun flags -> Some (Printf.sprintf "Program (%s) Int msg" flags)) gen_type);
       ])
    (Gen.oneof_weighted [ (9, Gen.return "main"); (1, Gen.return "other") ])
    (Gen.oneof_weighted [ (1, gen_plain); (3, Gen.map started gen_type) ])

let gen_expression =
  let gen_name = Gen.oneof_weighted [ (12, Gen.oneof_list [ "a"; "b"; "c" ]); (1, Gen.oneof_list [ "d"; "e"; "f" ]) ] in
  let gen_pattern =
    Gen.sized_size (Gen.int_range 0 2)
      (Gen.fix (fun self size ->
           let leaf =
             Gen.oneof_weighted
               [ (5, gen_name); (2, Gen.return "_"); (1, Gen.oneof_list [ "1"; "\"s\""; "()"; "[]"; "Nothing"; "'c'"; "True" ]) ]
           in
           if size = 0 then leaf
           else
             let inner = self (size - 1) in
             Gen.oneof
               [
                 leaf;
                 Gen.map2 (Printf.sprintf "( %s, %s )") inner inner;
                 Gen.map (Printf.sprintf "(Just %s)") inner;
                 Gen.map2 (Printf.sprintf "(%s :: %s)") inner inner;
                 Gen.map2 (Printf.sprintf "{ %s, %s }") gen_name gen_name;
                 Gen.map2 (Printf.sprintf "(%s as %s)") inner gen_name;
               ]))
  in
  let gen =
    Gen.fix (fun self (size, indent) ->
        let leaf =
          Gen.oneof_weighted
            [
              (6, gen_name);
              (3, Gen.oneof_list [ "1"; "2.5"; "\"s\""; "()"; "[]"; "Nothing"; "True"; "'c'" ]);
              (2, Gen.oneof_list [ "Just"; "negate"; "not"; ".a"; "(+)"; "(::)"; "(++)"; "(==)"; "identity"; "List.map"; "Tuple.first"; "String.length" ]);
            ]
        in
        if size = 0 then leaf
        else
          let inner = self (size - 1, indent) in
          let deeper = self (size - 1, indent + 4) in
          let line = "\n" ^ String.make (indent + 4) ' ' in
          Gen.oneof_weighted
            [
              (2, leaf);
              (3, Gen.map2 (Printf.sprintf "(%s %s)") inner inner);
              (2, Gen.map2 (Printf.sprintf "(\\%s -> %s)") gen_pattern inner);
              ( 3,
                Gen.map3 (Printf.sprintf "(%s %s %s)") inner
                  (Gen.oneof_list [ "+"; "-"; "*"; "/"; "//"; "++"; "::"; "=="; "<"; "&&"; "|>"; "<|"; ">>" ])
                  inner );
              (1, Gen.map3 (Printf.sprintf "(if %s then %s else %s)") inner inner inner);
              (1, Gen.map (Printf.sprintf "[ %s ]") (gen_commas (Gen.int_range 1 2) inner));
              (1, Gen.map (Printf.sprintf "( %s )") (gen_commas (Gen.int_range 2 3) inner));
              ( 1,
                Gen.map (Printf.sprintf "{ %s }")
                  (gen_commas (Gen.int_range 1 2) (Gen.map2 (Printf.sprintf "%s = %s") gen_name inner)) );
              (1, Gen.map2 (Printf.sprintf "{ %s | a = %s }") gen_name inner);
              (1, Gen.map2 (Printf.sprintf "%s.%s") gen_name gen_name);
              ( 3,
                Gen.map2
                  (fun definitions body -> Printf.sprintf "(let%s%s\n%sin%s%s)" line (String.concat line definitions) (String.make (indent + 1) ' ') line body)
                  (Gen.list_size (Gen.int_range 1 3)
                     (Gen.map3 (Printf.sprintf "%s %s= %s")
                        (Gen.oneof_weighted [ (4, gen_name); (1, Gen.map2 (Printf.sprintf "( %s, %s )") gen_name gen_name) ])
                        (Gen.oneof_weighted [ (3, Gen.return ""); (1, Gen.map (fun pattern -> pattern ^ " ") gen_pattern) ])
                        deeper))
                  deeper );
              ( 2,
                Gen.map2
                  (fun subject arms -> Printf.sprintf "(case %s of%s%s)" subject line (String.concat line arms))
                  inner
                  (Gen.list_size (Gen.int_range 1 3) (Gen.map2 (Printf.sprintf "%s -> %s") gen_pattern deeper)) );
            ])
  in
  Gen.bind (Gen.int_range 1 2) (fun size -> gen (size, 4))

let gen_values =
  Gen.map3
    (Printf.sprintf "module M exposing (..)\n\n\nd a b c =\n    %s\n\n\ne %s =\n    %s\n")
    gen_expression
    (Gen.oneof_weighted [ (8, Gen.return "a b c"); (1, Gen.return "a a"); (1, Gen.return "") ])
    gen_expression

let gen_scopes =
  let names = [ "a"; "b"; "c"; "d"; "e"; "g"; "h"; "k" ] in
  let gen_name visible = Gen.oneof_weighted [ (12, Gen.oneof_list ("1" :: visible)); (1, Gen.oneof_list names) ] in
  let gen =
    Gen.fix (fun self (size, indent, visible) ->
        if size = 0 then gen_name visible
        else
          let line = "\n" ^ String.make indent ' ' in
          let unseen = List.filter (fun name -> not (List.mem name visible)) names in
          let gen_own =
            Gen.bind (Gen.oneof_weighted [ (12, Gen.return unseen); (1, Gen.return names) ]) (fun pool ->
                Gen.map2 List.take (Gen.int_range 1 3) (Gen.shuffle_list pool))
          in
          Gen.bind gen_own (fun own ->
              let inside = own @ visible in
              let gen_definition name =
                Gen.map2
                  (fun parameter value -> Printf.sprintf "%s%s =%s        %s" name parameter line value)
                  (Gen.oneof_weighted [ (2, Gen.return ""); (1, Gen.return " _") ])
                  (Gen.oneof_weighted
                     [ (2, Gen.return "1"); (3, gen_name inside); (3, self (size - 1, indent + 8, inside)) ])
              in
              Gen.map2
                (fun definitions body ->
                  let within = line ^ "    " in
                  Printf.sprintf "let%s%s%sin%s%s" within (String.concat within definitions) line line body)
                (Gen.flatten_list (List.map gen_definition own))
                (Gen.oneof_weighted [ (1, gen_name inside); (2, self (size - 1, indent, inside)) ])))
  in
  Gen.map (fun written -> "module M exposing (..)\n\n\nx =\n    " ^ written ^ "\n") (gen (2, 4, []))

let gen_cycles =
  let values = [ "a"; "b"; "c"; "d" ] and functions = [ "f"; "g" ] in
  let gen_at_once =
    Gen.map2
      (fun shape name -> shape name)
      (Gen.oneof_list
         [
           Printf.sprintf "always 1 %s";
           Printf.sprintf "let n = %s in 1";
           Printf.sprintf "let n = 1 in always n %s";
           Printf.sprintf "let ( n, _ ) = ( %s, 1 ) in 1";
           Printf.sprintf "let n = let k = %s in 1 in 1";
           Printf.sprintf "case %s of _ -> 1";
           Printf.sprintf "always 1 [ { n = ( 1, %s ) } ]";
           Printf.sprintf "%s |> always 1";
         ])
      (Gen.oneof_weighted [ (5, Gen.return "1"); (3, Gen.oneof_list values); (2, Gen.oneof_list functions) ])
  in
  let gen_later =
    Gen.map2
      (fun shape name -> shape name)
      (Gen.oneof_list [ Printf.sprintf "always 1 (\\_ -> %s)"; Printf.sprintf "let n _ = %s in 1" ])
      (Gen.oneof_list functions)
  in
  let define gen_body name = Gen.map (fun body -> Printf.sprintf "%s =\n    %s\n" name body) gen_body in
  let gen_function name =
    Gen.map (fun called -> Printf.sprintf "%s _ =\n    always 1 %s\n" name called) (Gen.oneof_list ("1" :: functions))
  in
  Gen.map2
    (fun written called -> lines ("module M exposing (..)\n\n" :: (written @ called)))
    (Gen.flatten_list (List.map (define (Gen.oneof_weighted [ (4, gen_at_once); (1, gen_later) ])) values))
    (Gen.flatten_list (List.map gen_function functions))

(** [Opens] is a piece whose column the next [Aligned] piece is written near. *)
type piece = Flows of string | Opens of string | Aligned of string

type gap = Space | Line of int | Remark of string

let gen_layout =
  let flow text = List.map (fun word -> Flows word) (String.split_on_char ' ' text) in
  let declarations =
    [
      flow "exposing ( .. )";
      flow "Dict exposing ( Dict , empty )";
      flow "T = K | L Int";
      flow "alias R = { n : Int }";
      flow ": Int -> Int";
      flow "n = let" @ [ Opens "k" ] @ flow "= n + 1" @ [ Aligned "m" ] @ flow "= k in m";
      flow "n = case n of" @ [ Opens "0" ] @ flow "-> 1" @ [ Aligned "_" ] @ flow "-> [ 2 , 3 ] |> List.length";
      flow "n = if n > 0 then f 1 else ( 2 )";
    ]
    |> List.combine [ "module M"; "import"; "type"; "type"; "f"; "f"; "g"; "h" ]
  in
  let gen_declaration (first, pieces) =
    let gen_gap piece =
      let gen_line = Gen.map (fun by -> Line by) (Gen.oneof_weighted [ (1, Gen.return 0); (8, Gen.int_range 1 12) ]) in
      let gen_remark = Gen.oneof_list [ " {-| r -} "; "\n{-| r -} "; "\n{-| r\n -}\n"; " {- r -} "; " -- r\n   " ] in
      match piece with
      | Flows _ | Opens _ -> Gen.oneof_weighted [ (90, Gen.return Space); (3, gen_line); (1, Gen.map (fun text -> Remark text) gen_remark) ]
      | Aligned _ -> Gen.map (fun by -> Line by) (Gen.oneof_weighted [ (12, Gen.return 0); (1, Gen.int_range (-3) 3) ])
    in
    let place (written, column, opened) (piece, gap) =
      let (Flows text | Opens text | Aligned text) = piece in
      let start, before =
        match (piece, gap) with
        | (Flows _ | Opens _ | Aligned _), Space -> (column + 1, " ")
        | (Flows _ | Opens _ | Aligned _), Remark text ->
            let from = Option.fold ~none:(-column) ~some:succ (String.rindex_opt text '\n') in
            (String.length text - from, text)
        | (Flows _ | Opens _), Line by -> (by, "\n" ^ String.make by ' ')
        | Aligned _, Line by -> (max 0 (opened + by), "\n" ^ String.make (max 0 (opened + by)) ' ')
      in
      ( written ^ before ^ text,
        start + String.length text,
        match piece with Opens _ -> start | Flows _ | Aligned _ -> opened )
    in
    Gen.map
      (fun gaps ->
        let written, _, _ = List.fold_left place (first, String.length first, 0) (List.combine pieces gaps) in
        written)
      (Gen.flatten_list (List.map gen_gap pieces))
  in
  let gen_apart =
    Gen.oneof_weighted
      [ (20, Gen.return []); (2, Gen.return [ "{-| r -}" ]); (1, Gen.oneof_list [ [ "{-| r -}"; "{-| r -}" ]; [ " {-| r -}" ]; [ "{- r -}" ] ]) ]
  in
  let gen_documented declaration = Gen.map2 (fun apart written -> lines (apart @ [ written ])) gen_apart (gen_declaration declaration) in
  Gen.map2 (fun written rest -> lines (written @ rest)) (Gen.flatten_list (List.map gen_documented declarations)) gen_apart

let laws ~elm =
  let count = Sample.setting "DARTEA_FORM_LAWS" ~default:2 in
  let by_elm = by_elm ~elm in
  let law name gen =
    Test.make ~name ~count
      ~print:(String.concat "\n----\n")
      (Gen.no_shrink (Gen.list_size (Gen.return 60) gen))
      (fun texts -> agree ~by_elm (List.map (fun text -> (text, text)) texts))
  in
  [
    law "imports of the library are refused exactly when Elm refuses them" gen_imports;
    law "type declarations are refused exactly when Elm refuses them" gen_types;
    law "ports are refused exactly when Elm refuses them" gen_port;
    law "a main is refused exactly when Elm refuses it" gen_main;
    law "expressions are refused exactly when Elm refuses them" gen_values;
    law "names of a let are seen exactly where Elm sees them" gen_scopes;
    law "values that need themselves are refused exactly when Elm refuses them" gen_cycles;
    law "line breaks are refused exactly when Elm refuses them" gen_layout;
  ]

let suite =
  Option.fold ~none:[] ~some:(fun elm -> laws ~elm) (Sys.getenv_opt "DARTEA_ELM")
  |> Sample.seeded
