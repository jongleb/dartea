open QCheck2
module T = Typed.Type

(** A value as JavaScript writes it, with the ways to spoil it that its type must notice. *)
type sample = { typ : T.t; written : string; spoilt : string list }

let known name arguments = T.TCustom (Primitives.Known_type.name_of name, arguments)

let array items = "[" ^ String.concat "," items ^ "]"

let gen_sample =
  let scalar typ written spoilt = { typ; written; spoilt } in
  let gen_scalar =
    Gen.oneof
      [
        Gen.map (fun n -> scalar T.TInt (string_of_int n) [ "1.5"; "\"1\""; "null" ]) Gen.int_small;
        Gen.map (fun n -> scalar T.TFloat (Printf.sprintf "%d.5" n) [ "\"1\""; "true" ]) Gen.nat_small;
        Gen.map (fun truth -> scalar T.TBool (string_of_bool truth) [ "0"; "null" ]) Gen.bool;
        Gen.map (fun text -> scalar T.TStr (Printf.sprintf "%S" text) [ "1"; "[]" ]) (Gen.string_size ~gen:Gen.printable (Gen.int_range 0 4));
        Gen.return (scalar T.TUnit "null" []);
        Gen.map (fun n -> scalar (known Value []) (Printf.sprintf "{any:[%d]}" n) []) Gen.nat_small;
      ]
  in
  let respelt sample written = { sample with written = written sample.written; spoilt = List.map written sample.spoilt } in
  let gather parts ~typ ~written ~spoilt =
    let texts = List.map (fun part -> part.written) parts in
    let spoilt_inside =
      List.concat
        (List.mapi
           (fun at part ->
             List.map (fun bad -> written (List.mapi (fun other text -> if other = at then bad else text) texts)) part.spoilt)
           parts)
    in
    { typ = typ (List.map (fun part -> part.typ) parts); written = written texts; spoilt = spoilt @ spoilt_inside }
  in
  let repeated name part length =
    let items text = array (List.init length (fun at -> if at = length - 1 then text else part.written)) in
    let typ = known name [ part.typ ] in
    if length = 0 then { typ; written = "[]"; spoilt = [ "{}" ] }
    else
      let inside = respelt part items in
      { inside with typ; spoilt = "{}" :: "null" :: inside.spoilt }
  in
  Gen.sized_size (Gen.int_range 0 3)
    (Gen.fix (fun self size ->
         if size = 0 then gen_scalar
         else
           let inner = self (size - 1) in
           let gen_length = Gen.oneof_weighted [ (6, Gen.int_range 0 4); (1, Gen.oneof_list [ 31; 32; 33; 1023; 1024; 1056; 1057 ]) ] in
           Gen.oneof
             [
               gen_scalar;
               Gen.map2 (repeated Primitives.Known_type.List) inner gen_length;
               Gen.map2 (repeated Primitives.Known_type.Array) inner gen_length;
               Gen.map
                 (fun part ->
                   {
                     part with
                     typ = known Maybe [ part.typ ];
                     spoilt = List.filter (fun bad -> not (String.equal bad "null")) part.spoilt;
                   })
                 gen_scalar;
               Gen.map (fun part -> { typ = known Maybe [ part.typ ]; written = "null"; spoilt = [] }) inner;
               Gen.map
                 (fun parts -> gather parts ~typ:(fun types -> T.TTup types) ~written:array ~spoilt:[ "[]"; "{}" ])
                 (Gen.list_size (Gen.int_range 2 3) inner);
               Gen.map
                 (fun parts ->
                   let label at = String.make 1 (Char.chr (Char.code 'a' + at)) in
                   gather parts
                     ~typ:(fun types ->
                       T.TRecord (T.Row.typ { fields = List.mapi (fun at typ -> (label at, typ)) types; tail = T.TRowEmpty }))
                     ~written:(fun texts ->
                       "{" ^ String.concat "," (List.mapi (fun at text -> label at ^ ":" ^ text) texts) ^ "}")
                     ~spoilt:("[]" :: (if List.is_empty parts then [] else [ "{}" ])))
                 (Gen.list_size (Gen.int_range 0 3) inner);
             ]))

let law =
  Test.make ~name:"a value of any type that may cross a port comes back as it went, and a spoilt one is refused"
    ~count:4
    ~print:(fun samples -> String.concat "\n" (List.map (fun { typ; written; _ } -> T.show typ ^ "\n" ^ written) samples))
    (Gen.list_size (Gen.return 250) gen_sample)
    (fun samples ->
      let coded { typ; written; spoilt } =
        match Primitives.Carried.of_type typ with
        | Error refusal -> Test.fail_reportf "%s does not cross" (Primitives.Carried.show_refusal refusal)
        | Ok carried ->
            let decode = Codegen_js.Flags.decoder carried in
            let encode = Codegen_js.Flags.encoded (Codegen_js.Flags.encoder carried) (Codegen_js.Ast.Identifier "held") in
            Printf.sprintf "check(%s, (held) => (%s), %s, %s);\n"
              (Codegen_js.To_string.expr_to_string decode)
              (Codegen_js.To_string.expr_to_string encode)
              written (array spoilt)
      in
      let folder = Sample.folder () in
      Sample.written ~folder ~path:"law.mjs"
        (Codegen_js.Runtime.engine_source
        ^ {|
import { deepStrictEqual, throws } from "node:assert";
const check = (decode, encode, value, spoilt) => {
  deepStrictEqual(encode(decode(value, "flags")), value);
  for (const bad of spoilt) throws(() => decode(bad, "flags"), JSON.stringify(bad));
};
|}
        ^ String.concat "" (List.map coded samples));
      match Dartea_test_elm_laws.output (Printf.sprintf "node %s 2>&1" (Filename.quote (Filename.concat folder "law.mjs"))) with
      | Ok _ -> true
      | Error report -> Test.fail_reportf "%s" report)

let array_law =
  Test.make ~name:"an array that comes in is built as Array.fromList builds it" ~count:1
    (Gen.list_size (Gen.return 40) (Gen.int_range 0 2300))
    (fun sizes ->
      let compiled =
        Node_runner.output_of
          (Dartea.Compiler.compile_modules ~entry:None
             (Project.Sources.of_list
                [ Node_runner.source "Main.elm" "module Main exposing (..)\n\nimport Array\n\n\nbuilt size =\n    Array.fromList (List.range 1 size)\n" ]))
      in
      let decode = Codegen_js.To_string.expr_to_string (Codegen_js.Flags.decoder (Array Int)) in
      let expr =
        Printf.sprintf
          "(() => {%s; const decode = %s; return %s.filter((size) => JSON.stringify(decode(Array.from({ length: size }, (_, at) => at + 1), \"flags\")) !== JSON.stringify(Main.built(size))); })()"
          Codegen_js.Runtime.engine_source decode
          (array (List.map string_of_int sizes))
      in
      match Node_runner.evaluate ~compiled ~expr with
      | "[]" -> true
      | told -> Test.fail_reportf "%s" told)

let direction_law =
  let gen =
    Gen.triple Gen.bool Gen.bool (Gen.oneof_list [ "Int"; "List String"; "Maybe Int"; "( Int, Bool )"; "{ x : Int }" ])
  in
  Test.make ~name:"a port goes the way its type says, under whatever alias it is written" ~count:20
    ~print:(fun (incoming, hidden, carried) -> Printf.sprintf "incoming %b, hidden %b, %s" incoming hidden carried)
    gen
    (fun (incoming, hidden, carried) ->
      let handler = Printf.sprintf "%s -> msg" carried in
      let typ =
        match (incoming, hidden) with
        | true, true -> "Handler msg -> Sub msg"
        | true, false -> Printf.sprintf "(%s) -> Sub msg" handler
        | false, true -> "Sent -> Cmd msg"
        | false, false -> Printf.sprintf "%s -> Cmd msg" carried
      in
      let compiled =
        Node_runner.output_of
          (Dartea.Compiler.compile_modules ~entry:None
             (Project.Sources.of_list
                [
                  Node_runner.source "Main.elm"
                    (Printf.sprintf
                       "port module Main exposing (..)\n\n\ntype alias Handler msg =\n    %s\n\n\ntype alias Sent =\n    %s\n\n\nport crossing : %s\n"
                       handler carried typ);
                ]))
      in
      let calls kernel = Node_runner.contains ~needle:("$$Port$" ^ kernel ^ "(\"crossing\"") (Node_runner.source_of ~module_name:"Main" compiled) in
      Bool.equal incoming (calls "incoming") && Bool.equal (not incoming) (calls "outgoing"))

let suite = QCheck_ounit.to_ounit2_test_list ~rand:(Random.State.make [| 0 |]) [ law; array_law; direction_law ]
