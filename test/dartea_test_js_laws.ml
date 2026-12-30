open QCheck2

let gen_text =
  Gen.map (String.concat "")
    (Gen.list_size (Gen.int_range 0 5)
       (Gen.oneof_list
          [
            "a"; " "; "  "; "\""; "'"; "\\"; "\n"; "\r"; "\t"; "\b"; "\012"; "\000"; "\x1f"; "`"; "${x}";
            "//"; "/*"; "*/"; "</script>"; "<!--"; "é"; "😀"; "\xe2\x80\xa8"; "\xe2\x80\xa9"; "1"; ";";
          ]))

let gen_literal =
  Gen.map
    (fun literal -> Codegen_js.Ast.Literal literal)
    (Gen.oneof
       [
         Gen.map (fun number -> Codegen_js.Ast.Int number) (Gen.int_range (-9) 9);
         Gen.map (fun number -> Codegen_js.Ast.Int number) (Gen.int_range (-0x1fffffffffffff) 0x1fffffffffffff);
         Gen.map (fun number -> Codegen_js.Ast.Float number) (Gen.oneof [ Gen.float; Gen.float_range (-9.) 9. ]);
         Gen.map (fun text -> Codegen_js.Ast.String text) gen_text;
         Gen.map (fun truth -> Codegen_js.Ast.Bool truth) Gen.bool;
         Gen.return Codegen_js.Ast.Null;
       ])

let gen_operator =
  Gen.oneof_list
    Codegen_js.Ast.
      [
        Plus; Minus; Multiply; Divide; Modulo; Exponent; BitOr; BitAnd; BitXor; ShiftLeft; ShiftRight;
        ShiftRightZf; Equal; NotEqual; StrictEqual; StrictNotEqual; LessThan; LessThanOrEqual;
        GreaterThan; GreaterThanOrEqual; And; Or;
      ]

let gen_key = Gen.oneof_list [ "a"; "b"; "$"; "length"; "default"; "new" ]

let rec gen_expression names size : Codegen_js.Ast.expr Gen.t =
  let leaf =
    Gen.oneof [ gen_literal; Gen.map (fun name -> Codegen_js.Ast.Identifier name) (Gen.oneof_list names) ]
  in
  if size <= 0 then leaf
  else
    let half = gen_expression names (size / 2) in
    let third = gen_expression names (size / 3) in
    let several = Gen.list_size (Gen.int_range 0 3) third in
    let params = Gen.oneof_list [ []; [ "p" ]; [ "p"; "q" ] ] in
    Gen.oneof
      [
        leaf;
        Gen.map3
          (fun op left right -> Codegen_js.Ast.Binary { left; op; right })
          gen_operator half half;
        Gen.map2
          (fun op arg -> Codegen_js.Ast.Unary { op; arg })
          (Gen.oneof_list Codegen_js.Ast.[ Not; Negative; Typeof; BitNot ])
          (gen_expression names (size - 1));
        Gen.map2 (fun callee args -> Codegen_js.Ast.Call { callee; args }) half several;
        Gen.map2
          (fun callee args -> Codegen_js.Ast.New { callee; args })
          (Gen.oneof [ Gen.return (Codegen_js.Ast.Identifier "Box"); third ])
          several;
        Gen.bind params (fun params ->
            Gen.map
              (fun body -> Codegen_js.Ast.Arrow { params; body = ArrowExpr body })
              (gen_expression (params @ names) (size - 1)));
        Gen.bind params (fun params ->
            Gen.map
              (fun body -> Codegen_js.Ast.Arrow { params; body = ArrowBlock body })
              (gen_block (params @ names) (size - 1)));
        Gen.map2
          (fun object_ key ->
            Codegen_js.Ast.Member { object_; property = Identifier key; computed = false })
          half gen_key;
        Gen.map2
          (fun object_ property -> Codegen_js.Ast.Member { object_; property; computed = true })
          half third;
        Gen.map3
          (fun test consequent alternate -> Codegen_js.Ast.Conditional { test; consequent; alternate })
          third third third;
        Gen.map
          (fun members -> Codegen_js.Ast.Object members)
          (Gen.list_size (Gen.int_range 0 3)
             (Gen.oneof
                [
                  Gen.map2 (fun key value -> Codegen_js.Ast.Field (key, value)) gen_key third;
                  Gen.map (fun value -> Codegen_js.Ast.Spread value) third;
                ]));
        Gen.map (fun items -> Codegen_js.Ast.Array items) several;
      ]

and gen_block names size =
  let half = gen_expression names (size / 2) in
  let third = gen_expression names (size / 3) in
  let returned = Gen.map (fun value -> [ Codegen_js.Ast.Return (Some value) ]) in
  let within =
    if size <= 1 then returned third else gen_block names (size / 3)
  in
  Gen.oneof
    [
      returned half;
      Gen.map3
        (fun test consequent alternate ->
          Codegen_js.Ast.[ If { test; consequent; alternate = Some alternate } ])
        third within within;
      Gen.map3
        (fun test consequent rest ->
          Codegen_js.Ast.If { test; consequent; alternate = None } :: rest)
        third within within;
      Gen.map3
        (fun first test rest ->
          Codegen_js.Ast.
            [
              Block
                [
                  VarDecl { name = "m"; init = Some first };
                  While
                    {
                      test = Identifier "m";
                      body =
                        [
                          ExprStmt (Assignment { left = Identifier "m"; right = Literal Null });
                          ExprStmt test;
                        ];
                    };
                  Block rest;
                ];
            ])
        third third within;
      Gen.map3
        (fun discriminant (test, consequent) alternate ->
          Codegen_js.Ast.
            [
              Switch
                {
                  discriminant;
                  cases = [ { test = Some test; consequent }; { test = None; consequent = alternate } ];
                };
            ])
        third (Gen.pair third within) within;
      Gen.map2
        (fun value rest -> Codegen_js.Ast.[ Block (ConstDecl { name = "k"; init = value } :: rest) ])
        third within;
      Gen.map2 (fun value rest -> Codegen_js.Ast.ExprStmt value :: rest) third within;
      Gen.map (fun value -> Codegen_js.Ast.[ Throw value ]) third;
      Gen.map3
        (fun test early rest ->
          Codegen_js.Ast.(Labeled { label = "out"; body = If { test; consequent = [ Break "out" ]; alternate = None } :: early } :: rest))
        third (returned third) within;
    ]

let rec explicit (e : Codegen_js.Ast.expr) =
  let listed items = String.concat "," (List.map explicit items) in
  let text =
    match e with
    | Literal (Int number) -> Printf.sprintf "%d" number
    | Literal (Float number) when Float.is_nan number -> "NaN"
    | Literal (Float number) when Float.is_integer number || Float.abs number < infinity ->
        Printf.sprintf "%.17g" number
    | Literal (Float number) -> if number > 0. then "Infinity" else "-Infinity"
    | Literal (String text) ->
        "new TextDecoder(\"utf-8\", { ignoreBOM: true }).decode(new Uint8Array(["
        ^ String.concat ","
            (List.map (fun byte -> string_of_int (Char.code byte)) (List.of_seq (String.to_seq text)))
        ^ "]))"
    | Literal (Bool truth) -> if truth then "true" else "false"
    | Literal Null -> "null"
    | Identifier name -> name
    | Binary { left; op; right } ->
        explicit left ^ Codegen_js.Ast.string_of_binop op ^ explicit right
    | Unary { op; arg } -> Codegen_js.Ast.string_of_unop op ^ explicit arg
    | Call { callee = Member { object_; property; computed }; args } ->
        explicit_member object_ property computed ^ "(" ^ listed args ^ ")"
    | Call { callee; args } -> explicit callee ^ "(" ^ listed args ^ ")"
    | New { callee; args } -> "new " ^ explicit callee ^ "(" ^ listed args ^ ")"
    | Function { params; body } ->
        "function(" ^ String.concat "," params ^ "){" ^ explicit_block body ^ "}"
    | Arrow { params; body = ArrowExpr body } ->
        "(" ^ String.concat "," params ^ ") => " ^ explicit body
    | Arrow { params; body = ArrowBlock body } ->
        "(" ^ String.concat "," params ^ ") => {" ^ explicit_block body ^ "}"
    | Member { object_; property; computed } -> explicit_member object_ property computed
    | Conditional { test; consequent; alternate } ->
        explicit test ^ "?" ^ explicit consequent ^ ":" ^ explicit alternate
    | Object members ->
        "{"
        ^ String.concat ","
            (List.map
               (function
                 | Codegen_js.Ast.Field (key, value) -> "\"" ^ key ^ "\":" ^ explicit value
                 | Spread value -> "..." ^ explicit value)
               members)
        ^ "}"
    | Array items -> "[" ^ listed items ^ "]"
    | Assignment { left = Identifier name; right } -> name ^ "=" ^ explicit right
    | Assignment { left; right } -> explicit left ^ "=" ^ explicit right
  in
  "(" ^ text ^ ")"

and explicit_member object_ property computed =
  match (property, computed) with
  | Identifier key, false -> explicit object_ ^ "." ^ key
  | property, _ -> explicit object_ ^ "[" ^ explicit property ^ "]"

and explicit_block statements = String.concat "" (List.map explicit_statement statements)

and explicit_statement (statement : Codegen_js.Ast.stmt) =
  match statement with
  | ExprStmt value -> explicit value ^ ";"
  | Return value -> "return " ^ Option.fold ~none:"" ~some:explicit value ^ ";"
  | VarDecl { name; init } ->
      "let " ^ name ^ Option.fold ~none:"" ~some:(fun value -> "=" ^ explicit value) init ^ ";"
  | ConstDecl { name; init } -> "const " ^ name ^ "=" ^ explicit init ^ ";"
  | FunctionDecl { name; params; body } ->
      "function " ^ name ^ "(" ^ String.concat "," params ^ "){" ^ explicit_block body ^ "}"
  | If { test; consequent; alternate } ->
      "if(" ^ explicit test ^ "){" ^ explicit_block consequent ^ "}"
      ^ Option.fold ~none:"" ~some:(fun body -> "else{" ^ explicit_block body ^ "}") alternate
  | Block body -> "{" ^ explicit_block body ^ "}"
  | Switch { discriminant; cases } ->
      "switch(" ^ explicit discriminant ^ "){"
      ^ String.concat ""
          (List.map
             (fun ({ test; consequent } : Codegen_js.Ast.case) ->
               Option.fold ~none:"default" ~some:(fun test -> "case " ^ explicit test) test
               ^ ":" ^ explicit_block consequent)
             cases)
      ^ "}"
  | While { test; body } -> "while(" ^ explicit test ^ "){" ^ explicit_block body ^ "}"
  | Continue -> "continue;"
  | Labeled { label; body } -> label ^ ":{" ^ explicit_block body ^ "}"
  | Break label -> "break " ^ label ^ ";"
  | Throw value -> "throw " ^ explicit value ^ ";"
  | Import_namespace _ | Export _ | Comment _ -> ""

let observer =
  {|import { inspect } from "node:util";
Function.prototype.toString = () => "some function";
class Box { constructor(...items) { this.items = items; } }
const shown = (value, depth) =>
  typeof value === "function"
    ? depth > 2 ? "deep" : "fn" + value.length + "(" + attempt(() => value(3, "z"), depth + 1) + ")"
    : Array.isArray(value) ? "[" + value.map((item) => shown(item, depth + 1)).join() + "]"
    : value !== null && typeof value === "object" && Object.getPrototypeOf(value) === Object.prototype
      ? "{" + Object.entries(value).map(([key, item]) => key + ":" + shown(item, depth + 1)).join() + "}"
    : inspect(value, { depth: 9 });
const attempt = (thunk, depth) => {
  try { return shown(thunk(), depth); }
  catch (thrown) { return "threw " + (thrown instanceof Error ? thrown.name : shown(thrown, depth + 1)); }
};
const scope = [2, (n) => [n, "r"], { a: 5, b: { a: (n) => n }, $: "q" }, Box];
const run = (body) => {
  try { new Function(body)(); return attempt(() => globalThis.answer(...scope), 0); }
  catch (thrown) { return "does not parse: " + thrown.message; }
};
|}

let observed bodies =
  let folder = Sample.folder () in
  let written =
    String.concat ",\n"
      (List.map (fun body -> "\"" ^ Codegen_js.To_string.escaped_string body ^ "\"") bodies)
  in
  Sample.written ~folder ~path:"run.mjs"
    (observer ^ "console.log([\n" ^ written ^ "\n].map(run).map((line) => JSON.stringify(line)).join(\"\\n\"));\n");
  let channel =
    Unix.open_process_in (Printf.sprintf "cd %s && node run.mjs 2>&1" (Filename.quote folder))
  in
  let output = Node_runner.read_all channel in
  let (_ : Unix.process_status) = Unix.close_process_in channel in
  String.split_on_char '\n' (String.trim output)

let law_printed_script_means_its_tree =
  let body value = Codegen_js.Ast.[ Return (Some value) ] in
  Test.make ~name:"printed and minified JavaScript means what its tree means"
    ~count:(Sample.setting "DARTEA_JS_LAWS" ~default:30)
    ~print:(fun values ->
      String.concat "\n---\n"
        (List.map
           (fun value -> Codegen_js.To_string.program_to_string (body value) ^ explicit value)
           values))
    (Gen.list_size (Gen.int_range 1 60)
       (Gen.bind (Gen.int_range 0 12) (gen_expression [ "x"; "f"; "o" ])))
    (fun values ->
      let wrapped text = "globalThis.answer = (x, f, o, Box) => {\n" ^ text ^ "\n};\n" in
      let printed =
        List.map (fun value -> wrapped (Codegen_js.To_string.program_to_string (body value))) values
      in
      let minified =
        List.map (fun text -> Codegen_js.Minify.minified Codegen_js.Minify.Script text) printed
      in
      let wanted = observed (List.map (fun value -> wrapped (explicit_block (body value))) values) in
      let compared name bodies =
        List.iter2
          (fun body (wanted, actual) ->
            if not (String.equal wanted actual) then
              Test.fail_reportf "%s:\n%s\nexpected:\n%s\nbut got:\n%s" name body wanted actual)
          bodies
          (List.combine wanted (observed bodies))
      in
      compared "printed" printed;
      compared "minified" minified;
      true)

let suite = QCheck_ounit.to_ounit2_test_list [ law_printed_script_means_its_tree ]
