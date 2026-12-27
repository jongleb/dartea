module J = Ast

let indent_level = 2

let indent n = String.make (n * indent_level) ' '

let escaped_string text =
  let buffer = Buffer.create (String.length text + 2) in
  let next index =
    if index + 1 < String.length text then Some text.[index + 1] else None
  in
  String.iteri
    (fun index character ->
      match character with
      | '<' when List.mem (next index) [ Some '/'; Some '!' ] ->
          Buffer.add_string buffer "\\x3c"
      | '"' -> Buffer.add_string buffer "\\\""
      | '\\' -> Buffer.add_string buffer "\\\\"
      | '\n' -> Buffer.add_string buffer "\\n"
      | '\r' -> Buffer.add_string buffer "\\r"
      | '\t' -> Buffer.add_string buffer "\\t"
      | '\b' -> Buffer.add_string buffer "\\b"
      | '\012' -> Buffer.add_string buffer "\\f"
      | character when Char.code character < 0x20 ->
          Buffer.add_string buffer
            (Printf.sprintf "\\u%04x" (Char.code character))
      | character -> Buffer.add_char buffer character)
    text;
  Buffer.contents buffer

let float_to_string value =
  let render precision = Printf.sprintf "%.*g" precision value in
  let round_trips precision = float_of_string (render precision) = value in
  let shortest =
    if Float.is_nan value then "NaN"
    else if Float.abs value = Float.infinity then if value > 0. then "1e999" else "-1e999"
    else if round_trips 15 then render 15
    else if round_trips 16 then render 16
    else render 17
  in
  if String.exists (fun c -> c = '.' || c = 'e' || c = 'N') shortest then
    shortest
  else shortest ^ ".0"

let literal_to_string = function
  | J.Int n -> string_of_int n
  | J.Float f -> float_to_string f
  | J.String s -> "\"" ^ escaped_string s ^ "\""
  | J.Bool true -> "true"
  | J.Bool false -> "false"
  | J.Null -> "null"

let binop_to_string = function
  | J.Plus -> "+"
  | J.Minus -> "-"
  | J.Multiply -> "*"
  | J.Divide -> "/"
  | J.Modulo -> "%"
  | J.Exponent -> "**"
  | J.BitOr -> "|"
  | J.BitAnd -> "&"
  | J.BitXor -> "^"
  | J.ShiftLeft -> "<<"
  | J.ShiftRight -> ">>"
  | J.ShiftRightZf -> ">>>"
  | J.Equal -> "=="
  | J.NotEqual -> "!="
  | J.StrictEqual -> "==="
  | J.StrictNotEqual -> "!=="
  | J.LessThan -> "<"
  | J.LessThanOrEqual -> "<="
  | J.GreaterThan -> ">"
  | J.GreaterThanOrEqual -> ">="
  | J.And -> "&&"
  | J.Or -> "||"

let unop_to_string = function
  | J.Not -> "!"
  | J.Negative -> "-"
  | J.Typeof -> "typeof "
  | J.BitNot -> "~"

let rec expr_to_string ?(parens = false) (e : J.expr) : string =
  let wrap_if_needed s = if parens then "(" ^ s ^ ")" else s in
  let signed (operand : J.expr) =
    match expr_to_string ~parens:true operand with
    | written when String.starts_with ~prefix:"-" written -> "(" ^ written ^ ")"
    | written -> written
  in
  let head (operand : J.expr) =
    match operand with
    | J.Literal (J.Int _ | J.Float _) | J.Unary _ | J.Assignment _ ->
        "(" ^ expr_to_string operand ^ ")"
    | operand -> expr_to_string ~parens:true operand
  in
  match e with
  | J.Literal lit -> literal_to_string lit
  | J.Identifier id -> id
  | J.Binary { left; op = J.Exponent; right } ->
      let base =
        match left with J.Unary _ -> "(" ^ expr_to_string left ^ ")" | left -> signed left
      in
      wrap_if_needed (base ^ " ** " ^ expr_to_string ~parens:true right)
  | J.Binary { left; op; right } ->
      let s =
        expr_to_string ~parens:true left ^ " "
        ^ binop_to_string op ^ " "
        ^ expr_to_string ~parens:true right
      in
      wrap_if_needed s
  | J.Unary { op; arg } ->
      unop_to_string op ^ signed arg
  | J.Call { callee; args } ->
      head callee ^ "("
      ^ String.concat ", " (List.map (expr_to_string ~parens:false) args)
      ^ ")"
  | J.New { callee; args } ->
      let made =
        match callee with J.Identifier name -> name | callee -> "(" ^ expr_to_string callee ^ ")"
      in
      "new " ^ made ^ "("
      ^ String.concat ", " (List.map (expr_to_string ~parens:false) args)
      ^ ")"
  | J.Function { params; body } ->
      "function(" ^ String.concat ", " params ^ ") {\n"
      ^ stmts_to_string ~indent_lvl:1 body
      ^ "}"
  | J.Arrow { params; body } -> (
      let params_str =
        match params with
        | [ single ] -> single
        | _ -> "(" ^ String.concat ", " params ^ ")"
      in
      let body_str =
        match body with
        | J.ArrowExpr (J.Object _ as e) -> "(" ^ expr_to_string e ^ ")"
        | J.ArrowExpr e -> expr_to_string e
        | J.ArrowBlock stmts ->
            "{\n" ^ stmts_to_string ~indent_lvl:1 stmts ^ "}"
      in
      wrap_if_needed (params_str ^ " => " ^ body_str))
  | J.Member { object_; property; computed } -> (
      let obj_str = head object_ in
      if computed then obj_str ^ "[" ^ expr_to_string property ^ "]"
      else
        match property with
        | J.Literal (J.String s) -> obj_str ^ "." ^ s
        | J.Identifier s -> obj_str ^ "." ^ s
        | J.Literal (J.Int _ | J.Float _ | J.Bool _ | J.Null)
        | J.Binary _ | J.Unary _ | J.Call _ | J.New _ | J.Function _ | J.Arrow _
        | J.Member _ | J.Conditional _ | J.Object _ | J.Array _ | J.Assignment _
          ->
            obj_str ^ "[" ^ expr_to_string property ^ "]")
  | J.Conditional { test; consequent; alternate } ->
      let s =
        expr_to_string ~parens:true test ^ " ? "
        ^ expr_to_string ~parens:false consequent
        ^ " : "
        ^ expr_to_string ~parens:false alternate
      in
      wrap_if_needed s
  | J.Object [] -> wrap_if_needed "{}"
  | J.Object members ->
      let member = function
        | J.Field (key, value) -> key ^ ": " ^ expr_to_string value
        | J.Spread value -> "..." ^ expr_to_string value
      in
      wrap_if_needed ("{ " ^ String.concat ", " (List.map member members) ^ " }")
  | J.Array elements ->
      "["
      ^ String.concat ", " (List.map (expr_to_string ~parens:false) elements)
      ^ "]"
  | J.Assignment { left; right } ->
      expr_to_string left ^ " = " ^ expr_to_string right

and stmt_to_string ?(indent_lvl = 0) (s : J.stmt) : string =
  let ind = indent indent_lvl in
  match s with
  | J.ExprStmt (J.Object _ as e) -> ind ^ "(" ^ expr_to_string e ^ ");"
  | J.ExprStmt e -> ind ^ expr_to_string e ^ ";"
  | J.Return None -> ind ^ "return;"
  | J.Return (Some e) -> ind ^ "return " ^ expr_to_string e ^ ";"
  | J.VarDecl { name; init = None } -> ind ^ "let " ^ name ^ ";"
  | J.VarDecl { name; init = Some e } ->
      ind ^ "let " ^ name ^ " = " ^ expr_to_string e ^ ";"
  | J.ConstDecl { name; init } ->
      ind ^ "const " ^ name ^ " = " ^ expr_to_string init ^ ";"
  | J.FunctionDecl { name; params; body } ->
      ind ^ "function " ^ name ^ "(" ^ String.concat ", " params ^ ") {\n"
      ^ stmts_to_string ~indent_lvl:(indent_lvl + 1) body
      ^ ind ^ "}"
  | J.If { test; consequent; alternate = None } ->
      ind ^ "if (" ^ expr_to_string test ^ ") {\n"
      ^ stmts_to_string ~indent_lvl:(indent_lvl + 1) consequent
      ^ ind ^ "}"
  | J.If { test; consequent; alternate = Some alt } ->
      ind ^ "if (" ^ expr_to_string test ^ ") {\n"
      ^ stmts_to_string ~indent_lvl:(indent_lvl + 1) consequent
      ^ ind ^ "} else {\n"
      ^ stmts_to_string ~indent_lvl:(indent_lvl + 1) alt
      ^ ind ^ "}"
  | J.Block stmts ->
      ind ^ "{\n" ^ stmts_to_string ~indent_lvl:(indent_lvl + 1) stmts ^ ind ^ "}"
  | J.Switch { discriminant; cases } ->
      ind ^ "switch (" ^ expr_to_string discriminant ^ ") {\n"
      ^ String.concat "\n"
          (List.map (case_to_string ~indent_lvl:(indent_lvl + 1)) cases)
      ^ "\n" ^ ind ^ "}"
  | J.While { test; body } ->
      ind ^ "while (" ^ expr_to_string test ^ ") {\n"
      ^ stmts_to_string ~indent_lvl:(indent_lvl + 1) body
      ^ ind ^ "}"
  | J.Continue -> ind ^ "continue;"
  | J.Throw e -> ind ^ "throw " ^ expr_to_string e ^ ";"
  | J.Import_namespace { local; from } ->
      ind ^ "import * as " ^ local ^ " from \"" ^ from ^ "\";"
  | J.Export names ->
      ind ^ "export { " ^ String.concat ", " names ^ " };"
  | J.Comment text -> ind ^ "// " ^ text

and case_to_string ?(indent_lvl = 0) (c : J.case) : string =
  let ind = indent indent_lvl in
  let case_label =
    match c.test with
    | None -> ind ^ "default:"
    | Some test -> ind ^ "case " ^ expr_to_string test ^ ":"
  in
  let consequent_strs = List.map (stmt_to_string ~indent_lvl:(indent_lvl + 1)) c.consequent in
  case_label ^ "\n" ^ String.concat "\n" consequent_strs

and stmts_to_string ?(indent_lvl = 0) (stmts : J.stmt list) : string =
  String.concat "\n" (List.map (stmt_to_string ~indent_lvl) stmts) ^ "\n"

let program_to_string (prog : J.program) : string =
  stmts_to_string ~indent_lvl:0 prog
