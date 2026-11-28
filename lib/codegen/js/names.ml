module J = Ast

let reserved_words =
  [
    "abstract"; "arguments"; "await"; "boolean"; "break"; "byte"; "case";
    "catch"; "char"; "class"; "const"; "continue"; "debugger"; "default";
    "delete"; "do"; "double"; "else"; "enum"; "eval"; "export"; "extends";
    "false"; "final"; "finally"; "float"; "for"; "function"; "goto"; "if";
    "implements"; "import"; "in"; "instanceof"; "int"; "interface"; "let";
    "long"; "native"; "new"; "null"; "package"; "private"; "protected";
    "public"; "return"; "short"; "static"; "super"; "switch"; "synchronized";
    "this"; "throw"; "throws"; "transient"; "true"; "try"; "typeof"; "var";
    "void"; "volatile"; "while"; "with"; "yield"; "Array"; "Object"; "String";
    "Number"; "Boolean"; "Math"; "JSON"; "Date"; "RegExp"; "Map"; "Set";
    "Promise"; "Symbol"; "Error"; "console"; "globalThis"; "undefined"; "NaN";
    "Infinity"; "parseInt"; "parseFloat"; "isNaN"; "isFinite"; "File"; "Blob";
    "FileReader"; "URL"; "DataView"; "ArrayBuffer"; "Uint8Array"; "Uint32Array";
    "FormData"; "Headers"; "MouseEvent"; "AbortController"; "AbortSignal";
    "Proxy"; "WeakMap"; "TypeError";
  ]

let is_keyword name = List.mem name reserved_words

let starts_an_identifier = function
  | 'A' .. 'Z' | 'a' .. 'z' | '_' | '$' -> true
  | _ -> false

let continues_an_identifier = function
  | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' | '$' -> true
  | _ -> false

let is_valid_js_ident s =
  String.length s > 0
  && starts_an_identifier s.[0]
  && String.for_all continues_an_identifier s

let op_char_token = function
  | '+' -> "$plus" | '-' -> "$minus" | '*' -> "$star" | '/' -> "$slash"
  | '%' -> "$percent" | '=' -> "$eq" | '<' -> "$lt" | '>' -> "$gt"
  | '&' -> "$amp" | '|' -> "$pipe" | '!' -> "$bang" | '^' -> "$caret"
  | ':' -> "$colon" | '.' -> "$dot" | '~' -> "$tilde" | '?' -> "$question"
  | '@' -> "$at" | '#' -> "$hash"
  | c -> Printf.sprintf "$u%d" (Char.code c)

let sanitize (name : string) : string =
  if is_keyword name then "$$" ^ name
  else if is_valid_js_ident name then name
  else
    "$"
    ^ String.concat ""
        (List.map op_char_token
           (List.init (String.length name) (String.get name)))

let runtime_module = Runtime.module_name

let module_ident module_name =
  sanitize (String.concat "$" (String.split_on_char '.' module_name))

let of_name (name : Data.Name.t) =
  match name with
  | Data.Name.Local local -> sanitize local
  | Data.Name.Global { module_name; exported_name } ->
      module_ident module_name ^ "." ^ sanitize exported_name

let type_ident (name : Data.Name.t) =
  match name with
  | Data.Name.Local base -> base
  | Data.Name.Global { module_name; exported_name } ->
      module_ident module_name ^ "$" ^ exported_name

let runtime_reference helper =
  J.member (J.Identifier runtime_module) helper

let curry_reference = runtime_reference Runtime.curry
let apply_reference index = runtime_reference (Runtime.apply index)
let append_reference = runtime_reference Runtime.append
let equal_reference = runtime_reference Runtime.equal
let compare_reference = runtime_reference Runtime.compare

let expression_of (name : Data.Name.t) : J.expr =
  match name with
  | Data.Name.Local local -> J.Identifier (sanitize local)
  | Data.Name.Global { module_name; exported_name } ->
      J.member (J.Identifier (module_ident module_name)) (sanitize exported_name)

let of_loc loc = sanitize (Data.Located.unwrap loc)

type t = {
  counts : (string, int) Hashtbl.t;
  siblings : (Data.Name.t, (Data.Name.t * int) list) Hashtbl.t;
  arities : (Data.Name.t, int) Hashtbl.t;
  mutable temps : int;
}

let create () =
  {
    counts = Hashtbl.create 64;
    siblings = Hashtbl.create 64;
    arities = Hashtbl.create 64;
    temps = 0;
  }

let reserve names base =
  if not (Hashtbl.mem names.counts base) then Hashtbl.replace names.counts base 1

let fresh names base =
  match Hashtbl.find_opt names.counts base with
  | None ->
      Hashtbl.replace names.counts base 1;
      base
  | Some n ->
      Hashtbl.replace names.counts base (n + 1);
      base ^ "$" ^ string_of_int n

let temp names =
  names.temps <- names.temps + 1;
  "$s" ^ string_of_int names.temps

let siblings_of names name = Hashtbl.find_opt names.siblings name
let arity_of names name = Hashtbl.find_opt names.arities name
let note_arity names name arity = Hashtbl.replace names.arities name arity
let note_siblings names name sibs = Hashtbl.replace names.siblings name sibs

let nullary_text name =
  let written = Data.Name.base name in
  Option.value (List.assoc_opt written Runtime.dict_colours) ~default:written

let omits_tag names name =
  match siblings_of names name with
  | Some siblings -> begin
      match List.filter (fun (_, arity) -> arity >= 1) siblings with
      | [ (only, _) ] -> Data.Name.equal only name
      | _ -> false
    end
  | None -> false

let is_bool_constructor name = Option.is_some (Primitives.bool_of_constructor name)
let is_unit_constructor = Primitives.is_unit_constructor

let bool_literal name =
  J.bool (Option.equal Bool.equal (Primitives.bool_of_constructor name) (Some true))

let is_inline_constructor name =
  is_bool_constructor name || is_unit_constructor name

let payload_fields js_arguments =
  List.mapi (fun i a -> J.Field (Runtime.payload i, a)) js_arguments

type shape = Boolean of bool | Unit | Nullary | Tagless | Tagged

let shape names name js_arguments =
  match Primitives.bool_of_constructor name with
  | Some truth -> Boolean truth
  | None when is_unit_constructor name -> Unit
  | None when List.is_empty js_arguments -> Nullary
  | None when omits_tag names name -> Tagless
  | None -> Tagged

let constructor_to_object names name js_arguments =
  match shape names name js_arguments with
  | Boolean truth -> J.bool truth
  | Unit -> J.Literal J.Null
  | Nullary -> J.string (nullary_text name)
  | Tagless -> J.Object (payload_fields js_arguments)
  | Tagged ->
      J.Object (J.Field (Runtime.tag, J.string (Data.Name.base name)) :: payload_fields js_arguments)
