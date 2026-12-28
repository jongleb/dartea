module J = Ast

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
  let is_reserved =
    match Vocabulary.Keyword.of_string name with
    | Some (Async | Of | Get | Set) -> false
    | Some _ -> true
    | None -> Option.is_some (Vocabulary.Global.of_string name)
  in
  if is_reserved then "$$" ^ name
  else if is_valid_js_ident name then name
  else
    "$"
    ^ String.concat ""
        (List.map op_char_token
           (List.init (String.length name) (String.get name)))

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

let local name = J.Identifier (Runtime.Local.to_string name)
let field object_ name = J.member object_ (Runtime.Field.to_string name)
let runtime_member name = J.member (J.Identifier (Runtime.File.to_string Runtime)) name
let runtime_reference helper = runtime_member (Runtime.Helper.to_string helper)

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
  List.find_opt (fun colour -> String.equal (Runtime.Colour.show colour) written) Runtime.Colour.all
  |> Option.fold ~none:written ~some:Runtime.Colour.to_string

let omits_tag names name =
  match siblings_of names name with
  | Some siblings -> begin
      match List.filter (fun (_, arity) -> arity >= 1) siblings with
      | [ (only, _) ] -> Data.Name.equal only name
      | _ -> false
    end
  | None -> false

let is_bool_constructor name = Option.is_some (Primitives.bool_of_constructor name)

let bool_literal name =
  J.bool (Option.equal Bool.equal (Primitives.bool_of_constructor name) (Some true))

let payload_fields js_arguments =
  List.mapi (fun i a -> J.Field (Runtime.Family.member Payload i, a)) js_arguments

type shape = Boolean of bool | Nullary | Tagless | Tagged

let shape names name js_arguments =
  match Primitives.bool_of_constructor name with
  | Some truth -> Boolean truth
  | None when List.is_empty js_arguments -> Nullary
  | None when omits_tag names name -> Tagless
  | None -> Tagged

let constructor_to_object names name js_arguments =
  match shape names name js_arguments with
  | Boolean truth -> J.bool truth
  | Nullary -> J.string (nullary_text name)
  | Tagless -> J.Object (payload_fields js_arguments)
  | Tagged ->
      J.Object (J.Field (Runtime.Field.to_string Tag, J.string (Data.Name.base name)) :: payload_fields js_arguments)
