module Expr = Optimized.Expr

module Known = struct
  module Written = struct
    type t =
      | Node [@rename "VirtualDom.node"]
      | Keyed_node [@rename "VirtualDom.keyedNode"]
      | Node_ns [@rename "VirtualDom.nodeNS"]
      | Keyed_node_ns [@rename "VirtualDom.keyedNodeNS"]
      | Text [@rename "VirtualDom.text"]
      | Attribute [@rename "VirtualDom.attribute"]
      | Property [@rename "VirtualDom.property"]
      | Style [@rename "VirtualDom.style"]
      | On [@rename "VirtualDom.on"]
      | Normal [@rename "VirtualDom.Normal"]
      | Map [@rename "VirtualDom.map"]
      | Map_attribute [@rename "VirtualDom.mapAttribute"]
      | Attribute_map [@rename "Html.Attributes.map"]
      | Class_list [@rename "Html.Attributes.classList"]
      | On_input [@rename "Html.Events.onInput"]
      | On_check [@rename "Html.Events.onCheck"]
      | On_submit [@rename "Html.Events.onSubmit"]
      | Decode_succeed [@rename "Json.Decode.succeed"]
      | Encode_string [@rename "Json.Encode.string"]
      | Json_identity [@rename "Json.identity"]
      | List_map [@rename "List.map"]
      | List_indexed_map [@rename "List.indexedMap"]
    [@@deriving enumerate, to_string]
  end

  include Written
  include Data.Library.Catalogue (Written)
end

module Reflected = struct
  module Written = struct
    type t =
      | Class_name [@rename "className"]
      | Html_for [@rename "htmlFor"]
      | Id [@rename "id"]
      | Title [@rename "title"]
      | Lang [@rename "lang"]
      | Dir [@rename "dir"]
      | Type [@rename "type"]
      | Name [@rename "name"]
      | Placeholder [@rename "placeholder"]
      | Href [@rename "href"]
      | Src [@rename "src"]
      | Alt [@rename "alt"]
      | Target [@rename "target"]
      | Rel [@rename "rel"]
      | Accept [@rename "accept"]
      | Action [@rename "action"]
      | Method [@rename "method"]
      | Enctype [@rename "enctype"]
      | Pattern [@rename "pattern"]
      | Min [@rename "min"]
      | Max [@rename "max"]
      | Step [@rename "step"]
      | Cols [@rename "cols"]
      | Rows [@rename "rows"]
      | Wrap [@rename "wrap"]
      | Autocomplete [@rename "autocomplete"]
      | Download [@rename "download"]
      | Media [@rename "media"]
      | Kind [@rename "kind"]
      | Srclang [@rename "srclang"]
      | Poster [@rename "poster"]
      | Preload [@rename "preload"]
      | Label [@rename "label"]
      | Scope [@rename "scope"]
      | Headers [@rename "headers"]
      | Cite [@rename "cite"]
      | Hreflang [@rename "hreflang"]
    [@@deriving enumerate, to_string]
  end

  include Written
  include Data.Spelling.Make (Written)
end

module Live = struct
  module Written = struct
    type t = Value [@rename "value"] | Checked [@rename "checked"] | Selected [@rename "selected"]
    [@@deriving enumerate, to_string]
  end

  include Written
  include Data.Spelling.Make (Written)
end

let global_name (e : Expr.t) =
  match e.expr with
  | Expr_kernel (Kernel_value (Platform { name = Global _ as name; _ })) | Expr_ident (Global _ as name) ->
      Some name
  | Expr_kernel _ | Expr_ident _ | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _
  | Expr_if_then_else _ | Expr_record _ | Expr_record_update _ | Expr_apply _
  | Expr_pattern _ | Expr_accessor _ | Expr_access _ | Expr_record_extend _
  | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_lambda _
  | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _
  | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
      None

let known (e : Expr.t) =
  let found = Option.bind (global_name e) Known.of_name in
  match (found, Expr.ident_of e) with
  | Some Known.(Node | Keyed_node | Node_ns | Keyed_node_ns | Attribute | Property), Some _ -> None
  | (Some _ | None), (Some _ | None) -> found

let is_string_encoder (e : Expr.t) =
  match known e with
  | Some (Known.Json_identity | Known.Encode_string) -> true
  | Some _ | None -> false

let rec literal_string (e : Expr.t) =
  match e.expr with
  | Expr_string text -> Some text
  | Expr_apply { fn; arg } ->
      Option.bind (literal_string arg) (fun text ->
          if is_string_encoder fn then Some text
          else Option.map (fun check -> Data.Dom_check.applied check text) (Expr.dom_check_of fn))
  | Expr_ident _ | Expr_kernel _ | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _
  | Expr_if_then_else _ | Expr_record _ | Expr_record_update _ | Expr_pattern _
  | Expr_accessor _ | Expr_access _ | Expr_record_extend _ | Expr_record_select _
  | Expr_record_empty | Expr_unit | Expr_lambda _ | Expr_char _ | Expr_int _
  | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
      None

let call (e : Expr.t) =
  let head, arguments = Expr.spine e in
  let settled (argument : Expr.t) =
    Option.fold ~none:argument ~some:(fun text -> { argument with expr = Expr_string text }) (literal_string argument)
  in
  Option.map (fun found -> (found, List.map settled arguments)) (known head)

let message_of (e : Expr.t) =
  match call e with
  | Some (Known.Decode_succeed, [ message ]) -> Some message
  | Some _ | None -> None

let handler (e : Expr.t) =
  match call e with
  | Some (Known.Normal, [ decoder ]) ->
      Option.fold ~none:(false, e) ~some:(fun message -> (true, message)) (message_of decoder)
  | Some _ | None -> (false, e)

let rec literal_list (e : Expr.t) =
  match e.expr with
  | Expr_list items -> Some items
  | Expr_cons { head; tail } ->
      Option.map (fun rest -> head :: rest) (literal_list tail)
  | Expr_ident _ | Expr_kernel _ | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _
  | Expr_if_then_else _ | Expr_record _ | Expr_record_update _ | Expr_apply _
  | Expr_pattern _ | Expr_accessor _ | Expr_access _ | Expr_record_extend _
  | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_lambda _
  | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_tuple _ | Expr_cast _ ->
      None
