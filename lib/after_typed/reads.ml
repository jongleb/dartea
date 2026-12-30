open Ppx_compare_lib.Builtin
module Fields = Map.Make (String)

module Part = struct
  (** The last field comes first. *)
  type t = { root : Data.Name.t; inward : string list } [@@deriving equal]

  let whole root = { root; inward = [] }
  let root part = part.root
  let fields part = List.rev part.inward
  let field part name = { part with inward = name :: part.inward }
end

(** What is read of one value. *)
type extent = Whole | Only of extent Fields.t [@@deriving equal]

let nothing = Only Fields.empty

let rec union one other =
  match (one, other) with
  | Whole, _ | _, Whole -> Whole
  | Only one, Only other -> Only (Fields.union (fun _ one other -> Some (union one other)) one other)

let rec parts part extent =
  match extent with
  | Whole -> [ part ]
  | Only inner -> List.concat_map (fun (name, extent) -> parts (Part.field part name) extent) (Fields.bindings inner)

type meaning = Part of Part.t | Made

(** One extent for every parameter. *)
type summary =
  | Settled of extent list
  | Provisional of extent list  (** The function belongs to a recursive group that is still being worked out. *)

type summaries = summary Data.Name.Map.t

let unknown = Data.Name.Map.empty

let rec part ~meanings (e : Optimized.Expr.t) =
  match e.expr with
  | Expr_ident name ->
      Option.bind (Data.Name.Map.find_opt name meanings) (function Part part -> Some part | Made -> None)
  | Expr_access { expr; field } ->
      Option.map (fun held -> Part.field held (Data.Located.unwrap field)) (part ~meanings expr)
  | Expr_cast held -> part ~meanings held
  | Expr_kernel _ | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
  | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_pattern _ | Expr_accessor _
  | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_lambda _
  | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ ->
      None

let extents ~summaries ~meanings e =
  let read found (part : Part.t) extent =
    let extent = List.fold_left (fun extent field -> Only (Fields.singleton field extent)) extent part.inward in
    Data.Name.Map.update part.root
      (fun held -> Some (Option.fold ~none:extent ~some:(union extent) held))
      found
  in
  let shadow meanings names = Data.Name.Set.fold (fun name -> Data.Name.Map.add name Made) names meanings in
  let rec opened given (pattern : Optimized.Pattern.t) (found, meanings) =
    match pattern.pattern with
    | P_T_anything | P_T_unit -> (found, meanings)
    | P_T_var name -> (found, Data.Name.Map.add (Data.Name.local name) (Part given) meanings)
    | P_T_alias (inner, name) ->
        opened given inner (found, Data.Name.Map.add (Data.Name.local name) (Part given) meanings)
    | P_T_record fields ->
        ( found,
          List.fold_left
            (fun meanings field -> Data.Name.Map.add (Data.Name.local field) (Part (Part.field given field)) meanings)
            meanings fields )
    | P_T_tuple _ | P_T_list _ | P_T_cons _ | P_T_chr _ | P_T_str _ | P_T_int _ | P_T_ctor _ ->
        (read found given Whole, shadow meanings (Optimized.Pattern.bound pattern))
  in
  let rec collect meanings found (e : Optimized.Expr.t) =
    let below () =
      List.fold_left
        (fun found (binders, child) -> collect (shadow meanings binders) found child)
        found (Optimized.Expr.scoped_children e)
    in
    match (part ~meanings e, e.expr) with
    | Some one, _ -> read found one Whole
    | None, Expr_apply _ -> begin
        let fn, arguments = Optimized.Expr.spine e in
        let known name = if Data.Name.Map.mem name meanings then None else Data.Name.Map.find_opt name summaries in
        match Option.bind (Optimized.Expr.ident_of fn) known with
        | Some summary -> called meanings summary found arguments
        | None -> below ()
      end
    | None, Expr_let { binding; body } -> begin
        match part ~meanings binding.bind_body.body with
        | Some one -> collect (Data.Name.Map.add (Optimized.Expr.let_name binding) (Part one) meanings) found body
        | None -> below ()
      end
    | None, Expr_pattern { expr; pattern_data_items } -> begin
        match part ~meanings expr with
        | Some given ->
            List.fold_left
              (fun found (case : Optimized.Expr.expr_pattern_case) ->
                let found, meanings = opened given case.pattern (found, meanings) in
                collect meanings found case.expr)
              found pattern_data_items
        | None -> below ()
      end
    | None, _ -> below ()
  and called meanings summary found arguments =
    let extents = match summary with Settled extents | Provisional extents -> extents in
    let given found (at, argument) =
      match (part ~meanings argument, List.nth_opt extents at, summary) with
      | Some ({ inward = _ :: _; _ } as part), Some _, Provisional _ -> read found part Whole
      | Some part, Some extent, (Settled _ | Provisional _) -> read found part extent
      | Some _, None, _ | None, _, _ -> collect meanings found argument
    in
    List.fold_left given found (List.mapi (fun at argument -> (at, argument)) arguments)
  in
  collect meanings Data.Name.Map.empty e

let of_expression ~summaries ~meanings e =
  extents ~summaries ~meanings e |> Data.Name.Map.bindings
  |> List.concat_map (fun (root, extent) -> parts (Part.whole root) extent)

let limit = 4

let summaries declarations =
  let name = Optimized.Declaration.name_of in
  let summary known declaration =
    let parameters = Optimized.Declaration.parameters declaration in
    let meanings = Data.Name.Map.of_list (List.map (fun one -> (one, Part (Part.whole one))) parameters) in
    let found = extents ~summaries:known ~meanings declaration.body in
    List.map (fun one -> Option.value ~default:nothing (Data.Name.Map.find_opt one found)) parameters
  in
  let widened extent =
    if List.compare_length_with (parts (Part.whole (Data.Name.local "")) extent) limit > 0 then Whole else extent
  in
  let settled known declaration extents = Data.Name.Map.add (name declaration) (Settled (List.map widened extents)) known in
  let rec worked_out known group extents =
    let provisional known declaration extents = Data.Name.Map.add (name declaration) (Provisional extents) known in
    let next = List.map (summary (List.fold_left2 provisional known group extents)) group in
    if List.equal (List.equal equal_extent) extents next then extents else worked_out known group next
  in
  let add known (component : Optimized.Declaration.t Data.Components.component) =
    match component with
    | Acyclic declaration -> settled known declaration (summary known declaration)
    | Cyclic group ->
        let untouched declaration = List.map (Fun.const nothing) (Optimized.Declaration.parameters declaration) in
        List.fold_left2 settled known group (worked_out known group (List.map untouched group))
  in
  List.map Optimized.Declaration.merge_lambdas declarations
  |> Data.Components.of_graph ~name ~depends_on:Optimized.Declaration.free
  |> List.fold_left add unknown
