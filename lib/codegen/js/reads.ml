open Ppx_compare_lib.Builtin

module Read = struct
  (** The fields that lead from a name to the part that is read. No fields mean all of it. *)
  type t = { root : Data.Name.t; fields : string list } [@@deriving equal]

  let whole root = { root; fields = [] }
  let field read name = { read with fields = read.fields @ [ name ] }

  let covers read other =
    let rec leads fields others =
      match (fields, others) with
      | [], _ -> true
      | field :: fields, other :: others -> String.equal field other && leads fields others
      | _ :: _, [] -> false
    in
    Data.Name.equal read.root other.root && leads read.fields other.fields
end

(** What a local name stands for: a part of something in scope, or a value made on the way. *)
type meaning = Part of Read.t | Made

(** A parameter of a declared function that is given a part of something in scope. *)
type visit = { callee : Data.Name.t; at : int; given : Read.t }

type t = { reads : Read.t list; visits : visit list }

let rec part ~meanings (e : Optimized.Expr.t) =
  match e.expr with
  | Expr_ident name ->
      Option.bind (Data.Name.Map.find_opt name meanings) (function Part read -> Some read | Made -> None)
  | Expr_access { expr; field } ->
      Option.map (fun read -> Read.field read (Data.Located.unwrap field)) (part ~meanings expr)
  | Expr_cast held -> part ~meanings held
  | Expr_kernel _ | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
  | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_pattern _ | Expr_accessor _
  | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_lambda _
  | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ ->
      None

let of_expression ~declared ~meanings (e : Optimized.Expr.t) =
  let read found one =
    if List.exists (fun held -> Read.covers held one) found.reads then found
    else { found with reads = one :: List.filter (fun held -> not (Read.covers one held)) found.reads }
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
            (fun meanings field -> Data.Name.Map.add (Data.Name.local field) (Part (Read.field given field)) meanings)
            meanings fields )
    | P_T_tuple _ | P_T_list _ | P_T_cons _ | P_T_chr _ | P_T_str _ | P_T_int _ | P_T_ctor _ ->
        (read found given, shadow meanings (Optimized.Pattern.bound pattern))
  in
  let rec collect meanings found (e : Optimized.Expr.t) =
    let below () =
      List.fold_left
        (fun found (binders, child) -> collect (shadow meanings binders) found child)
        found (Optimized.Expr.scoped_children e)
    in
    match (part ~meanings e, e.expr) with
    | Some one, _ -> read found one
    | None, Expr_apply _ -> begin
        let fn, arguments = Optimized.Expr.spine e in
        let known name = if Data.Name.Map.mem name meanings then None else declared name in
        match Option.bind (Optimized.Expr.ident_of fn) known with
        | Some decl -> called meanings found decl arguments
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
  and called meanings found decl arguments =
    let decl = Optimized.Declaration.merge_lambdas decl in
    let callee = Optimized.Declaration.name_of decl in
    let taken = List.length decl.params in
    let visit found at given =
      let before = List.filter (fun one -> Data.Name.equal one.callee callee && Int.equal one.at at) found.visits in
      if List.exists (fun one -> Read.equal one.given given) before then found
      else if List.exists (fun one -> Read.covers one.given given) before then read found given
      else
        let meaning index (param : Optimized.Declaration.param) =
          (Data.Name.local (Data.Located.unwrap param.name), if Int.equal index at then Part given else Made)
        in
        collect
          (Data.Name.Map.of_list (List.mapi meaning decl.params))
          { found with visits = { callee; at; given } :: found.visits }
          decl.body
    in
    List.mapi (fun at argument -> (at, argument)) arguments
    |> List.fold_left
         (fun found (at, argument) ->
           match part ~meanings argument with
           | Some given when at < taken -> visit found at given
           | Some _ | None -> collect meanings found argument)
         found
  in
  List.rev (collect meanings { reads = []; visits = [] } e).reads
