type kind = Keyed | By_place

(** Where an element keeps its attributes and its children. *)
type element = { kind : kind; before : Optimized.Expr.t list; attributes : Optimized.Expr.t; children : Optimized.Expr.t }

let declarations ~imported decls =
  let own = Data.Name.Map.of_list (List.map (fun decl -> (Optimized.Declaration.name_of decl, decl)) decls) in
  let uses =
    let rec count found (e : Optimized.Expr.t) =
      let found =
        Option.fold ~none:found
          ~some:(fun name -> Data.Name.Map.update name (fun held -> Some (1 + Option.value ~default:0 held)) found)
          (Optimized.Expr.ident_of e)
      in
      List.fold_left count found (Optimized.Expr.children e)
    in
    List.fold_left (fun found (decl : Optimized.Declaration.t) -> count found decl.body) Data.Name.Map.empty decls
  in
  let constant ~bound (e : Optimized.Expr.t) =
    let rec ready (e : Optimized.Expr.t) =
      match e.expr with
      | Expr_apply _ ->
          Option.is_some (Html_calls.literal_string e)
          || Option.is_some (Html_calls.call e)
             && List.for_all ready (snd (Optimized.Expr.spine e))
      | Expr_ident _ | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_unit
      | Expr_record_empty | Expr_accessor _
      | Expr_kernel (Kernel_value _) ->
          true
      | Expr_constr _ | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
          List.for_all ready (Optimized.Expr.children e)
      | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _ | Expr_record _ | Expr_record_update _
      | Expr_pattern _ | Expr_access _ | Expr_record_extend _ | Expr_record_select _
      | Expr_kernel (Kernel_unary _ | Kernel_binary _) ->
          false
    in
    let rec size (e : Optimized.Expr.t) =
      List.fold_left (fun total child -> total + size child) 1 (Optimized.Expr.children e)
    in
    let worth name body =
      Option.equal Int.equal (Some 1) (Data.Name.Map.find_opt name uses) || size body <= 40
    in
    Option.bind (Optimized.Expr.ident_of e) (fun name ->
        if Data.Name.Set.mem name bound then None
        else
          Option.bind (Data.Name.Map.find_opt name own) (fun (decl : Optimized.Declaration.t) ->
              let free = Optimized.Expr.free_variables ~bound:Data.Name.Set.empty decl.body in
              let clear = Data.Name.Set.disjoint bound free in
              if List.is_empty decl.params && clear && ready decl.body && worth name decl.body then
                Some (name, decl.body)
              else None))
  in
  let element_of (e : Optimized.Expr.t) =
    let head, arguments = Optimized.Expr.spine e in
    let kind =
      match Html_calls.known head with
      | Some Html_calls.Known.(Node | Node_ns) -> Some By_place
      | Some Html_calls.Known.(Keyed_node | Keyed_node_ns) -> Some Keyed
      | Some _ | None -> None
    in
    match (kind, List.rev arguments) with
    | Some kind, children :: attributes :: (_ :: _ as names)
      when List.for_all (fun name -> Option.is_some (Html_calls.literal_string name)) names ->
        Some (head, { kind; before = List.rev names; attributes; children })
    | (Some _ | None), _ -> None
  in
  let rec arrange ~bound (e : Optimized.Expr.t) =
    let inside ~bound (e : Optimized.Expr.t) =
      Optimized.Expr.map_scoped e ~f:(fun ~binders child -> arrange ~bound:(Data.Name.Set.union bound binders) child)
    in
    let opened ~bound ~wanted (e : Optimized.Expr.t) =
      match constant ~bound e with
      | Some (name, body) when wanted body -> (Data.Name.Set.add name bound, body)
      | Some _ | None -> (bound, e)
    in
    let listed ~item (bound, (list : Optimized.Expr.t)) =
      Option.map
        (fun items -> { list with expr = Expr_list (List.map (item ~bound) items) })
        (Html_calls.literal_list list)
    in
    let literal (e : Optimized.Expr.t) = Option.is_some (Html_calls.literal_list e) in
    let attribute ~bound item =
      let bound, item = opened ~bound ~wanted:(fun body -> Option.is_some (Html_calls.call body)) item in
      inside ~bound item
    in
    let child ~bound item =
      let shown body = Option.is_some (Html_calls.call body) in
      let bound, item = opened ~bound ~wanted:shown item in
      arrange ~bound item
    in
    let filled (head, { kind; before; attributes; children }) =
      let children () =
        let fixed =
          match kind with
          | Keyed -> None
          | By_place -> listed ~item:child (opened ~bound ~wanted:literal children)
        in
        match fixed with
        | Some items -> items
        | None -> inside ~bound (Option.value (Gather.map_of ~own ~imported ~bound children) ~default:children)
      in
      Option.map
        (fun attributes -> Optimized.Expr.apply head (before @ [ attributes; children () ]))
        (listed ~item:attribute (opened ~bound ~wanted:literal attributes))
    in
    match Option.bind (element_of e) filled with
    | Some element -> element
    | None -> inside ~bound e
  in
  List.map
    (fun (decl : Optimized.Declaration.t) ->
      { decl with body = arrange ~bound:(Optimized.Declaration.bound decl) decl.body })
    decls
