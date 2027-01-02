type kind = Keyed | By_place

(** A declaration that can be written out where it is used. *)
type recipe = Constant of { body : Optimized.Expr.t; free : Data.Name.Set.t } | Step of Gather.step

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
  let recipe (decl : Optimized.Declaration.t) =
    match Gather.step_of decl with
    | Some step -> Some (Step step)
    | None when List.is_empty decl.params && ready decl.body ->
        Some (Constant { body = decl.body; free = Optimized.Declaration.free decl })
    | None -> None
  in
  let recipes = Data.Name.Map.filter_map (fun _ decl -> recipe decl) own in
  let copied = 40 in
  let weights = Hashtbl.create 64 in
  let rec weight (e : Optimized.Expr.t) =
    let within = Option.fold ~none:0 ~some:weight_of (Optimized.Expr.ident_of e) in
    List.fold_left (fun total child -> total + weight child) (1 + within) (Optimized.Expr.children e)
  and weight_of name =
    let weigh recipe =
      Hashtbl.replace weights name (copied + 1);
      let whole = weight (match recipe with Constant { body; _ } -> body | Step { row; _ } -> row) in
      let found = Int.min whole (copied + 1) in
      Hashtbl.replace weights name found;
      found
    in
    match Hashtbl.find_opt weights name with
    | Some found -> found
    | None -> Option.fold ~none:0 ~some:weigh (Data.Name.Map.find_opt name recipes)
  in
  let recipe_of name =
    let once = Option.equal Int.equal (Some 1) (Data.Name.Map.find_opt name uses) in
    if once || weight_of name <= copied then Data.Name.Map.find_opt name recipes else None
  in
  let step name = match recipe_of name with Some (Step step) -> Some step | Some (Constant _) | None -> None in
  let constant ~bound (e : Optimized.Expr.t) =
    Option.bind (Optimized.Expr.ident_of e) (fun name ->
        match recipe_of name with
        | Some (Constant { body; free }) when Data.Name.Set.disjoint bound (Data.Name.Set.add name free) ->
            Some (name, body)
        | Some (Constant _ | Step _) | None -> None)
  in
  let kind_of head =
    match Html_calls.known head with
    | Some Html_calls.Known.(Node | Node_ns) -> Some By_place
    | Some Html_calls.Known.(Keyed_node | Keyed_node_ns) -> Some Keyed
    | Some _ | None -> None
  in
  let rec arrange ~bound (e : Optimized.Expr.t) =
    let inside ~bound (e : Optimized.Expr.t) =
      Optimized.Expr.map_scoped e ~f:(fun ~binders child -> arrange ~bound:(Data.Name.Set.union bound binders) child)
    in
    let unfold ~wanted ~bound e =
      match constant ~bound e with
      | Some (name, body) when wanted body -> (Data.Name.Set.add name bound, body)
      | Some _ | None -> (bound, e)
    in
    let list ~visit e =
      let bound, list = unfold ~wanted:(fun body -> Option.is_some (Html_calls.literal_list body)) ~bound e in
      let item e =
        let bound, e = unfold ~wanted:(fun body -> Option.is_some (Html_calls.call body)) ~bound e in
        visit ~bound e
      in
      Option.map
        (fun items -> { list with Optimized.Expr.expr = Expr_list (List.map item items) })
        (Html_calls.literal_list list)
    in
    let rows e =
      match Gather.map_of ~step ~own ~imported ~bound e with
      | Some { map; bound } -> inside ~bound map
      | None -> inside ~bound e
    in
    let head, arguments = Optimized.Expr.spine e in
    let element =
      match (kind_of head, List.rev arguments) with
      | Some kind, children :: attributes :: (_ :: _ as names)
        when List.for_all (fun name -> Option.is_some (Html_calls.literal_string name)) names ->
          Option.map
            (fun attributes ->
              let fixed = match kind with Keyed -> None | By_place -> list ~visit:arrange children in
              let children = match fixed with Some items -> items | None -> rows children in
              Optimized.Expr.apply head (List.rev names @ [ attributes; children ]))
            (list ~visit:inside attributes)
      | (Some _ | None), _ -> None
    in
    match element with Some element -> element | None -> inside ~bound e
  in
  List.map
    (fun (decl : Optimized.Declaration.t) ->
      { decl with body = arrange ~bound:(Optimized.Declaration.bound decl) decl.body })
    decls
