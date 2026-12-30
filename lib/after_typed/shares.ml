type arities = int Data.Name.Map.t

let learn ~name arities declarations =
  let add arities (declaration : Optimized.Declaration.t) =
    let arity = Optimized.Declaration.arity declaration in
    if arity < Optimized.Type.arrows declaration.typ then Data.Name.Map.add (name declaration) arity arities else arities
  in
  List.fold_left add arities declarations

(** The functions in scope. *)
type callees = {
  short : arities;
  brief : Data.Name.Set.t;  (** Functions that call nothing unknown and never loop. *)
}

(** What evaluating an expression costs. *)
type cost =
  | Work
  | Ready of int  (** A value at once, and so is what it gives for this many more arguments. *)

(** What is known of the function at the head of a call. *)
type head = Brief | Arithmetic | Unknown

let rec cost callees (e : Optimized.Expr.t) =
  let ready = Ready (Optimized.Type.arrows e.typ) in
  let after parts rest =
    let works part = match cost callees part with Work -> true | Ready _ -> false in
    if List.exists works parts then Work else rest ()
  in
  let for_scalars (operands : Optimized.Expr.t list) =
    let scalar (operand : Optimized.Expr.t) = Option.is_some (Primitives.scalar (Optimized.Type.head operand.typ)) in
    if List.for_all scalar operands then ready else Work
  in
  let least branches =
    let lesser least branch =
      match (least, cost callees branch) with
      | Ready least, Ready branch -> Ready (Int.min least branch)
      | Work, _ | _, Work -> Work
    in
    List.fold_left lesser ready branches
  in
  let under bindings body =
    Option.fold ~none:Work ~some:(fun callees -> cost callees body) (bind callees bindings)
  in
  match e.expr with
  | Expr_lambda { params; body } -> begin
      let given = List.length params in
      match cost callees body with Work -> Ready given | Ready more -> Ready (given + more)
    end
  | Expr_ident name ->
      Option.fold ~none:ready ~some:(fun arity -> Ready arity) (Data.Name.Map.find_opt name callees.short)
  | Expr_kernel (Kernel_unary _ | Kernel_binary _) -> Work
  | Expr_binop { operands = left, right; _ } -> after [ left; right ] (fun () -> for_scalars [ left ])
  | Expr_apply _ ->
      let head, arguments = Optimized.Expr.spine e in
      let given = List.length arguments in
      let known =
        match Optimized.Expr.ident_of head with
        | Some name when Data.Name.Set.mem name callees.brief -> Brief
        | Some (Global { module_name; _ }) when String.equal module_name (Prelude.name Basics) -> Arithmetic
        | Some _ -> Unknown
        | None when Option.is_some (Optimized.Expr.record_extend_of head) -> Brief
        | None when Option.is_some (Optimized.Expr.dom_check_of head) -> Brief
        | None -> Unknown
      in
      after arguments (fun () ->
          match (Optimized.Expr.operator_application e, cost callees head, known) with
          | Some (_, left, _), _, _ -> for_scalars [ left ]
          | None, Ready taken, _ when given < taken -> Ready (taken - given)
          | None, Ready _, Brief -> ready
          | None, Ready _, Arithmetic -> for_scalars (e :: arguments)
          | None, Ready _, Unknown | None, Work, _ -> Work)
  | Expr_let { binding; body } -> under [ binding ] body
  | Expr_let_group { bindings; body } -> under (Non_empty_list.to_list bindings) body
  | Expr_if_then_else { if_exp; then_exp; else_exp } -> after [ if_exp ] (fun () -> least [ then_exp; else_exp ])
  | Expr_pattern { expr; pattern_data_items } ->
      let branch (case : Optimized.Expr.expr_pattern_case) = case.expr in
      after [ expr ] (fun () -> least (List.map branch pattern_data_items))
  | Expr_constr _ | Expr_record _ | Expr_record_update _ | Expr_accessor _ | Expr_access _ | Expr_record_extend _
  | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel (Kernel_value _) | Expr_char _ | Expr_string _
  | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
      after (Optimized.Expr.children e) (fun () -> ready)

and bind callees bindings =
  let add callees (binding : Optimized.Expr.expr_let_binding) =
    let body = binding.bind_body.body in
    match cost callees body with
    | Work -> None
    | Ready arity when arity < Optimized.Type.arrows body.typ ->
        Some { callees with short = Data.Name.Map.add (Optimized.Expr.let_name binding) arity callees.short }
    | Ready _ -> Some callees
  in
  List.fold_left (fun callees binding -> Option.bind callees (fun callees -> add callees binding)) (Some callees) bindings

let rec settle callees step =
  let result, grown = step callees in
  if Data.Name.Map.equal Int.equal callees.short grown.short then (callees, result) else settle grown step

let eta callees ~region ~bound ~missing (body : Optimized.Expr.t) : Optimized.Expr.expr_lambda =
  let free = match cost callees body with Work -> 0 | Ready more -> more in
  match List.take free missing with
  | [] -> { params = []; body }
  | extra ->
      let taken = Data.Name.Set.union bound (Optimized.Expr.free_variables ~bound body) in
      let extra = Optimized.Expr.with_fresh_names ~taken extra in
      let parameter (name, typ) : Optimized.Expr.expr_lambda_param = { name = Data.Located.at region name; typ } in
      let argument (name, typ) : Optimized.Expr.t = { typ; expr = Expr_ident (Data.Name.local name) } in
      { params = List.map parameter extra; body = Optimized.Expr.apply body (List.map argument extra) }

let missing ~given typ = Optimized.Type.parameters (Optimized.Type.result_after ~applied:given typ)

let rec saturate_lambdas callees (e : Optimized.Expr.t) : Optimized.Expr.t =
  let bound_value callees ({ bind_body } : Optimized.Expr.expr_let_binding) : Optimized.Expr.expr_let_binding =
    { bind_body = { bind_body with body = saturate_lambdas callees bind_body.body } }
  in
  let with_bound callees bindings = Option.value (bind callees bindings) ~default:callees in
  match e.expr with
  | Expr_let { binding; body } ->
      let binding = bound_value callees binding in
      { e with expr = Expr_let { binding; body = saturate_lambdas (with_bound callees [ binding ]) body } }
  | Expr_let_group { bindings; body } ->
      let callees, bindings =
        settle callees (fun callees ->
            let bindings = Non_empty_list.map bindings ~f:(bound_value callees) in
            (bindings, with_bound callees (Non_empty_list.to_list bindings)))
      in
      { e with expr = Expr_let_group { bindings; body = saturate_lambdas callees body } }
  | Expr_lambda { params = first :: _ as params; body } ->
      let extra =
        eta callees ~region:first.name.region
          ~bound:(Optimized.Expr.bound_by_lambda params)
          ~missing:(missing ~given:(List.length params) e.typ)
          (saturate_lambdas callees body)
      in
      { e with expr = Expr_lambda { extra with params = params @ extra.params } }
  | Expr_lambda { params = []; _ } | Expr_constr _ | Expr_binop _ | Expr_if_then_else _ | Expr_record _
  | Expr_record_update _ | Expr_apply _ | Expr_ident _ | Expr_pattern _ | Expr_accessor _ | Expr_access _
  | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel _ | Expr_char _
  | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
      Optimized.Expr.map_children e ~f:(saturate_lambdas callees)

let saturate ~arities declarations =
  let names = Data.Name.Set.of_list (List.map Optimized.Declaration.name_of declarations) in
  let whole callees (declaration : Optimized.Declaration.t) =
    let body = saturate_lambdas callees (Optimized.Expr.merge_nested_lambdas declaration.body) in
    let declaration = Optimized.Declaration.merge_lambdas { declaration with body } in
    Optimized.Declaration.absorb declaration
      (eta callees ~region:declaration.name.region
         ~bound:(Optimized.Declaration.bound declaration)
         ~missing:(missing ~given:(Optimized.Declaration.arity declaration) declaration.typ)
         declaration.body)
  in
  let with_short callees group = { callees with short = learn ~name:Optimized.Declaration.name_of callees.short group } in
  let component callees = function
    | Data.Components.Cyclic group ->
        settle callees (fun callees ->
            let group = List.map (whole callees) group in
            (group, with_short callees group))
    | Data.Components.Acyclic declaration ->
        let declaration = whole callees declaration in
        let callees = with_short callees [ declaration ] in
        let brief =
          match cost callees declaration.body with
          | Work -> callees.brief
          | Ready _ -> Data.Name.Set.add (Optimized.Declaration.name_of declaration) callees.brief
        in
        ({ callees with brief }, [ declaration ])
  in
  let _, components =
    Data.Components.of_graph declarations ~name:Optimized.Declaration.name_of ~depends_on:(fun declaration ->
        Data.Name.Set.inter (Optimized.Declaration.free declaration) names)
    |> List.fold_left_map component { short = arities; brief = Data.Name.Set.empty }
  in
  let named declaration = (Optimized.Declaration.name_of declaration, declaration) in
  let found = Data.Name.Map.of_list (List.map named (List.concat components)) in
  List.map (fun declaration -> Data.Name.Map.find (Optimized.Declaration.name_of declaration) found) declarations
