module J = Ast
module O = Optimized
module Scope = Data.Name.Map

let locals_of env (holes : Blocks.hole list) =
  let js_of name =
    match Env.jid_env env name with J.Identifier js -> Some js | _ -> None
  in
  let free =
    List.fold_left
      (fun seen (hole : Blocks.hole) ->
        Data.Name.Set.union seen (O.Expr.free_variables ~bound:Data.Name.Set.empty hole.value))
      Data.Name.Set.empty holes
  in
  Data.Name.Set.elements free
  |> List.filter_map (fun found ->
         if Scope.mem found env.Env.scope then
           Option.map (fun js -> (found, js)) (js_of found)
         else None)

(** A list that is kept until one of the parts that it is made from changes. *)
type keep = { parts : Blocks.Guard.watched; at : int }

let dependency index = J.at_index (Names.field (Names.local Block_state) Deps) index

let watch env ~at (watched : Blocks.Guard.watched) body =
  let when_stale (values : J.expr Non_empty_list.t) =
    let stale index value = J.binary J.StrictNotEqual (dependency (at + index)) value in
    let remember index value = J.ExprStmt (J.Assignment { left = dependency (at + index); right = value }) in
    let (first :: rest) = Non_empty_list.mapi ~f:stale values in
    [
      J.If
        {
          test = List.fold_left (J.binary J.Or) first rest;
          consequent = List.mapi remember (Non_empty_list.to_list values) @ body;
          alternate = None;
        };
    ]
  in
  let value part =
    List.fold_left J.member (Env.jid_env env (After_typed.Reads.Part.root part)) (After_typed.Reads.Part.fields part)
  in
  match watched with
  | Once -> when_stale [ J.bool true ]
  | On parts -> when_stale (Non_empty_list.map ~f:value parts)

let emit_rows ~emit_value ~emit_values env ~keep ({ mapping; row; items } : Blocks.mapped) =
  let arity name = Names.arity_of env.Env.names name in
  let fn, arguments = Blocks.row_call ~arity ~mapping row in
  let statements, values =
    match keep with
    | None -> emit_values env ((fn :: arguments) @ [ items ])
    | Some { parts; at } ->
        let held = dependency (at + Blocks.Guard.watched_width parts) in
        let sources, list = emit_value env items in
        let statements, called = emit_values env (fn :: arguments) in
        let store = J.ExprStmt (J.Assignment { left = held; right = list }) in
        (watch env ~at parts (sources @ [ store ]) @ statements, called @ [ held ])
  in
  let aimed table name =
    let noted declaration =
      match
        Aims.of_declaration
          ~declared:(fun name -> Scope.find_opt name env.Env.declared)
          ~in_place:(Instances.compared_in_place env.Env.instances) ~mapping declaration
      with
      | [] -> None
      | found -> Some (Forms.aim table ~fn:name ~mapping (J.Array (List.map (Aims.expression ~emit:emit_value env) found)))
    in
    Option.fold
      ~none:(Option.bind (Scope.find_opt name env.Env.declared) noted)
      ~some:Option.some
      (Forms.aim_for table ~fn:name ~mapping)
  in
  let aims =
    Option.bind env.Env.forms (fun table -> Option.bind (O.Expr.ident_of fn) (aimed table))
    |> Option.fold ~none:[] ~some:(fun name -> [ J.Identifier name ])
  in
  match values with
  | made :: rest ->
      let given = List.length rest - 1 in
      let front = List.filteri (fun index _ -> index < given) rest in
      let last = List.filteri (fun index _ -> index = given) rest in
      let called = (made :: J.Array front :: last) in
      (statements, J.Array (called @ aims))
  | [] -> (statements, J.Array [])

let emit_hole ~emit_value ~emit_values env ~keep (hole : Blocks.hole) =
  match (hole.kind, Blocks.map_call hole.value) with
  | Rows _, Some mapped -> emit_rows ~emit_value ~emit_values env ~keep mapped
  | (Rows _ | Text | Attribute | Attributes | Slot _ | Event _ | Children _ | Subtree), (Some _ | None) ->
      emit_value env hole.value

let emit_step ~emit_value ~emit_values env ({ guard; at; bodies } : (int * keep option * Blocks.hole) Blocks.Guard.step) =
  let refreshed (index, keep, hole) =
    let statements, value = emit_hole ~emit_value ~emit_values env ~keep hole in
    statements @ [ J.ExprStmt (J.call (Names.local Put) [ Names.local Block_state; J.int index; value ]) ]
  in
  let body = List.concat_map refreshed (Non_empty_list.to_list bodies) in
  match guard with Always -> body | Watch watched -> watch env ~at watched body

let refresher_of ~emit_value ~emit_values env locals steps =
  let carrier = Names.local Carrier in
  let unpack index (_, js) =
    J.ConstDecl { name = js; init = J.member carrier (Runtime.Family.member Carried index) }
  in
  let body = List.concat_map (emit_step ~emit_value ~emit_values env) steps in
  J.Arrow
    {
      params = [ Runtime.Local.to_string Block_state; Runtime.Local.to_string Put; Runtime.Local.to_string Carrier ];
      body = J.ArrowBlock (List.mapi unpack locals @ body);
    }

let emit ~emit_value ~emit_values env (e : O.Expr.t) : (J.stmt list * J.expr) option =
  let shape table (form, holes) =
    let meanings = Scope.mapi (fun name _ -> After_typed.Reads.Part (After_typed.Reads.Part.whole name)) env.Env.scope in
    let guard = Blocks.Guard.of_expression ~summaries:(Lazy.force env.Env.summaries) ~meanings in
    let guards = List.map (fun (hole : Blocks.hole) -> guard hole.value) holes in
    let own = Blocks.Guard.slots (Blocks.Guard.steps (List.map (fun guard -> (guard, ())) guards)) in
    let keep slots (whole, (hole : Blocks.hole)) =
      let parts = Option.map (fun ({ items; _ } : Blocks.mapped) -> guard items) (Blocks.map_call hole.value) in
      match (hole.kind, parts) with
      | Rows _, Some (Watch parts as own) when not (Blocks.Guard.equal own whole) ->
          (slots + Blocks.Guard.watched_width parts + 1, Some { parts; at = slots })
      | (Rows _ | Text | Attribute | Attributes | Slot _ | Event _ | Children _ | Subtree), (Some _ | None) ->
          (slots, None)
    in
    let slots, keeps = List.fold_left_map keep own (List.combine guards holes) in
    let steps =
      List.combine guards (List.mapi (fun index (keep, hole) -> (index, keep, hole)) (List.combine keeps holes))
      |> Blocks.Guard.steps
    in
    let name = Forms.name table (Forms.of_form ~guards:slots form holes) in
    let locals = locals_of env holes in
    let refresher =
      Forms.refresher table (refresher_of ~emit_value ~emit_values env locals steps)
    in
    let carried =
      List.mapi (fun index (found, _) -> J.Field (Runtime.Family.member Carried index, Env.jid_env env found)) locals
    in
    ( [],
      J.Object
        ([
           J.Field (Runtime.Field.to_string Tag, J.string Runtime.block);
           Forms.field Form (J.Identifier name);
           Forms.field Refresh (J.Identifier refresher);
         ]
        @ carried) )
  in
  Option.bind env.Env.forms (fun table ->
      let declared name =
        if Scope.mem name env.Env.scope then None else Scope.find_opt name env.Env.declared
      in
      Option.map (shape table) (Blocks.of_expression ~declared e))
