module Names = Data.Name.Set
module Binders = Map.Make (String)

type binders = {
  names : Data.Region.t Binders.t;
  repeated : Data.Region.t Binders.t;
}

let nothing_bound = { names = Binders.empty; repeated = Binders.empty }

let bound_by_name ~region name =
  { names = Binders.singleton name region; repeated = Binders.empty }

let both_hold left right = Binders.filter (fun name _ -> Binders.mem name left) right

let either_holds left right = Binders.union (fun _ one _ -> Some one) left right

let alongside left right =
  {
    names = either_holds left.names right.names;
    repeated =
      either_holds
        (both_hold left.names right.names)
        (either_holds left.repeated right.repeated);
  }

let locals binders =
  Binders.fold (fun name _ known -> Names.add (Data.Name.local name) known) binders.names Names.empty

let union_map f items =
  List.fold_left (fun known item -> alongside known (f item)) nothing_bound items

let rec bound_by_pattern (p : Canonical.Pattern.t) : binders =
  let region = p.region in
  match p.thing with
  | P_var name -> bound_by_name ~region name
  | P_record fields -> union_map (bound_by_name ~region) fields
  | P_tuple items | P_list items -> union_map bound_by_pattern items
  | P_cons (head, tail) ->
      alongside (bound_by_pattern head) (bound_by_pattern tail)
  | P_alias (inner, name) ->
      alongside (bound_by_pattern inner) (bound_by_name ~region name)
  | P_ctor (_, arguments) -> union_map bound_by_pattern arguments
  | P_anything | P_unit | P_chr _ | P_str _ | P_int _ -> nothing_bound

let bound_by_parameters (params : string Data.Located.t list) : binders =
  union_map
    (fun (param : string Data.Located.t) ->
      bound_by_name ~region:param.region param.thing)
    params

(** The definitions of one [let], which all see each other. *)
module Block = struct
  type step =
    | Named of Canonical.Expr.expr_let_binding
    | Together of Canonical.Expr.expr_let_binding Non_empty_list.t
    | Destructured of { pattern : Canonical.Pattern.t; value : Canonical.Expr.t }

  type link = { region : Data.Region.t; step : step }
  type t = { block : Data.Region.t; links : link list; result : Canonical.Expr.t }

  let of_expression (written : Canonical.Expr.t) =
    let step_of (e : Canonical.Expr.t) =
      match e.thing with
      | Canonical.Expr.Expr_let { binding; body; block } -> Some (block, Named binding, body)
      | Expr_let_group { bindings; body; block } -> Some (block, Together bindings, body)
      | Expr_let_pattern { pattern; value; body; block } -> Some (block, Destructured { pattern; value }, body)
      | _ -> None
    in
    let rec links_within within (e : Canonical.Expr.t) =
      match step_of e with
      | Some (block, step, body) when Data.Region.equal block within ->
          let links, result = links_within within body in
          ({ region = e.region; step } :: links, result)
      | Some _ | None -> ([], e)
    in
    Option.map
      (fun (block, _, _) ->
        let links, result = links_within block written in
        { block; links; result })
      (step_of written)

  let expression { block; links; result } =
    List.fold_right
      (fun { region; step } body ->
        Data.Located.at region
          begin
            match step with
            | Named binding -> Canonical.Expr.Expr_let { binding; body; block }
            | Together bindings -> Expr_let_group { bindings; body; block }
            | Destructured { pattern; value } -> Expr_let_pattern { pattern; value; body; block }
          end)
      links result

  let bound { step; _ } =
    let named (binding : Canonical.Expr.expr_let_binding) =
      let name = binding.bind_body.name in
      bound_by_name ~region:name.region name.thing
    in
    match step with
    | Named binding -> named binding
    | Together bindings -> union_map named (Non_empty_list.to_list bindings)
    | Destructured { pattern; _ } -> bound_by_pattern pattern

  let values { step; _ } =
    match step with
    | Named binding -> [ binding.bind_body.body ]
    | Together bindings ->
        List.map
          (fun (binding : Canonical.Expr.expr_let_binding) -> binding.bind_body.body)
          (Non_empty_list.to_list bindings)
    | Destructured { value; _ } -> [ value ]

  let functions { step; _ } =
    match step with
    | Named ({ bind_body = { body = { thing = Expr_lambda _; _ }; _ }; _ } as binding) -> Some [ binding ]
    | Together bindings -> Some (Non_empty_list.to_list bindings)
    | Named _ | Destructured _ -> None
end

module type VISITOR = sig
  type 'a t
  type scope

  val return : 'a -> 'a t
  val map : 'a t -> f:('a -> 'b) -> 'b t
  val both : 'a t -> 'b t -> ('a * 'b) t
  val bind_scope : scope -> binders -> (scope -> 'a t) -> 'a t
  val reference : scope -> Data.Name.t Data.Located.t -> Canonical.Expr.t t
  val constructor : scope -> Data.Name.t Data.Located.t -> Data.Name.t t
  val type_reference :
    scope -> parameters:Canonical.Typedef.Impl.t list -> Data.Name.t Data.Located.t -> Data.Name.t t
  val within_lambda : 'a t -> 'a t
  val definition :
    pending:Names.t -> written:Canonical.Expr.t -> Canonical.Expr.t t -> Canonical.Expr.t t
  val arrange : Canonical.Expr.t -> Canonical.Expr.t
end

module Traversal (V : VISITOR) = struct
  let ( let+ ) value f = V.map value ~f
  let ( and+ ) = V.both

  let each items ~f =
    List.fold_right
      (fun item rest ->
        let+ item = f item and+ rest = rest in
        item :: rest)
      items (V.return [])

  let optional item ~f =
    Option.fold item ~none:(V.return None) ~some:(fun item -> V.map (f item) ~f:Option.some)

  let rec pattern scope (p : Canonical.Pattern.t) : Canonical.Pattern.t V.t =
    let open Canonical.Pattern in
    let same kind = Data.Located.at p.region kind in
    match p.thing with
    | P_ctor (name, arguments) ->
        let+ ctor = V.constructor scope (Data.Located.at p.region name)
        and+ arguments = each arguments ~f:(pattern scope) in
        same (P_ctor (ctor, arguments))
    | P_tuple items ->
        let+ items = each items ~f:(pattern scope) in
        same (P_tuple items)
    | P_list items ->
        let+ items = each items ~f:(pattern scope) in
        same (P_list items)
    | P_cons (head, tail) ->
        let+ head = pattern scope head and+ tail = pattern scope tail in
        same (P_cons (head, tail))
    | P_alias (inner, name) ->
        let+ inner = pattern scope inner in
        same (P_alias (inner, name))
    | (P_anything | P_var _ | P_record _ | P_unit | P_chr _ | P_str _ | P_int _)
      as leaf ->
        V.return (same leaf)

  let rec type_expression scope (t : Canonical.Typedef.Impl.t) :
      Canonical.Typedef.Impl.t V.t =
    let open Canonical.Typedef in
    let+ parameters = each t.parameters ~f:(type_expression scope)
    and+ body =
      match t.body with
      | Kind.Tkind_concrete written ->
          let+ name = V.type_reference scope ~parameters:t.parameters written in
          Kind.Tkind_concrete (Data.Located.at written.region name)
      | Kind.Tkind_record { values; row_type } ->
          let row (row : Type_record_row.t) =
            let+ body = type_expression scope row.body in
            { row with Type_record_row.body }
          in
          let+ values = each values ~f:row in
          Kind.Tkind_record { values; row_type }
      | Kind.Tkind_tuple items ->
          let+ items = each items ~f:(type_expression scope) in
          Kind.Tkind_tuple items
      | Kind.Tkind_function { arguments; result } ->
          let+ arguments = each arguments ~f:(type_expression scope)
          and+ result = type_expression scope result in
          Kind.Tkind_function { arguments; result }
      | (Kind.Tkind_var _ | Kind.Tkind_unit) as leaf -> V.return leaf
    in
    { Impl.parameters; body }

  let rec expression scope (written : Canonical.Expr.t) : Canonical.Expr.t V.t =
    let arranged = V.arrange written in
    match Block.of_expression arranged with
    | Some block -> block_expression scope block
    | None -> plain_expression scope arranged

  and plain_expression scope (e : Canonical.Expr.t) =
    let open Canonical.Expr in
    let same expr = Data.Located.at e.region expr in
    match e.thing with
    | Expr_ident name -> V.reference scope (Data.Located.at e.region name)
    | Expr_apply { fn; arg } ->
        let+ fn = expression scope fn and+ arg = expression scope arg in
        same (Expr_apply { fn; arg })
    | Expr_if_then_else { if_exp; then_exp; else_exp } ->
        let+ if_exp = expression scope if_exp
        and+ then_exp = expression scope then_exp
        and+ else_exp = expression scope else_exp in
        same (Expr_if_then_else { if_exp; then_exp; else_exp })
    | Expr_pattern { expr; pattern_data_items } ->
        let case (item : expr_pattern_case) =
          V.bind_scope scope (bound_by_pattern item.pattern) (fun inner ->
              let+ pattern = pattern scope item.pattern
              and+ expr = expression inner item.expr in
              { pattern; expr })
        in
        let+ expr = expression scope expr
        and+ pattern_data_items = each pattern_data_items ~f:case in
        same (Expr_pattern { expr; pattern_data_items })
    | Expr_lambda { params; body } ->
        V.bind_scope scope (bound_by_parameters params) (fun inner ->
            let+ body = V.within_lambda (expression inner body) in
            same (Expr_lambda { params; body }))
    | Expr_access { expr; field } ->
        let+ expr = expression scope expr in
        same (Expr_access { expr; field })
    | Expr_list items ->
        let+ items = each items ~f:(expression scope) in
        same (Expr_list items)
    | Expr_cons { head; tail } ->
        let+ head = expression scope head and+ tail = expression scope tail in
        same (Expr_cons { head; tail })
    | Expr_tuple items ->
        let+ items = each items ~f:(expression scope) in
        same (Expr_tuple items)
    | Expr_record_update { record; fields } ->
        let row (row : expr_record_row) =
          let+ value = expression scope row.value in
          { row with value }
        in
        let+ record = expression scope record
        and+ fields = each fields ~f:row in
        same (Expr_record_update { record; fields })
    | ( Expr_let _ | Expr_let_group _ | Expr_let_pattern _
      | Expr_accessor _ | Expr_record_extend _ | Expr_record_select _
      | Expr_record_empty | Expr_unit | Expr_kernel _ | Expr_char _
      | Expr_shader _ | Expr_string _ | Expr_int _ | Expr_float _ ) as leaf ->
        V.return (same leaf)

  and block_expression scope (block : Block.t) =
    let bound = union_map Block.bound block.links in
    V.bind_scope scope bound (fun inner ->
        let link pending (link : Block.link) =
          let later = Names.diff pending (locals (Block.bound link)) in
          let pending = Option.fold (Block.functions link) ~none:pending ~some:(Fun.const later) in
          let binding (binding : Canonical.Expr.expr_let_binding) =
            let { Canonical.Expr.bind_type; bind_body = { name; body = written } } = binding in
            let annotation (annotation : Canonical.Expr.expr_let_binding_type) =
              let+ content = type_expression scope annotation.content in
              { annotation with content }
            in
            let+ body = V.definition ~pending ~written (expression inner written)
            and+ bind_type = optional bind_type ~f:annotation in
            { Canonical.Expr.bind_type; bind_body = { name; body } }
          in
          let step =
            match link.step with
            | Named written ->
                let+ binding = binding written in
                Block.Named binding
            | Together (first :: others) ->
                let+ first = binding first and+ others = each others ~f:binding in
                Block.Together (first :: others)
            | Destructured { pattern = written; value } ->
                let+ pattern = pattern scope written
                and+ value = V.definition ~pending ~written:value (expression inner value) in
                Block.Destructured { pattern; value }
          in
          ( later,
            let+ step = step in
            { link with step } )
        in
        let _, links = List.fold_left_map link (locals bound) block.links in
        let+ links = each links ~f:Fun.id and+ result = expression inner block.result in
        Block.expression { block with links; result })

  let declaration scope (d : Canonical.Declaration.t) :
      Canonical.Declaration.t V.t =
    V.bind_scope scope (bound_by_parameters d.body_part.params) (fun inner ->
        let+ type_part_data =
          optional d.type_part_data ~f:(fun (annotation : Canonical.Declaration.type_part) ->
              let+ type_alias = type_expression scope annotation.type_alias in
              { annotation with type_alias })
        and+ expr = expression inner d.body_part.expr in
        {
          Canonical.Declaration.type_part_data;
          body_part = { d.body_part with expr };
        })
end

module Mentions = struct
  type 'a t = Names.t
  type scope = Names.t

  let return _ = Names.empty
  let map mention ~f:_ = mention
  let both = Names.union

  let bind_scope scope binders inner = inner (Names.union scope (locals binders))

  let mention scope (name : Data.Name.t Data.Located.t) =
    if Names.mem name.thing scope then Names.empty
    else Names.singleton name.thing

  let reference = mention
  let constructor = mention
  let type_reference _ ~parameters:_ _ = Names.empty
  let within_lambda mentioned = mentioned
  let definition ~pending:_ ~written:_ mentioned = mentioned
  let arrange expr = expr
end

module Mentioned = Traversal (Mentions)

(** What an expression needs as soon as it is evaluated. *)
module Needed = Traversal (struct
  include Mentions

  let within_lambda _ = Names.empty
end)

module Arrangement = struct
  type 'a t = 'a
  type scope = unit

  let return value = value
  let map value ~f = f value
  let both one other = (one, other)
  let bind_scope scope _ inner = inner scope

  let reference () (name : Data.Name.t Data.Located.t) =
    Data.Located.at name.region (Canonical.Expr.Expr_ident name.thing)

  let constructor () (name : Data.Name.t Data.Located.t) = name.thing
  let type_reference () ~parameters:_ (name : Data.Name.t Data.Located.t) = name.thing
  let within_lambda value = value
  let definition ~pending:_ ~written:_ value = value

  let arrange written =
    let in_dependency_order (block : Block.t) =
      let numbered = List.mapi (fun index link -> (index, link)) block.links in
      let owners =
        List.fold_left
          (fun owners (index, link) ->
            Names.fold (fun name owners -> Data.Name.Map.add name index owners) (locals (Block.bound link)) owners)
          Data.Name.Map.empty numbered
      in
      let depends_on (_, link) =
        List.fold_left
          (fun mentioned value -> Names.union mentioned (Mentioned.expression Names.empty value))
          Names.empty (Block.values link)
        |> Names.elements
        |> List.filter_map (fun name -> Data.Name.Map.find_opt name owners)
      in
      let looks_ahead (index, link) = List.exists (fun owner -> owner > index) (depends_on (index, link)) in
      let every items =
        List.fold_right
          (fun item rest -> Option.bind item (fun item -> Option.map (List.cons item) rest))
          items (Some [])
      in
      let link_of component =
        match component with
        | Data.Components.Acyclic (_, link) | Data.Components.Cyclic [ (_, link) ] -> Some link
        | Data.Components.Cyclic links ->
            Option.bind (every (List.map (fun (_, link) -> Block.functions link) links)) (fun functions ->
                Non_empty_list.of_list (List.concat functions))
            |> Option.map (fun (group : Canonical.Expr.expr_let_binding Non_empty_list.t) ->
                   { Block.region = (Non_empty_list.hd group).bind_body.name.region; step = Together group })
      in
      let id index = Data.Name.local (Data.Name.generated ("link" ^ string_of_int index)) in
      if List.exists looks_ahead numbered then
        Data.Components.of_graph numbered
          ~name:(fun (index, _) -> id index)
          ~depends_on:(fun link -> Names.of_list (List.map id (depends_on link)))
        |> List.map link_of |> every
        |> Option.fold ~none:block ~some:(fun links -> { block with links })
      else block
    in
    Option.fold (Block.of_expression written) ~none:written ~some:(fun block ->
        Block.expression (in_dependency_order block))
end

module Arranged = Traversal (Arrangement)

let free_in_declaration (d : Canonical.Declaration.t) : Names.t =
  Mentioned.declaration Names.empty d

let name_of (d : Canonical.Declaration.t) =
  Data.Name.local (Data.Located.unwrap d.body_part.name)

let in_dependency_order ~(declaration : 'a -> Canonical.Declaration.t)
    (members : 'a list) : 'a list list =
  let name member = name_of (declaration member) in
  let own = Names.of_list (List.map name members) in
  let depends_on member =
    Names.inter (free_in_declaration (declaration member)) own
  in
  Data.Components.of_graph ~name ~depends_on members
  |> List.map Data.Components.members
