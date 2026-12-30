module Type = Typed.Type

module Pattern = Typed.Pattern

module Typedecl = struct
  type ctor = { id : Data.Name.t; payload : Type.t list } [@@deriving show]

  type t = {
    name : Data.Name.t;
    params : Type.t Typed.Variable.t list;
    ctors : ctor list;
  }
  [@@deriving show]

  let constructors (decl : t) ~arguments =
    if List.is_empty decl.ctors || List.length decl.params <> List.length arguments then None
    else
      let bindings =
        List.combine decl.params arguments |> Type.By_variable.of_list
      in
      Some
        (List.map
           (fun ctor ->
             { ctor with payload = List.map (Type.substitute bindings) ctor.payload })
           decl.ctors)

  (** How the values of a type are held at run time. *)
  type layout =
    | Bare of { id : Data.Name.t; held : Type.t }  (** The only field of the only constructor, by itself. *)
    | Tagged of ctor list

  let layout ctors =
    match ctors with
    | [ { id; payload = [ held ] } ] -> Bare { id; held }
    | [] | [ { payload = [] | _ :: _ :: _; _ } ] | _ :: _ :: _ -> Tagged ctors

  let built (decl : t) =
    match layout decl.ctors with
    | Bare _ -> []
    | Tagged ctors -> List.map (fun ctor -> (ctor.id, List.length ctor.payload)) ctors
end

module Expr = struct
  type t = { typ : Type.t; expr : expr } [@@deriving show]

  and expr =
    | Expr_constr of expr_constr
    | Expr_binop of expr_binop
    | Expr_let of expr_let
    | Expr_let_group of expr_let_group
    | Expr_if_then_else of expr_if_then_else
    | Expr_record of expr_record_row list
    | Expr_record_update of expr_record_update
    | Expr_apply of expr_apply
    | Expr_ident of Data.Name.t
    | Expr_pattern of expr_pattern
    | Expr_accessor of string Data.Located.t
    | Expr_access of expr_access
    | Expr_record_extend of string
    | Expr_record_select of string
    | Expr_record_empty
    | Expr_unit
    | Expr_kernel of expr_kernel
    | Expr_lambda of expr_lambda
    | Expr_char of string
    | Expr_string of string
    | Expr_int of int
    | Expr_float of float
    | Expr_list of t list
    | Expr_cons of expr_cons
    | Expr_tuple of t list
    | Expr_cast of t  (** A value of a type with one constructor and one field: the field itself. *)
  [@@deriving show]

  and expr_kernel =
    | Kernel_value of Data.Kernel.t
    | Kernel_unary of { kernel : Data.Kernel.unary; argument : t }
    | Kernel_binary of { kernel : Data.Kernel.binary; left : t; right : t }
  [@@deriving show]

  and expr_lambda_param = { name : string Data.Located.t; typ : Type.t }
  [@@deriving show]

  and expr_lambda = { params : expr_lambda_param list; body : t }
  [@@deriving show]

  and expr_cons = { head : t; tail : t } [@@deriving show]

  and expr_constr = { name : Data.Name.t; arguments : t list } [@@deriving show]

  and expr_binop = { name : Data.Operator.t; operands : t * t } [@@deriving show]

  and expr_let_binding_type = { name : string } [@@deriving show]

  and expr_let_binding_body = { name : string Data.Located.t; body : t }
  [@@deriving show]

  and expr_let_binding = { bind_body : expr_let_binding_body } [@@deriving show]

  and expr_let = { binding : expr_let_binding; body : t } [@@deriving show]

  and expr_let_group = { bindings : expr_let_binding Non_empty_list.t; body : t }
  [@@deriving show]

  and expr_if_then_else = { if_exp : t; then_exp : t; else_exp : t }
  [@@deriving show]

  and expr_record_row = { name : string; value : t } [@@deriving show]

  and expr_record_update = { record : t; fields : expr_record_row list }
  [@@deriving show]
  and expr_apply = { fn : t; arg : t } [@@deriving show]
  and expr_pattern_case = { pattern : Pattern.t; expr : t } [@@deriving show]

  and expr_pattern = { expr : t; pattern_data_items : expr_pattern_case list }
  [@@deriving show]

  and expr_access = { expr : t; field : string Data.Located.t } [@@deriving show]

  let ident_of e =
    match e.expr with
    | Expr_ident name -> Some name
    | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
    | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_pattern _
    | Expr_accessor _ | Expr_access _ | Expr_record_extend _
    | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel _
    | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _
    | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
        None

  let record_extend_of e =
    match e.expr with
    | Expr_record_extend field -> Some field
    | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
    | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_ident _
    | Expr_pattern _ | Expr_accessor _ | Expr_access _ | Expr_record_select _
    | Expr_record_empty | Expr_unit | Expr_kernel _ | Expr_lambda _ | Expr_char _
    | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _
    | Expr_tuple _ | Expr_cast _ ->
        None

  let lambda_of e =
    match e.expr with
    | Expr_lambda lambda -> Some lambda
    | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
    | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_ident _
    | Expr_pattern _ | Expr_accessor _ | Expr_access _ | Expr_record_extend _
    | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel _
    | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _
    | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
        None

  let spine expression =
    let rec collect arguments e =
      match e.expr with
      | Expr_apply { fn; arg } -> collect (arg :: arguments) fn
      | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
      | Expr_record _ | Expr_record_update _ | Expr_ident _ | Expr_pattern _
      | Expr_accessor _ | Expr_access _ | Expr_record_extend _
      | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel _
      | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _
      | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
          (e, arguments)
    in
    collect [] expression

  let map_children (e : t) ~(f : t -> t) : t =
    let expr =
      match e.expr with
      | Expr_constr { name; arguments } ->
          Expr_constr { name; arguments = List.map f arguments }
      | Expr_binop { name; operands = left, right } ->
          let left = f left in
          Expr_binop { name; operands = (left, f right) }
      | Expr_let { binding; body } ->
          let bound_value = f binding.bind_body.body in
          Expr_let
            {
              binding = { bind_body = { binding.bind_body with body = bound_value } };
              body = f body;
            }
      | Expr_let_group { bindings; body } ->
          let bindings =
            Non_empty_list.map bindings ~f:(fun (binding : expr_let_binding) ->
                { bind_body = { binding.bind_body with body = f binding.bind_body.body } })
          in
          Expr_let_group { bindings; body = f body }
      | Expr_if_then_else { if_exp; then_exp; else_exp } ->
          let if_exp = f if_exp in
          let then_exp = f then_exp in
          Expr_if_then_else { if_exp; then_exp; else_exp = f else_exp }
      | Expr_record rows ->
          Expr_record (List.map (fun (row : expr_record_row) -> { row with value = f row.value }) rows)
      | Expr_apply { fn; arg } ->
          let fn = f fn in
          Expr_apply { fn; arg = f arg }
      | Expr_pattern { expr; pattern_data_items } ->
          let scrutinee = f expr in
          Expr_pattern
            {
              expr = scrutinee;
              pattern_data_items =
                List.map
                  (fun (case : expr_pattern_case) -> { case with expr = f case.expr })
                  pattern_data_items;
            }
      | Expr_access { expr; field } -> Expr_access { expr = f expr; field }
      | Expr_lambda { params; body } -> Expr_lambda { params; body = f body }
      | Expr_list items -> Expr_list (List.map f items)
      | Expr_cons { head; tail } -> Expr_cons { head = f head; tail = f tail }
      | Expr_tuple items -> Expr_tuple (List.map f items)
      | Expr_cast held -> Expr_cast (f held)
      | Expr_record_update { record; fields } ->
          Expr_record_update
            {
              record = f record;
              fields = List.map (fun (row : expr_record_row) -> { row with value = f row.value }) fields;
            }
      | Expr_kernel (Kernel_unary { kernel; argument }) ->
          Expr_kernel (Kernel_unary { kernel; argument = f argument })
      | Expr_kernel (Kernel_binary { kernel; left; right }) ->
          Expr_kernel (Kernel_binary { kernel; left = f left; right = f right })
      | ( Expr_ident _ | Expr_accessor _ | Expr_record_extend _
        | Expr_record_select _ | Expr_record_empty | Expr_unit
        | Expr_kernel (Kernel_value _)
        | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ ) as leaf ->
          leaf
    in
    { e with expr }

  let children (e : t) : t list =
    match e.expr with
    | Expr_constr { arguments; _ } -> arguments
    | Expr_binop { operands = left, right; _ } -> [ left; right ]
    | Expr_let { binding; body } -> [ binding.bind_body.body; body ]
    | Expr_let_group { bindings; body } ->
        List.map (fun (binding : expr_let_binding) -> binding.bind_body.body) (Non_empty_list.to_list bindings)
        @ [ body ]
    | Expr_if_then_else { if_exp; then_exp; else_exp } -> [ if_exp; then_exp; else_exp ]
    | Expr_record rows -> List.map (fun (row : expr_record_row) -> row.value) rows
    | Expr_apply { fn; arg } -> [ fn; arg ]
    | Expr_pattern { expr; pattern_data_items } ->
        expr :: List.map (fun (case : expr_pattern_case) -> case.expr) pattern_data_items
    | Expr_access { expr; _ } -> [ expr ]
    | Expr_lambda { body; _ } -> [ body ]
    | Expr_list items | Expr_tuple items -> items
    | Expr_cons { head; tail } -> [ head; tail ]
    | Expr_cast held -> [ held ]
    | Expr_record_update { record; fields } ->
        record :: List.map (fun (row : expr_record_row) -> row.value) fields
    | Expr_kernel (Kernel_unary { argument; _ }) -> [ argument ]
    | Expr_kernel (Kernel_binary { left; right; _ }) -> [ left; right ]
    | Expr_ident _ | Expr_accessor _ | Expr_record_extend _ | Expr_record_select _
    | Expr_record_empty | Expr_unit
    | Expr_kernel (Kernel_value _)
    | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ ->
        []

  let apply (fn : t) (arguments : t list) : t =
    List.fold_left
      (fun (fn : t) arg ->
        { typ = Type.result_after ~applied:1 fn.typ; expr = Expr_apply { fn; arg } })
      fn arguments

  let operator_application (e : t) : (Data.Operator.t * t * t) option =
    match spine e with
    | head, [ left; right ] ->
        Option.bind (ident_of head) Data.Operator.referred_to_by
        |> Option.map (fun operator -> (operator, left, right))
    | _, ([] | [ _ ] | _ :: _ :: _ :: _) -> None

  module Names = Data.Name.Set

  (** A field of the record that a shader becomes. *)
  type shader_part =
    | Src [@rename "src"]
    | Attributes [@rename "attributes"]
    | Uniforms [@rename "uniforms"]
  [@@deriving to_string]

  let union_map = Pattern.union_map

  let let_name (binding : expr_let_binding) : Data.Name.t =
    Data.Name.local (Data.Located.unwrap binding.bind_body.name)

  let bound_by_lambda (params : expr_lambda_param list) : Names.t =
    Names.of_list
      (List.map
         (fun (p : expr_lambda_param) -> Data.Name.local (Data.Located.unwrap p.name))
         params)

  let map_scoped (e : t) ~(f : binders:Names.t -> t -> t) : t =
    match e.expr with
    | Expr_let { binding; body } ->
        let bound_value = f ~binders:Names.empty binding.bind_body.body in
        {
          e with
          expr =
            Expr_let
              {
                binding = { bind_body = { binding.bind_body with body = bound_value } };
                body = f ~binders:(Names.singleton (let_name binding)) body;
              };
        }
    | Expr_let_group { bindings; body } ->
        let binders = Names.of_list (List.map let_name (Non_empty_list.to_list bindings)) in
        let bindings =
          Non_empty_list.map bindings ~f:(fun (binding : expr_let_binding) ->
              { bind_body = { binding.bind_body with body = f ~binders binding.bind_body.body } })
        in
        { e with expr = Expr_let_group { bindings; body = f ~binders body } }
    | Expr_lambda { params; body } ->
        { e with expr = Expr_lambda { params; body = f ~binders:(bound_by_lambda params) body } }
    | Expr_pattern { expr; pattern_data_items } ->
        let scrutinee = f ~binders:Names.empty expr in
        let in_case (case : expr_pattern_case) =
          { case with expr = f ~binders:(Pattern.bound case.pattern) case.expr }
        in
        {
          e with
          expr =
            Expr_pattern
              { expr = scrutinee; pattern_data_items = List.map in_case pattern_data_items };
        }
    | Expr_constr _ | Expr_binop _ | Expr_if_then_else _ | Expr_record _
    | Expr_record_update _ | Expr_apply _ | Expr_ident _ | Expr_accessor _
    | Expr_access _ | Expr_record_extend _ | Expr_record_select _
    | Expr_record_empty | Expr_unit | Expr_kernel _ | Expr_char _ | Expr_string _
    | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
        map_children e ~f:(f ~binders:Names.empty)

  let scoped_children (e : t) : (Names.t * t) list =
    match e.expr with
    | Expr_let { binding; body } ->
        [
          (Names.empty, binding.bind_body.body);
          (Names.singleton (let_name binding), body);
        ]
    | Expr_let_group { bindings; body } ->
        let binders = Names.of_list (List.map let_name (Non_empty_list.to_list bindings)) in
        List.map
          (fun (binding : expr_let_binding) -> (binders, binding.bind_body.body))
          (Non_empty_list.to_list bindings)
        @ [ (binders, body) ]
    | Expr_lambda { params; body } -> [ (bound_by_lambda params, body) ]
    | Expr_pattern { expr; pattern_data_items } ->
        (Names.empty, expr)
        :: List.map
             (fun (case : expr_pattern_case) -> (Pattern.bound case.pattern, case.expr))
             pattern_data_items
    | Expr_constr _ | Expr_binop _ | Expr_if_then_else _ | Expr_record _
    | Expr_record_update _ | Expr_apply _ | Expr_ident _ | Expr_accessor _
    | Expr_access _ | Expr_record_extend _ | Expr_record_select _
    | Expr_record_empty | Expr_unit | Expr_kernel _ | Expr_char _ | Expr_string _
    | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
        List.map (fun child -> (Names.empty, child)) (children e)

  let rec substitute_types bindings (e : t) : t =
    let e = map_children e ~f:(substitute_types bindings) in
    let expr =
      match e.expr with
      | Expr_lambda { params; body } ->
          Expr_lambda
            {
              params =
                List.map
                  (fun (p : expr_lambda_param) ->
                    { p with typ = Type.substitute bindings p.typ })
                  params;
              body;
            }
      | Expr_pattern pattern ->
          Expr_pattern
            {
              pattern with
              pattern_data_items =
                List.map
                  (fun (case : expr_pattern_case) ->
                    { case with pattern = Pattern.substitute bindings case.pattern })
                  pattern.pattern_data_items;
            }
      | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
      | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_ident _
      | Expr_accessor _ | Expr_access _ | Expr_record_extend _
      | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel _
      | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _
      | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
          e.expr
    in
    { typ = Type.substitute bindings e.typ; expr }

  let whole (_ : t) : t list option = None

  let rec free_variables ?(through = whole) ~(bound : Names.t) (e : t) : Names.t =
    let below () =
      through e
      |> Option.map (List.map (fun child -> (Names.empty, child)))
      |> Option.value ~default:(scoped_children e)
      |> union_map (fun (binders, child) ->
             free_variables ~through ~bound:(Names.union bound binders) child)
    in
    match e.expr with
    | Expr_ident name ->
        if Names.mem name bound then Names.empty else Names.singleton name
    | Expr_binop { name; _ } ->
        let operator = Data.Name.local (Data.Operator.lexeme name) in
        let operands = below () in
        if Names.mem operator bound then operands else Names.add operator operands
    | Expr_let _ | Expr_let_group _ | Expr_lambda _ | Expr_pattern _ | Expr_constr _
    | Expr_if_then_else _ | Expr_record _ | Expr_record_update _ | Expr_apply _
    | Expr_accessor _ | Expr_access _ | Expr_record_extend _
    | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel _
    | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _
    | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
        below ()

  let rec references ?(through = whole) (e : t) : Names.t =
    let below = Option.value ~default:(children e) (through e) in
    let inside = union_map (references ~through) below in
    match e.expr with
    | Expr_ident name -> Names.add name inside
    | Expr_constr { name; _ } -> Names.add name inside
    | Expr_binop { name; _ } ->
        Names.add (Data.Name.local (Data.Operator.lexeme name)) inside
    | Expr_pattern { pattern_data_items; _ } ->
        List.fold_left
          (fun found (case : expr_pattern_case) ->
            Names.union found (Pattern.references case.pattern))
          inside pattern_data_items
    | Expr_let _ | Expr_let_group _ | Expr_if_then_else _ | Expr_record _ | Expr_record_update _
    | Expr_apply _ | Expr_accessor _ | Expr_access _ | Expr_record_extend _
    | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel _
    | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _
    | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
        inside

  let rec of_typed (e : Typed.Expr.t) : t =
    let typ = e.typ in
    let expr =
      match e.expr with
      | Typed.Expr.Expr_constr { name; arguments } ->
          Expr_constr
            { name; arguments = List.map of_typed arguments }
      | Typed.Expr.Expr_binop { name; operands = e1, e2 } ->
          Expr_binop
            { name; operands = (of_typed e1, of_typed e2) }
      | Typed.Expr.Expr_let_group { bindings; body } ->
          Expr_let_group
            {
              bindings =
                Non_empty_list.map bindings ~f:(fun (binding : Typed.Expr.expr_let_binding) ->
                    { bind_body = { name = binding.bind_body.name; body = of_typed binding.bind_body.body } });
              body = of_typed body;
            }
      | Typed.Expr.Expr_let { binding; body } ->
          let bind_body =
            {
              name = binding.bind_body.name;
              body = of_typed binding.bind_body.body;
            }
          in
          Expr_let
            { binding = { bind_body }; body = of_typed body }
      | Typed.Expr.Expr_if_then_else { if_exp; then_exp; else_exp } ->
          Expr_if_then_else
            {
              if_exp = of_typed if_exp;
              then_exp = of_typed then_exp;
              else_exp = of_typed else_exp;
            }
      | Typed.Expr.Expr_record rows ->
          Expr_record
            (List.map
               (fun { Typed.Expr.name; value } ->
                 { name; value = of_typed value })
               (List.sort
                  (fun (one : Typed.Expr.expr_record_row) other -> String.compare one.name other.name)
                  rows))
      | Typed.Expr.Expr_apply { fn; arg } -> begin
          let head, arguments = Typed.Expr.spine e in
          match (head.Typed.Expr.expr, arguments) with
          | Typed.Expr.Expr_kernel (Language (Unary kernel)), [ argument ] ->
              Expr_kernel
                (Kernel_unary { kernel; argument = of_typed argument })
          | Typed.Expr.Expr_kernel (Language (Binary kernel)), [ left; right ] ->
              Expr_kernel
                (Kernel_binary
                   {
                     kernel;
                     left = of_typed left;
                     right = of_typed right;
                   })
          | Typed.Expr.Expr_kernel
              (Language (Nullary _ | Unary _ | Binary _) | Platform _ | Port _), _
          | ( (Typed.Expr.Expr_constr _ | Typed.Expr.Expr_binop _ | Typed.Expr.Expr_let _ | Typed.Expr.Expr_let_group _
              | Typed.Expr.Expr_if_then_else _ | Typed.Expr.Expr_record _
              | Typed.Expr.Expr_record_update _ | Typed.Expr.Expr_apply _
              | Typed.Expr.Expr_ident _ | Typed.Expr.Expr_pattern _
              | Typed.Expr.Expr_accessor _ | Typed.Expr.Expr_access _
              | Typed.Expr.Expr_record_extend _ | Typed.Expr.Expr_record_select _
              | Typed.Expr.Expr_record_empty | Typed.Expr.Expr_unit | Typed.Expr.Expr_lambda _
              | Typed.Expr.Expr_char _ | Typed.Expr.Expr_shader _
              | Typed.Expr.Expr_string _ | Typed.Expr.Expr_int _
              | Typed.Expr.Expr_float _ | Typed.Expr.Expr_list _ | Typed.Expr.Expr_cons _
              | Typed.Expr.Expr_tuple _),
              _ ) ->
              Expr_apply
                { fn = of_typed fn; arg = of_typed arg }
        end
      | Typed.Expr.Expr_ident name -> Expr_ident name
      | Typed.Expr.Expr_pattern { expr; pattern_data_items } ->
          Expr_pattern
            {
              expr = of_typed expr;
              pattern_data_items =
                List.map
                  (fun { Typed.Expr.pattern; expr } ->
                    {
                      pattern = pattern;
                      expr = of_typed expr;
                    })
                  pattern_data_items;
            }
      | Typed.Expr.Expr_accessor field -> Expr_accessor field
      | Typed.Expr.Expr_access { expr; field } ->
          Expr_access { expr = of_typed expr; field }
      | Typed.Expr.Expr_record_extend name -> Expr_record_extend name
      | Typed.Expr.Expr_record_select name -> Expr_record_select name
      | Typed.Expr.Expr_record_empty -> Expr_record_empty
      | Typed.Expr.Expr_unit -> Expr_unit
      | Typed.Expr.Expr_kernel kernel -> Expr_kernel (Kernel_value kernel)
      | Typed.Expr.Expr_lambda { params; body } ->
          let params =
            List.map
              (fun (p : Typed.Expr.expr_lambda_param) ->
                { name = p.name; typ = p.typ })
              params
          in
          Expr_lambda { params; body = of_typed body }
      | Typed.Expr.Expr_char c -> Expr_char c
      | Typed.Expr.Expr_shader shader ->
          let text value = { typ = Type.TStr; expr = Expr_string value } in
          let names storage =
            let rows =
              List.map
                (fun (name, _) -> { name; value = text name })
                (Data.Shader.inputs storage shader)
            in
            {
              typ =
                Type.TRecord
                  (Type.Row.typ
                     {
                       fields = List.map (fun ({ name; _ } : expr_record_row) -> (name, Type.TStr)) rows;
                       tail = Type.TRowEmpty;
                     });
              expr = Expr_record rows;
            }
          in
          Expr_record
            [
              { name = string_of_shader_part Src; value = text (Data.Shader.source shader) };
              { name = string_of_shader_part Attributes; value = names Attribute };
              { name = string_of_shader_part Uniforms; value = names Uniform };
            ]
      | Typed.Expr.Expr_string s -> Expr_string s
      | Typed.Expr.Expr_int n -> Expr_int n
      | Typed.Expr.Expr_float f -> Expr_float f
      | Typed.Expr.Expr_list es -> Expr_list (List.map of_typed es)
      | Typed.Expr.Expr_tuple items ->
          Expr_tuple (List.map of_typed items)
      | Typed.Expr.Expr_record_update { record; fields } ->
          Expr_record_update
            {
              record = of_typed record;
              fields =
                List.map
                  (fun (row : Typed.Expr.expr_record_row) ->
                    { name = row.name; value = of_typed row.value })
                  (List.sort
                     (fun (one : Typed.Expr.expr_record_row) other ->
                       String.compare one.name other.name)
                     fields);
            }
      | Typed.Expr.Expr_cons { head; tail } ->
          Expr_cons
            { head = of_typed head; tail = of_typed tail }
    in
    { typ; expr }

  let with_fresh_names ~taken items =
    let untaken name = not (Names.mem (Data.Name.local name) taken) in
    let fresh =
      Seq.ints 1
      |> Seq.map (fun index -> "eta" ^ string_of_int index)
      |> Seq.filter untaken
    in
    List.of_seq (Seq.zip fresh (List.to_seq items))

  (** How many arguments a function takes before it does any work, where that is fewer than its type says. *)
  type arities = int Data.Name.Map.t

  type callees = { short : arities; brief : Names.t  (** Functions that call nothing unknown and never loop. *) }

  (** What evaluating an expression costs. *)
  type cost =
    | Work
    | Ready of int  (** A value at once, and so is what it gives for this many more arguments. *)

  let rec cost ~callees (e : t) =
    let ready = Ready (Type.arrows e.typ) in
    let after expressions rest =
      if List.exists (fun part -> match cost ~callees part with Work -> true | Ready _ -> false) expressions then Work
      else rest ()
    in
    let scalars operands =
      let scalar operand =
        match Type.head operand.typ with
        | Type.TInt | Type.TFloat | Type.TChar | Type.TBool | Type.TStr -> true
        | Type.TUnit | Type.TVar _ | Type.TFun _ | Type.TTup _ | Type.TCustom _ | Type.TRecord _ | Type.TRowExtend _
        | Type.TRowEmpty ->
            false
      in
      if List.for_all scalar operands then ready else Work
    in
    let arithmetic = function
      | Data.Name.Global { module_name; _ } -> String.equal module_name (Prelude.name Basics)
      | Data.Name.Local _ -> false
    in
    let cheapest branches =
      List.fold_left
        (fun least branch ->
          match (least, cost ~callees branch) with
          | Ready least, Ready branch -> Ready (Int.min least branch)
          | Work, _ | _, Work -> Work)
        ready branches
    in
    match e.expr with
    | Expr_lambda { params; body } -> begin
        let given = List.length params in
        match cost ~callees body with Work -> Ready given | Ready more -> Ready (given + more)
      end
    | Expr_ident name -> Option.fold ~none:ready ~some:(fun arity -> Ready arity) (Data.Name.Map.find_opt name callees.short)
    | Expr_kernel (Kernel_unary _ | Kernel_binary _) -> Work
    | Expr_binop { operands = left, right; _ } -> after [ left; right ] (fun () -> scalars [ left ])
    | Expr_apply _ ->
        let head, arguments = spine e in
        let brief = Option.fold ~none:false ~some:(fun name -> Names.mem name callees.brief) (ident_of head) in
        after arguments (fun () ->
            match (operator_application e, record_extend_of head, cost ~callees head) with
            | Some (_, left, _), _, _ -> scalars [ left ]
            | None, Some _, _ -> ready
            | None, None, Ready taken when List.compare_length_with arguments taken < 0 -> Ready (taken - List.length arguments)
            | None, None, Ready _ when brief -> ready
            | None, None, Ready _ when Option.fold ~none:false ~some:arithmetic (ident_of head) -> scalars (e :: arguments)
            | None, None, (Ready _ | Work) -> Work)
    | Expr_let { binding; body } ->
        Option.fold ~none:Work ~some:(fun callees -> cost ~callees body) (with_callee callees binding)
    | Expr_let_group { bindings; body } ->
        Option.fold ~none:Work ~some:(fun callees -> cost ~callees body) (with_callees callees bindings)
    | Expr_if_then_else { if_exp; then_exp; else_exp } -> after [ if_exp ] (fun () -> cheapest [ then_exp; else_exp ])
    | Expr_pattern { expr; pattern_data_items } ->
        after [ expr ] (fun () -> cheapest (List.map (fun (case : expr_pattern_case) -> case.expr) pattern_data_items))
    | Expr_constr _ | Expr_record _ | Expr_record_update _ | Expr_accessor _ | Expr_access _ | Expr_record_extend _
    | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel (Kernel_value _) | Expr_char _ | Expr_string _
    | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
        after (children e) (fun () -> ready)

  and with_callee callees (binding : expr_let_binding) =
    let { bind_body = { body; _ } } = binding in
    match cost ~callees body with
    | Work -> None
    | Ready arity when arity < Type.arrows body.typ ->
        Some { callees with short = Data.Name.Map.add (let_name binding) arity callees.short }
    | Ready _ -> Some callees

  and with_callees callees bindings =
    List.fold_left
      (fun callees binding -> Option.bind callees (fun callees -> with_callee callees binding))
      (Some callees) (Non_empty_list.to_list bindings)

  let spare_arguments ~callees ~taken ~given ~typ body =
    let missing = Type.parameters (Type.result_after ~applied:given typ) in
    let free = match cost ~callees body with Work -> 0 | Ready more -> more in
    with_fresh_names ~taken (List.take free missing)

  let rec saturate_lambdas ~callees (e : t) : t =
    let binding ~callees { bind_body } = { bind_body = { bind_body with body = saturate_lambdas ~callees bind_body.body } } in
    let widened ({ params; body } as lambda) =
      let taken = Names.union (free_variables ~bound:Names.empty e) (bound_by_lambda params) in
      let parameter (name, typ) = { name = Data.Located.at (List.hd params).name.region name; typ } in
      let argument (name, typ) = { typ; expr = Expr_ident (Data.Name.local name) } in
      match spare_arguments ~callees ~taken ~given:(List.length params) ~typ:e.typ body with
      | [] -> lambda
      | extra -> { params = params @ List.map parameter extra; body = apply body (List.map argument extra) }
    in
    match e.expr with
    | Expr_let { binding = written; body } ->
        let binding = binding ~callees written in
        { e with expr = Expr_let { binding; body = saturate_lambdas ~callees:(Option.value (with_callee callees binding) ~default:callees) body } }
    | Expr_let_group { bindings; body } ->
        let rec settled callees =
          let bindings = Non_empty_list.map bindings ~f:(binding ~callees) in
          let grown = Option.value (with_callees callees bindings) ~default:callees in
          if Data.Name.Map.equal Int.equal callees.short grown.short then
            { e with expr = Expr_let_group { bindings; body = saturate_lambdas ~callees body } }
          else settled grown
        in
        settled callees
    | Expr_lambda { params; body } -> { e with expr = Expr_lambda (widened { params; body = saturate_lambdas ~callees body }) }
    | Expr_constr _ | Expr_binop _ | Expr_if_then_else _ | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_ident _
    | Expr_pattern _ | Expr_accessor _ | Expr_access _ | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty
    | Expr_unit | Expr_kernel _ | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _ | Expr_list _ | Expr_cons _
    | Expr_tuple _ | Expr_cast _ ->
        map_children e ~f:(saturate_lambdas ~callees)

  let rec merge_nested_lambdas (e : t) : t =
    let e = map_children e ~f:merge_nested_lambdas in
    match e.expr with
    | Expr_lambda { params; body = { expr = Expr_lambda inner; _ } }
      when Names.disjoint
             (bound_by_lambda params)
             (bound_by_lambda inner.params) ->
        let flat = Expr_lambda { params = params @ inner.params; body = inner.body } in
        { e with expr = flat }
    | Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
    | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_ident _
    | Expr_pattern _ | Expr_accessor _ | Expr_access _ | Expr_record_extend _
    | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_kernel _
    | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _ | Expr_float _
    | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ->
        e
end

module Declaration = struct
  type param = { name : string Data.Located.t; typ : Type.t } [@@deriving show]

  type t = {
    name : string Data.Located.t;
    params : param list;
    body : Expr.t;
    typ : Type.t;
  }
  [@@deriving show]

  let name_of (d : t) = Data.Name.local (Data.Located.unwrap d.name)

  let parameter (param : param) = Data.Name.local (Data.Located.unwrap param.name)
  let parameters (d : t) = List.map parameter d.params
  let bound (d : t) : Expr.Names.t = Expr.Names.of_list (parameters d)

  let free ?through (d : t) : Expr.Names.t =
    Expr.free_variables ?through ~bound:(bound d) d.body

  let references_in_all ?through (decls : t list) : Expr.Names.t =
    Expr.union_map (fun (d : t) -> Expr.references ?through d.body) decls

  let of_typed (d : Typed.Declaration.t) : t =
    let params =
      List.map
        (fun (p : Typed.Declaration.param) ->
          { name = p.name; typ = p.typ })
        d.params
    in
    {
      name = d.name;
      params;
      body = Expr.of_typed d.body;
      typ = d.typ;
    }

  let merge_lambdas (decl : t) : t =
    let absorb ({ params; body } : Expr.expr_lambda) =
      let parameter (p : Expr.expr_lambda_param) =
        { name = p.name; typ = p.typ }
      in
      { decl with params = decl.params @ List.map parameter params; body }
    in
    Expr.lambda_of decl.body |> Option.map absorb |> Option.value ~default:decl

  let arity (decl : t) =
    let decl = merge_lambdas decl in
    let from_kernel =
      match (decl.params, decl.body.expr) with
      | [], Expr.Expr_kernel (Kernel_value kernel) -> Data.Kernel.arity kernel
      | ( [],
          ( Expr_constr _ | Expr_binop _ | Expr_let _ | Expr_let_group _ | Expr_if_then_else _
          | Expr_record _ | Expr_record_update _ | Expr_apply _ | Expr_ident _
          | Expr_pattern _ | Expr_accessor _ | Expr_access _
          | Expr_record_extend _ | Expr_record_select _ | Expr_record_empty
          | Expr_unit | Expr_kernel (Kernel_unary _ | Kernel_binary _)
          | Expr_lambda _ | Expr_char _ | Expr_string _ | Expr_int _
          | Expr_float _ | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_cast _ ) )
      | _ :: _, _ ->
          0
    in
    List.length decl.params + from_kernel

  let saturate ~callees (decl : t) : t =
    let decl =
      merge_lambdas
        { decl with body = Expr.saturate_lambdas ~callees (Expr.merge_nested_lambdas decl.body) }
    in
    let taken = Expr.Names.union (free decl) (bound decl) in
    let parameter (name, typ) = { name = Data.Located.at decl.name.region name; typ } in
    let argument (name, typ) = { Expr.typ; expr = Expr.Expr_ident (Data.Name.local name) } in
    match Expr.spare_arguments ~callees ~taken ~given:(arity decl) ~typ:decl.typ decl.body with
    | [] -> decl
    | extra -> { decl with params = decl.params @ List.map parameter extra; body = Expr.apply decl.body (List.map argument extra) }

  let short_arities ~name declarations : Expr.arities =
    let short decl = if arity decl < Type.arrows decl.typ then Some (name decl, arity decl) else None in
    Data.Name.Map.of_list (List.filter_map short declarations)

  let saturate_all ~(arities : Expr.arities) declarations =
    let own = Expr.Names.of_list (List.map name_of declarations) in
    let with_short (callees : Expr.callees) whole =
      { callees with short = Data.Name.Map.union (fun _ _ latest -> Some latest) callees.short (short_arities ~name:name_of whole) }
    in
    let rec settled callees grouped =
      let whole = List.map (saturate ~callees) grouped in
      let grown = with_short callees whole in
      if Data.Name.Map.equal Int.equal callees.short grown.short then (callees, whole) else settled grown grouped
    in
    let component callees = function
      | Data.Components.Cyclic grouped -> settled callees grouped
      | Data.Components.Acyclic decl ->
          let whole = saturate ~callees decl in
          let callees = with_short callees [ whole ] in
          begin
            match Expr.cost ~callees whole.body with
            | Work -> (callees, [ whole ])
            | Ready _ -> ({ callees with brief = Expr.Names.add (name_of whole) callees.brief }, [ whole ])
          end
    in
    let _, whole =
      Data.Components.of_graph ~name:name_of ~depends_on:(fun decl -> Expr.Names.inter (free decl) own) declarations
      |> List.fold_left_map component { Expr.short = arities; brief = Expr.Names.empty }
    in
    let found = Data.Name.Map.of_list (List.map (fun decl -> (name_of decl, decl)) (List.concat whole)) in
    List.filter_map (fun decl -> Data.Name.Map.find_opt (name_of decl) found) declarations

  type error = Bad_recursion of Data.Name.t list

  let show_error (Bad_recursion names) =
    Printf.sprintf "these definitions depend on each other in a cycle: %s"
      (String.concat ", " (List.map Data.Name.to_string names))

  let alive ~roots declarations =
    let uses =
      List.map
        (fun declaration -> (name_of declaration, free declaration))
        declarations
    in
    let rec grown alive_names =
      let next =
        List.fold_left
          (fun found (name, free) ->
            if Expr.Names.mem name found then Expr.Names.union found free else found)
          alive_names uses
      in
      if Expr.Names.equal next alive_names then alive_names else grown next
    in
    let alive_names = grown (Expr.Names.of_list roots) in
    List.filter
      (fun declaration -> Expr.Names.mem (name_of declaration) alive_names)
      declarations

  let in_dependency_order (decls : t list) : (t list, error) result =
    let own = Expr.Names.of_list (List.map name_of decls) in
    let depends_on d = Expr.Names.inter (free d) own in
    let evaluated_before_use (d : t) =
      match d.params with
      | _ :: _ -> false
      | [] -> begin
          match d.body.expr with Expr.Expr_lambda _ -> false | _ -> true
        end
    in
    let at_once (grouped : t list) =
      let names = Expr.Names.of_list (List.map name_of grouped) in
      let skipping_lambdas (e : Expr.t) =
        match e.expr with Expr.Expr_lambda _ -> Some [] | _ -> None
      in
      let direct d =
        if evaluated_before_use d then
          Expr.Names.inter (free ~through:skipping_lambdas d) names
        else Expr.Names.empty
      in
      Data.Components.of_graph ~name:name_of ~depends_on:direct grouped
    in
    let rec go ordered = function
      | [] -> Ok (List.rev ordered)
      | Data.Components.Acyclic d :: rest -> go (d :: ordered) rest
      | Data.Components.Cyclic grouped :: rest ->
          let components = at_once grouped in
          let looping =
            List.find_map
              (function
                | Data.Components.Cyclic looping
                  when List.exists evaluated_before_use looping ->
                    Some looping
                | Data.Components.Acyclic _ | Data.Components.Cyclic _ -> None)
              components
          in
          begin
            match looping with
            | Some looping -> Error (Bad_recursion (List.map name_of looping))
            | None ->
                go
                  (List.rev_append
                     (List.concat_map Data.Components.members components)
                     ordered)
                  rest
          end
    in
    go [] (Data.Components.of_graph ~name:name_of ~depends_on decls)
end
