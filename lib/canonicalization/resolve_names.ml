module Exports = Canonical.Exports
module Names = Exports.Names
module By_name = Exports.By_name
module Problem = Reporting.Name_error

type error = Reporting.Error.t

module Reported = struct
  type 'a t = { value : 'a; problems : error list }

  let return value = { value; problems = [] }

  let bind reported ~f =
    let next = f reported.value in
    { value = next.value; problems = reported.problems @ next.problems }

  let map reported ~f = bind reported ~f:(fun value -> return (f value))

  module Syntax = struct
    let ( let* ) reported f = bind reported ~f
    let ( let+ ) reported f = map reported ~f
  end

  let reject value ~region problem =
    { value; problems = [ Reporting.Error.name ~region problem ] }

  let both left right =
    bind left ~f:(fun left -> map right ~f:(fun right -> (left, right)))

  let recover ~fallback ~region = function
    | Ok value -> return value
    | Error problem -> reject fallback ~region problem

  let collect reported = (reported.value, reported.problems)
end

type namespace = Terms | Types
type dependency = {
  module_name : string;
  exports : Exports.t;
  natives : Data.Name.t By_name.t;  (** What the names mean that no declaration of the module defines. *)
  homes : string By_name.t;
      (** Aliases that only rename a type of another module, to that module. *)
}

type qualified = { latest : dependency; earlier : dependency list }
type origin = { via : string; home : string }
type exposing = { nearest : origin; earlier : origin list }
type scope = { visible : Names.t; sources : exposing By_name.t }

type env = {
  term_scope : scope;
  type_scope : scope;
  qualifiers : qualified By_name.t;
  platform_kernel : Data.Name.t -> int option;
  type_parameters : int Data.Name.Map.t;
}

let exports_include (exports : Exports.t) namespace name =
  match namespace with
  | Terms -> Names.mem name exports.terms
  | Types -> By_name.mem name exports.types

let all_exports (exports : Exports.t) =
  [ (Terms, exports.terms); (Types, Exports.type_names exports) ]

let scope_of env = function
  | Terms -> env.term_scope
  | Types -> env.type_scope

let with_scope env namespace scope =
  match namespace with
  | Terms -> { env with term_scope = scope }
  | Types -> { env with type_scope = scope }

let brings_into_scope env brought (dependency : dependency) =
  let expose namespace name env =
    let scope = scope_of env namespace in
    let home =
      match namespace with
      | Types ->
          Option.value ~default:dependency.module_name
            (By_name.find_opt name dependency.homes)
      | Terms -> dependency.module_name
    in
    let origin = { via = dependency.module_name; home } in
    let sources =
      By_name.update name
        (function
          | None -> Some { nearest = origin; earlier = [] }
          | Some existing
            when List.exists
                   (fun known -> String.equal known.home home)
                   (existing.nearest :: existing.earlier) ->
              Some existing
          | Some existing ->
              Some
                {
                  nearest = origin;
                  earlier = existing.nearest :: existing.earlier;
                })
        scope.sources
    in
    with_scope env namespace { scope with sources }
  in
  List.fold_left
    (fun env (namespace, names) -> Names.fold (expose namespace) names env)
    env brought

let duplicates (declarations : (Data.Region.t * string) list) : error list =
  List.fold_left
    (fun (written_arity, errors) (region, name) ->
      if Names.mem name written_arity then
        ( written_arity,
          Reporting.Error.name ~region (Problem.Duplicate_declaration { name })
          :: errors )
      else (Names.add name written_arity, errors))
    (Names.empty, []) declarations
  |> snd |> List.rev

let duplicate_declarations (m : Canonical.Module.t) : error list =
  let values =
    List.map
      (fun (d : Canonical.Declaration.t) ->
        (d.body_part.name.region, Data.Located.unwrap d.body_part.name))
      m.top_declarations
  in
  let constructors =
    Canonical.Module.String_map.bindings m.type_declarations
    |> List.concat_map (fun (_, (td : Canonical.Typedecl.t)) ->
           List.map
             (fun (ctor : Canonical.Typedecl.type_ctor) ->
               (ctor.region, Data.Name.base ctor.id))
             td.ctors)
  in
  let in_source_order =
    List.stable_sort (fun ((one : Data.Region.t), _) ((other : Data.Region.t), _) ->
        Int.compare one.start.offset other.start.offset)
  in
  let type_names =
    List.map (fun (name : string Data.Located.t) -> (name.region, name.thing)) m.type_names
  in
  duplicates (in_source_order (values @ constructors)) @ duplicates type_names

type mention = Variable of string Data.Located.t | Named of Data.Name.t

let rec mentions (written : Canonical.Typedef.Impl.t) =
  let body =
    match written.body with
    | Canonical.Typedef.Kind.Tkind_var variable -> [ Variable variable ]
    | Tkind_concrete name -> [ Named name.thing ]
    | Tkind_unit -> []
    | Tkind_tuple parts -> List.concat_map mentions parts
    | Tkind_function { arguments; result } -> List.concat_map mentions (arguments @ [ result ])
    | Tkind_record { values; row_type } ->
        List.map (fun row -> Variable row) (Option.to_list row_type)
        @ List.concat_map
            (fun (row : Canonical.Typedef.Type_record_row.t) -> mentions row.body)
            values
  in
  body @ List.concat_map mentions written.parameters

let variables written =
  List.concat_map mentions written
  |> List.filter_map (function Variable variable -> Some variable | Named _ -> None)

let unbound_variables ~type_name ~params written =
  List.find_opt
    (fun (variable : string Data.Located.t) -> not (List.mem variable.thing params))
    (variables written)
  |> Option.map (fun (variable : string Data.Located.t) ->
         Reporting.Error.name ~region:variable.region
           (Problem.Unbound_type_variable { type_name; name = variable.thing }))
  |> Option.to_list

let misused_type_variables (m : Canonical.Module.t) =
  let in_declaration (type_name, (declared : Canonical.Typedecl.t)) =
    List.concat_map (fun (ctor : Canonical.Typedecl.type_ctor) -> ctor.data) declared.ctors
    |> unbound_variables ~type_name ~params:declared.params
  in
  let in_alias (type_name, (alias : Canonical.Typealias.t)) =
    let used =
      List.map (fun (variable : string Data.Located.t) -> variable.thing) (variables [ alias.typedef ])
    in
    let unused =
      List.find_opt (fun param -> not (List.mem param used)) alias.params
      |> Option.map (fun name ->
             Reporting.Error.name ~region:alias.region
               (Problem.Unused_type_variable { type_name; name }))
    in
    unbound_variables ~type_name ~params:alias.params [ alias.typedef ] @ Option.to_list unused
  in
  List.concat_map in_declaration (Canonical.Module.String_map.bindings m.type_declarations)
  @ List.concat_map in_alias (Canonical.Module.String_map.bindings m.type_aliases)

let recursive_aliases aliases =
  let expands_to (alias : Canonical.Typealias.t) =
    mentions alias.typedef
    |> List.filter_map (function Named name -> Some name | Variable _ -> None)
    |> Data.Name.Set.of_list
  in
  Canonical.Module.String_map.bindings aliases
  |> List.map snd
  |> Data.Components.of_graph
       ~name:(fun (alias : Canonical.Typealias.t) -> alias.name)
       ~depends_on:expands_to
  |> List.filter_map (function
       | Data.Components.Acyclic _ | Cyclic [] -> None
       | Cyclic ((first :: _) as members) ->
           let names = List.map (fun (alias : Canonical.Typealias.t) -> Data.Name.base alias.name) members in
           Some (Reporting.Error.name ~region:first.region (Problem.Recursive_alias { names })))

let exposed_names (exports : Exports.t) =
  Names.elements exports.terms @ Names.elements (Exports.type_names exports)

let brought_in_by dependency (item : Canonical.Exposed.item) :
    ((namespace * Names.t) list, Problem.t) result =
  let module_name = dependency.module_name in
  let hidden name =
    Problem.Not_exposed
      {
        module_name;
        name;
        near =
          Reporting.Suggest.nearest ~target:name (exposed_names dependency.exports)
          |> List.filteri (fun index _ -> index < 4);
      }
  in
  match item with
  | Value name when Names.mem name dependency.exports.terms ->
      Ok [ (Terms, Names.singleton name) ]
  | Value name -> Error (hidden name)
  | Type { name; ctors_exposed } -> begin
      let same_named_term =
        if Names.mem name dependency.exports.terms then
          [ (Terms, Names.singleton name) ]
        else []
      in
      match
        (By_name.find_opt name dependency.exports.types, ctors_exposed)
      with
      | None, _ -> Error (hidden name)
      | Some Exports.Alias, true -> Error (Problem.Alias_opened { place = In_import; type_name = name })
      | Some (Exports.Ctors_exposed ctors), true ->
          Ok [ (Types, Names.singleton name); (Terms, ctors) ]
      | Some (Exports.Alias | Ctors_hidden | Ctors_exposed _), false
      | Some Exports.Ctors_hidden, true ->
          Ok ((Types, Names.singleton name) :: same_named_term)
    end

let environment_of ~(dependencies : Canonical.Module.t list)
    (m : Canonical.Module.t) : env * error list =
  let homes_of (source : Canonical.Module.t) =
    Canonical.Module.String_map.fold
      (fun name (alias : Canonical.Typealias.t) homes ->
        let passed (parameter : Canonical.Typedef.Impl.t) =
          match parameter.body with
          | Canonical.Typedef.Kind.Tkind_var variable ->
              Some variable.thing
          | _ -> None
        in
        match alias.typedef.body with
        | Canonical.Typedef.Kind.Tkind_concrete
            { thing = Data.Name.Global { module_name; exported_name }; _ }
          when String.equal exported_name name
               && List.equal (Option.equal String.equal)
                    (List.map passed alias.typedef.parameters)
                    (List.map Option.some alias.params) ->
            By_name.add name module_name homes
        | _ -> homes)
      source.type_aliases By_name.empty
  in
  let with_natives (exports : Exports.t) (natives : Primitives.natives) =
    List.fold_left
      (fun (exports : Exports.t) name ->
        let constructors = Names.of_list (Primitives.constructors_of name) in
        {
          Exports.terms = Names.union constructors exports.terms;
          types =
            By_name.add name
              (if Names.is_empty constructors then Exports.Ctors_hidden else Exports.Ctors_exposed constructors)
              exports.types;
        })
      {
        exports with
        terms =
          List.fold_left
            (fun terms (operator : Primitives.operator) ->
              match operator with
              | Built_in operator -> Names.add operator terms
              | Function { operator; function_ } -> Names.add operator (Names.remove function_ terms))
            exports.terms natives.operators;
      }
      natives.type_names
  in
  let meanings ~module_name (natives : Primitives.natives) =
    List.map
      (fun (operator : Primitives.operator) ->
        match operator with
        | Built_in operator -> (operator, Data.Name.local operator)
        | Function { operator; function_ } ->
            (operator, Data.Name.global ~module_name ~exported_name:function_))
      natives.operators
    |> By_name.of_list
  in
  let known =
    List.fold_left
      (fun acc (source : Canonical.Module.t) ->
        let natives = Primitives.natives_of source.name in
        By_name.add source.name
          {
            module_name = source.name;
            exports = with_natives (Exports.of_module source) natives;
            natives = meanings ~module_name:source.name natives;
            homes = homes_of source;
          }
          acc)
      By_name.empty dependencies
  in
  let from_import env (import : Canonical.Import.t) =
    let module_name = import.module_name in
    let region = import.region in
    match By_name.find_opt module_name known with
    | None ->
        Reported.reject env ~region
          (Problem.Unknown_module
             {
               qualifier = module_name;
               near =
                 Reporting.Suggest.nearest ~target:module_name
                   (By_name.fold (fun known _ found -> known :: found) known [])
                 |> List.filteri (fun index _ -> index < 4);
             })
    | Some dependency ->
        let with_qualifier =
          {
            env with
            qualifiers =
              By_name.update
                (Option.value import.alias ~default:module_name)
                (fun known ->
                  Some
                    (Option.fold ~none:{ latest = dependency; earlier = [] }
                       ~some:(fun known ->
                         if
                           List.exists
                             (fun (seen : dependency) -> String.equal seen.module_name module_name)
                             (known.latest :: known.earlier)
                         then known
                         else { latest = dependency; earlier = known.latest :: known.earlier })
                       known))
                env.qualifiers;
          }
        in
        let bring env brought = brings_into_scope env brought dependency in
        begin
          match import.exposed with
          | Canonical.Exposed.All ->
              Reported.return
                (bring with_qualifier (all_exports dependency.exports))
          | Only items ->
              let take reported (item : Canonical.Exposed.item Data.Located.t) =
                Reported.bind reported ~f:(fun env ->
                    Reported.recover ~fallback:env ~region
                      (Result.map (bring env) (brought_in_by dependency item.thing)))
              in
              List.fold_left take (Reported.return with_qualifier) items
        end
  in
  let type_parameters =
    let declared ~name_of (source : Canonical.Module.t) known =
      let known =
        Canonical.Module.String_map.fold
          (fun name (declared : Canonical.Typedecl.t) known ->
            Data.Name.Map.add (name_of name) (List.length declared.params) known)
          source.type_declarations known
      in
      Canonical.Module.String_map.fold
        (fun name (alias : Canonical.Typealias.t) known ->
          Data.Name.Map.add (name_of name) (List.length alias.params) known)
        source.type_aliases known
    in
    let elsewhere (source : Canonical.Module.t) =
      declared source ~name_of:(fun exported_name ->
          Data.Name.global ~module_name:source.name ~exported_name)
    in
    List.fold_right elsewhere dependencies (Data.Name.Map.of_list Primitives.type_parameters) |> declared ~name_of:Data.Name.local m
  in
  let built_in names =
    List.filter_map
      (fun (name : Data.Name.t) ->
        match name with
        | Local _ -> None
        | Global { module_name; exported_name } ->
            Some (exported_name, { nearest = { via = module_name; home = module_name }; earlier = [] }))
      names
    |> By_name.of_list
  in
  let start =
    {
      term_scope =
        {
          visible =
            List.fold_left
              (fun known name -> Names.add name known)
              (Names.filter
                 (fun name -> Option.is_none (Data.Operator.Package.of_lexeme name))
                 (Exports.declared_terms m))
              (List.map fst Primitives.values);
          sources = built_in Primitives.constructors;
        };
      type_scope =
        {
          visible = Exports.declared_types m;
          sources = built_in (List.map fst Primitives.type_parameters);
        };
      qualifiers = By_name.empty;
      platform_kernel = (fun _ -> None);
      type_parameters;
    }
  in
  let misused_exports =
    let opened (item : Canonical.Exposed.item Data.Located.t) =
      match item.thing with
      | Type { name; ctors_exposed = true }
        when Canonical.Module.String_map.mem name m.type_aliases ->
          Some
            (Reporting.Error.name ~region:item.region
               (Problem.Alias_opened { place = In_export; type_name = name }))
      | Type _ | Value _ -> None
    in
    let written (item : Canonical.Exposed.item Data.Located.t) =
      match item.thing with Value name | Type { name; _ } -> Data.Located.at item.region name
    in
    let repeated names =
      let _, repeated =
        List.fold_left
          (fun (seen, repeated) (name : string Data.Located.t) ->
            if Names.mem name.thing seen then
              ( seen,
                Reporting.Error.name ~region:name.region
                  (Problem.Duplicate_export { name = name.thing })
                :: repeated )
            else (Names.add name.thing seen, repeated))
          (Names.empty, []) names
      in
      List.rev repeated
    in
    match m.exports with
    | Canonical.Exposed.All -> []
    | Only items -> List.filter_map opened items @ repeated (List.map written items)
  in
  let unknown_exports =
    let missing kind ~known ~own name =
      if Names.mem name known then None
      else
        Some
          (Problem.Unknown_export
             {
               kind;
               name;
               near =
                 Reporting.Suggest.nearest ~target:name (Names.elements own)
                 |> List.filteri (fun index _ -> index < 4);
             })
    in
    match m.exports with
    | Canonical.Exposed.All -> []
    | Only items ->
        List.filter_map
          (fun (item : Canonical.Exposed.item Data.Located.t) ->
            Option.map
              (Reporting.Error.name ~region:item.region)
              begin
                match item.thing with
                | Value name ->
                    missing Problem.Value
                      ~known:(Exports.declared_terms m)
                      ~own:(Exports.declared_values m) name
                | Type { name; ctors_exposed = _ } ->
                    missing Problem.Type ~known:(Exports.declared_types m)
                      ~own:(Exports.declared_types m) name
              end)
          items
  in
  let env, errors =
    List.fold_left
      (fun (env, errors) (import : Canonical.Import.t) ->
        let env, problems = Reported.collect (from_import env import) in
        (env, List.rev_append problems errors))
      (start, List.rev (misused_exports @ unknown_exports)) m.imports
  in
  (env, List.rev errors)

let nearest ~target candidates =
  Reporting.Suggest.nearest ~target candidates
  |> List.filteri (fun index _ -> index < 4)

let visible_names env namespace =
  let scope = scope_of env namespace in
  let locals = Names.elements scope.visible in
  let brought = By_name.fold (fun name _ found -> name :: found) scope.sources [] in
  let qualified_names =
    By_name.fold
      (fun qualifier { latest; earlier } found ->
        List.fold_left
          (fun found (dependency : dependency) ->
            let names =
              match namespace with
              | Terms -> dependency.exports.terms
              | Types -> Exports.type_names dependency.exports
            in
            Names.fold (fun name found -> (qualifier ^ "." ^ name) :: found) names found)
          found (latest :: earlier))
      env.qualifiers []
  in
  locals @ brought @ qualified_names

let starts_with_an_upper_case text =
  String.length text > 0 && Char.equal (Char.uppercase_ascii text.[0]) text.[0]

let unknown env namespace ?(prefix = Reporting.Name_error.No_prefix) name =
  let near = nearest ~target:(Data.Name.base name) (visible_names env namespace) in
  match (namespace, Data.Name.base name) with
  | Types, _ -> Problem.Unknown_type { name; prefix; near }
  | Terms, written when starts_with_an_upper_case written ->
      Problem.Unknown_constructor { name; prefix; near }
  | Terms, _ -> Problem.Unbound_value { name; prefix; near }

let refers_to env namespace (name : Data.Name.t) :
    (Data.Name.t, Problem.t) result =
  match name with
  | Local text -> begin
      let scope = scope_of env namespace in
      match
        (Names.mem text scope.visible, By_name.find_opt text scope.sources)
      with
      | true, _ -> Ok name
      | false, None -> Error (unknown env namespace name)
      | false, Some { nearest; earlier = [] } ->
          Ok (Data.Name.global ~module_name:nearest.via ~exported_name:text)
      | false, Some { nearest; earlier } ->
          Error
            (Ambiguous
               {
                 name = text;
                 modules =
                   List.rev_map (fun origin -> origin.via) (nearest :: earlier);
               })
    end
  | Global { module_name = qualifier; exported_name } -> begin
      match By_name.find_opt qualifier env.qualifiers with
      | None -> Error (unknown env namespace ~prefix:(Unknown_prefix qualifier) name)
      | Some { latest; earlier } -> begin
          let candidates = latest :: earlier in
          match
            List.filter
              (fun (dependency : dependency) ->
                exports_include dependency.exports namespace exported_name)
              candidates
          with
          | [ { module_name; natives; _ } ] ->
              Ok
                (Option.value (By_name.find_opt exported_name natives)
                   ~default:(Data.Name.global ~module_name ~exported_name))
          | [] ->
              let near =
                Reporting.Suggest.nearest ~target:exported_name
                  (List.concat_map
                     (fun (dependency : dependency) ->
                       Names.elements dependency.exports.terms
                       @ Names.elements (Exports.type_names dependency.exports))
                     candidates)
                |> List.filteri (fun index _ -> index < 4)
              in
              let prefix = Reporting.Name_error.Known_prefix latest.module_name in
              Error
                begin
                  match namespace with
                  | Types -> Problem.Unknown_type { name; prefix; near }
                  | Terms when starts_with_an_upper_case exported_name ->
                      Problem.Unknown_constructor { name; prefix; near }
                  | Terms -> Problem.Unbound_value { name; prefix; near }
                end
          | providers ->
              Error
                (Ambiguous
                   {
                     name = qualifier ^ "." ^ exported_name;
                     modules =
                       List.rev_map (fun (dependency : dependency) -> dependency.module_name) providers;
                   })
        end
    end

let resolve env namespace (name : Data.Name.t Data.Located.t) =
  Reported.recover ~fallback:name.thing ~region:name.region
    (refers_to env namespace name.thing)

module Resolution = struct
  type 'a t = 'a Reported.t
  type scope = env

  let arrange expr = expr

  let return = Reported.return
  let map = Reported.map
  let both = Reported.both
  let bind_scope env (binders : Scope.binders) inner =
    let scope = env.term_scope in
    let visible =
      Scope.Binders.fold
        (fun name _ visible -> Names.add name visible)
        binders.names scope.visible
    in
    let complain ~about binders reported =
      Scope.Binders.fold
        (fun name region reported ->
          Reported.bind reported ~f:(fun value -> Reported.reject value ~region (about name)))
        binders reported
    in
    inner { env with term_scope = { scope with visible } }
    |> complain binders.repeated ~about:(fun name -> Problem.Duplicate_binder { name })
    |> complain
         (Scope.Binders.filter
            (fun name _ -> Names.mem name scope.visible && not (String.starts_with ~prefix:"$" name))
            binders.names)
         ~about:(fun name -> Problem.Shadow { name })

  let reference env (name : Data.Name.t Data.Located.t) =
    let same expr = Data.Located.at name.region expr in
    match Data.Kernel.referred_to_by name.thing with
    | Known kernel -> Reported.return (same (Canonical.Expr.Expr_kernel kernel))
    | Unknown { name = inside; module_name; exported_name } -> begin
        match env.platform_kernel inside with
        | Some arity ->
            Reported.return
              (same
                 (Canonical.Expr.Expr_kernel
                    (Platform { name = inside; arity })))
        | None ->
            Reported.reject
              (same (Canonical.Expr.Expr_ident name.thing))
              ~region:name.region
              (Problem.Unknown_kernel { module_name; exported_name })
      end
    | Not_kernel ->
        Reported.map (resolve env Terms name) ~f:(fun resolve ->
            same (Canonical.Expr.Expr_ident resolve))

  let definition _ (name : string Data.Located.t) ~(written : Canonical.Expr.t) resolved =
    match written.thing with
    | Expr_lambda _ -> resolved
    | _ when Scope.Names.mem (Data.Name.local name.thing) (Scope.Mentioned.expression Scope.Names.empty written) ->
        Reported.bind resolved ~f:(fun value ->
            Reported.reject value ~region:name.region (Problem.Recursive_value { names = [ name.thing ] }))
    | _ -> resolved

  let constructor env name = resolve env Terms name
  let type_reference env ~parameters name =
    Reported.bind (resolve env Types name) ~f:(fun resolved ->
        let given = List.length parameters in
        Data.Name.Map.find_opt resolved env.type_parameters
        |> Option.fold ~none:(Reported.return resolved) ~some:(fun expects ->
               if Int.equal expects given then Reported.return resolved
               else
                 {
                   Reported.value = resolved;
                   problems =
                     [
                       Reporting.Error.type_ ~region:name.region
                         (Reporting.Type_error.Bad_arity { thing = A_type; name = resolved; expects; given });
                     ];
                 }))
end

module Resolving = Scope.Traversal (Resolution)

let declared_arity (t : Canonical.Typedef.Impl.t) =
  match t.body with
  | Canonical.Typedef.Kind.Tkind_function { arguments; _ } ->
      List.length arguments
  | Tkind_var _ | Tkind_concrete _ | Tkind_unit | Tkind_record _ | Tkind_tuple _
    ->
      0

let agreeing_with_its_kernel (declaration : Canonical.Declaration.t) =
  let region = declaration.body_part.name.region in
  match declaration.body_part.expr.thing with
  | Canonical.Expr.Expr_kernel kernel -> begin
      match declaration.type_part_data with
      | None ->
          Reported.reject declaration ~region
            (Problem.Kernel_needs_annotation
               { name = declaration.body_part.name.thing })
      | Some type_part ->
          let written_arity = declared_arity type_part.type_alias in
          let kernel = Data.Kernel.arity kernel in
          if written_arity = kernel then Reported.return declaration
          else
            Reported.reject declaration ~region
              (Problem.Kernel_arity_mismatch { declared = written_arity; kernel })
    end
  | Expr_char _ | Expr_shader _ | Expr_string _ | Expr_int _ | Expr_float _
  | Expr_list _ | Expr_cons _ | Expr_tuple _ | Expr_let _ | Expr_if_then_else _
  | Expr_record_update _ | Expr_apply _ | Expr_ident _ | Expr_pattern _
  | Expr_let_pattern _ | Expr_let_group _
  | Expr_accessor _ | Expr_access _ | Expr_record_extend _
  | Expr_record_select _ | Expr_record_empty | Expr_unit | Expr_lambda _ ->
      Reported.return declaration

let resolve_values declarations ~f =
  let outcome, errors =
    List.fold_left
      (fun (values, errors) declaration ->
        let value, problems = f declaration in
        (value :: values, List.rev_append problems errors))
      ([], []) declarations
  in
  (List.rev outcome, List.rev errors)

let resolve_declarations map ~f =
  let outcome, errors =
    Canonical.Module.String_map.fold
      (fun name value (acc, errors) ->
        let value, problems = f name value in
        ( Canonical.Module.String_map.add name value acc,
          List.rev_append problems errors ))
      map
      (Canonical.Module.String_map.empty, [])
  in
  (outcome, List.rev errors)

let in_module ~platform_kernel ~(dependencies : Canonical.Module.t list)
    (m : Canonical.Module.t) : (Canonical.Module.t, error list) result =
  let open Reported.Syntax in
  let env, import_errors = environment_of ~dependencies m in
  let env = { env with platform_kernel } in
  let top_declarations, declaration_errors =
    resolve_values m.top_declarations
      ~f:(fun (d : Canonical.Declaration.t) ->
        Reported.collect
          (let* declaration =
             Resolving.declaration env (Scope.Arranged.declaration () d)
           in
           agreeing_with_its_kernel declaration))
  in
  let type_declarations, type_errors =
    resolve_declarations m.type_declarations
      ~f:(fun name (td : Canonical.Typedecl.t) ->
        let ctor (ctor : Canonical.Typedecl.type_ctor) =
          let+ data = Resolving.each ctor.data ~f:(Resolving.type_expression env) in
          { ctor with data }
        in
        Reported.collect
          (let+ ctors = Resolving.each td.ctors ~f:ctor in
           { td with ctors }))
  in
  let type_aliases, alias_errors =
    resolve_declarations m.type_aliases
      ~f:(fun name (ta : Canonical.Typealias.t) ->
        Reported.collect
          (let+ typedef = Resolving.type_expression env ta.typedef in
           { ta with typedef }))
  in
  let errors =
    import_errors @ duplicate_declarations m @ misused_type_variables m @ declaration_errors
    @ type_errors @ alias_errors @ recursive_aliases type_aliases
  in
  match errors with
  | [] -> Ok { m with top_declarations; type_declarations; type_aliases }
  | _ -> Error errors
