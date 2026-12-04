type stage = Vertex | Fragment

type mismatch =
  | Fragment_attributes of string list
  | Varying_alone of { name : string; stage : stage }
  | Varying_differs of { name : string; vertex : Data.Shader.input; fragment : Data.Shader.input }
  | Uniform_differs of { name : string; vertex : Data.Shader.input; fragment : Data.Shader.input }

type gap =
  | Missing of { storage : Data.Shader.storage; name : string; wanted : Data.Shader.input }
  | Wrong of {
      storage : Data.Shader.storage;
      name : string;
      wanted : Data.Shader.input;
      given : Data.Shader.input;
    }

type program = {
  vertex : Data.Shader.t;
  fragment : Data.Shader.t;
  attributes : (string * Data.Shader.input) list;
  uniforms : (string * Data.Shader.input) list;
}

type entity = { program : program }

let parse ~file source =
  Result.map_error
    (fun ({ row; column; lines } : Parse.Glsl.problem) ->
      let start =
        List.filteri (fun index _ -> index < row - 1) (String.split_on_char '\n' source)
        |> List.fold_left (fun offset line -> offset + String.length line + 1) 0
      in
      let at = { Data.Region.offset = start + column - 1; line = row; column } in
      Reporting.Report.to_string ~colours:false
        (Reporting.Sources.report
           (Reporting.Sources.of_list [ (file, source) ])
           (Reporting.Error.syntax
              ~region:{ Data.Region.file; start = at; stop = { at with column = column + 1 } }
              (Reporting.Syntax_error.Shader_problem { lines }))))
    (Parse.Glsl.declarations source)

let link ~vertex ~fragment =
  let declared storage shader = Data.Shader.inputs storage shader in
  let attributes =
    match declared Attribute fragment with
    | [] -> []
    | found -> [ Fragment_attributes (List.map fst found) ]
  in
  let varyings =
    let alone ~stage ~other shader =
      List.filter_map
        (fun (name, _) ->
          Option.fold ~none:(Some (Varying_alone { name; stage })) ~some:(fun _ -> None)
            (List.assoc_opt name (declared Varying other)))
        (declared Varying shader)
    in
    alone ~stage:Vertex ~other:fragment vertex
    @ alone ~stage:Fragment ~other:vertex fragment
    @ List.filter_map
        (fun (name, vertex_input) ->
          Option.bind (List.assoc_opt name (declared Varying fragment)) (fun fragment_input ->
              if Data.Shader.equal_input vertex_input fragment_input then None
              else Some (Varying_differs { name; vertex = vertex_input; fragment = fragment_input })))
        (declared Varying vertex)
  in
  let uniforms =
    List.filter_map
      (fun (name, vertex_input) ->
        Option.bind (List.assoc_opt name (declared Uniform fragment)) (fun fragment_input ->
            if Data.Shader.equal_input vertex_input fragment_input then None
            else Some (Uniform_differs { name; vertex = vertex_input; fragment = fragment_input })))
      (declared Uniform vertex)
  in
  match attributes @ varyings @ uniforms with
  | [] ->
      Ok
        {
          vertex;
          fragment;
          attributes = declared Attribute vertex;
          uniforms =
            declared Uniform vertex
            @ List.filter
                (fun (name, _) -> Option.is_none (List.assoc_opt name (declared Uniform vertex)))
                (declared Uniform fragment);
        }
  | found -> Error found

let attributes program = program.attributes
let uniforms program = program.uniforms

let entity program ~attributes ~uniforms =
  let gaps storage ~wanted ~given =
    List.filter_map
      (fun (name, wanted) ->
        match List.assoc_opt name given with
        | None -> Some (Missing { storage; name; wanted })
        | Some found when Data.Shader.equal_input found wanted -> None
        | Some found -> Some (Wrong { storage; name; wanted; given = found }))
      wanted
  in
  match
    gaps Attribute ~wanted:program.attributes ~given:attributes
    @ gaps Uniform ~wanted:program.uniforms ~given:uniforms
  with
  | [] -> Ok { program }
  | found -> Error found

let sources entity =
  (Data.Shader.source entity.program.vertex, Data.Shader.source entity.program.fragment)

let written (input : Data.Shader.input) =
  match input with
  | Int -> "an int"
  | Float -> "a float"
  | Vec2 -> "a vec2"
  | Vec3 -> "a vec3"
  | Vec4 -> "a vec4"
  | Mat4 -> "a mat4"
  | Texture -> "a sampler2D"

let mismatch_text mismatch =
  match mismatch with
  | Fragment_attributes names ->
      "The fragment shader declares the attributes " ^ String.concat ", " names
      ^ ", but only the vertex shader can read attributes."
  | Varying_alone { name; stage } ->
      let declaring, other =
        match stage with Vertex -> ("vertex", "fragment") | Fragment -> ("fragment", "vertex")
      in
      "The " ^ declaring ^ " shader declares the varying " ^ name ^ ", but the " ^ other
      ^ " shader does not. Both shaders must declare the same varyings."
  | Varying_differs { name; vertex; fragment } ->
      "The varying " ^ name ^ " is " ^ written vertex ^ " in the vertex shader but "
      ^ written fragment ^ " in the fragment shader."
  | Uniform_differs { name; vertex; fragment } ->
      "The uniform " ^ name ^ " is " ^ written vertex ^ " in the vertex shader but "
      ^ written fragment ^ " in the fragment shader."

let gap_text gap =
  let kind (storage : Data.Shader.storage) =
    match storage with
    | Attribute -> ("attribute", "the mesh has", "the mesh gives")
    | Uniform -> ("uniform", "the uniforms have", "the uniforms give")
    | Varying -> ("varying", "the shaders have", "the shaders give")
  in
  match gap with
  | Missing { storage; name; wanted } ->
      let what, having, _ = kind storage in
      "The shaders read the " ^ what ^ " " ^ name ^ " as " ^ written wanted ^ ", but " ^ having
      ^ " no " ^ name ^ "."
  | Wrong { storage; name; wanted; given } ->
      let what, _, giving = kind storage in
      "The shaders read the " ^ what ^ " " ^ name ^ " as " ^ written wanted ^ ", but " ^ giving
      ^ " it as " ^ written given ^ "."
