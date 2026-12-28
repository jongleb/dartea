type input =
  | Int [@rename "int"]
  | Float [@rename "float"]
  | Vec2 [@rename "vec2"]
  | Vec3 [@rename "vec3"]
  | Vec4 [@rename "vec4"]
  | Mat4 [@rename "mat4"]
  | Texture [@rename "sampler2D"]
[@@deriving show, enumerate, equal, to_string]

let input_of_string written =
  List.find_opt (fun input -> String.equal (string_of_input input) written) all_of_input

type storage = Attribute | Uniform | Varying [@@deriving show, equal]

type t = {
  source : string;
  attributes : (string * input) list;
  uniforms : (string * input) list;
  varyings : (string * input) list;
}
[@@deriving show]

let make ~source declarations =
  let declared wanted =
    List.filter_map
      (fun (storage, input, name) ->
        if equal_storage storage wanted then Some (name, input) else None)
      declarations
    |> List.stable_sort (fun (one, _) (other, _) -> String.compare one other)
    |> List.fold_left
         (fun kept (name, input) ->
           match kept with
           | (previous, _) :: _ when String.equal previous name -> kept
           | _ -> (name, input) :: kept)
         []
    |> List.rev
  in
  {
    source = String.concat "" (String.split_on_char '\r' source);
    attributes = declared Attribute;
    uniforms = declared Uniform;
    varyings = declared Varying;
  }

let source shader = shader.source

let inputs storage shader =
  match storage with
  | Attribute -> shader.attributes
  | Uniform -> shader.uniforms
  | Varying -> shader.varyings
