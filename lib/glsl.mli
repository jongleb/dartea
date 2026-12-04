(** Where a shader runs. *)
type stage = Vertex | Fragment

(** Why two shaders cannot be drawn together, as the type of WebGL.entity refuses them. *)
type mismatch =
  | Fragment_attributes of string list  (** The fragment shader declares attributes. *)
  | Varying_alone of { name : string; stage : stage }  (** Only one shader declares this varying. *)
  | Varying_differs of { name : string; vertex : Data.Shader.input; fragment : Data.Shader.input }
  | Uniform_differs of { name : string; vertex : Data.Shader.input; fragment : Data.Shader.input }

(** Why the data given to an entity does not fit its shaders. *)
type gap =
  | Missing of { storage : Data.Shader.storage; name : string; wanted : Data.Shader.input }
  | Wrong of {
      storage : Data.Shader.storage;
      name : string;
      wanted : Data.Shader.input;
      given : Data.Shader.input;
    }

(** A vertex and a fragment shader that fit together. *)
type program

(** A program with a mesh and uniforms that fit it. *)
type entity

val parse : file:string -> string -> (Data.Shader.t, string) result
val link : vertex:Data.Shader.t -> fragment:Data.Shader.t -> (program, mismatch list) result
val attributes : program -> (string * Data.Shader.input) list
val uniforms : program -> (string * Data.Shader.input) list

val entity :
  program ->
  attributes:(string * Data.Shader.input) list ->
  uniforms:(string * Data.Shader.input) list ->
  (entity, gap list) result

val sources : entity -> string * string
val mismatch_text : mismatch -> string
val gap_text : gap -> string
