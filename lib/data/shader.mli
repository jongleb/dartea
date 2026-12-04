(** The GLSL types a shader input may have, as Elm reads them. *)
type input = Int | Float | Vec2 | Vec3 | Vec4 | Mat4 | Texture [@@deriving show, equal]

(** Where a top-level GLSL declaration lives. *)
type storage = Attribute | Uniform | Varying [@@deriving show, equal]

(** A [[glsl| … |]] block: its source and its typed inputs. *)
type t [@@deriving show]

val make : source:string -> (storage * input * string) list -> t
val source : t -> string
val inputs : storage -> t -> (string * input) list
