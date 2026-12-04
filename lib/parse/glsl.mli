(** Where a GLSL block went wrong, as Parsec counts it inside the block. *)
type problem = { row : int; column : int; lines : string list }

val declarations : string -> (Data.Shader.t, problem) result
