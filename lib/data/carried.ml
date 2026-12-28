(** What crosses to JavaScript and back. *)
type t =
  | Int
  | Float
  | Bool
  | String
  | Unit
  | Json
  | Maybe of t
  | List of t
  | Array of t
  | Tuple of t list
  | Record of (string * t) list
[@@deriving show]
