type t =
  | Outgoing of Primitives.Carried.t
  | Incoming of Primitives.Carried.t  (** The type of the values that cross the port. *)

val check : name:string -> Typed.Type.t -> (t, Reporting.Type_error.t) result
val wire : t -> Canonical.Declaration.t -> Canonical.Declaration.t
