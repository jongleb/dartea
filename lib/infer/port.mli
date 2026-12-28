type t =
  | Outgoing of Typed.Type.t
  | Incoming of Typed.Type.t  (** The type of the values that cross the port. *)

val check : name:string -> Typed.Type.t -> (t, Reporting.Type_error.t) result
