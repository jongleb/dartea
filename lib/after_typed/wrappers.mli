(** Takes a constructor away where its type has one constructor with one field. *)

val erase : Optimized.Typedecl.t list -> Optimized.Declaration.t -> Optimized.Declaration.t
