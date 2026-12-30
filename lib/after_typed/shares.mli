(** How many arguments a function takes before it does any work, where that is fewer than its type says. *)
type arities = int Data.Name.Map.t

(** The arities and those of more declarations, under the names that [name] gives them. *)
val learn : name:(Optimized.Declaration.t -> Data.Name.t) -> arities -> Optimized.Declaration.t list -> arities

(** Gives every function all the arguments of its type at once, unless it works before it has them all. *)
val saturate : arities:arities -> Optimized.Declaration.t list -> Optimized.Declaration.t list
