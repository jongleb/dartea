(** Writes constants where a template needs them, and turns folds that only gather rows into maps. *)
val declarations :
  imported:(Data.Name.t -> Typed.Type.t option) -> Optimized.Declaration.t list -> Optimized.Declaration.t list
