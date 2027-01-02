(** A fold that only puts a row for every item in front of the rest, as a map over the list of the items. *)
val map_of :
  own:Optimized.Declaration.t Data.Name.Map.t ->
  imported:(Data.Name.t -> Typed.Type.t option) ->
  bound:Data.Name.Set.t ->
  Optimized.Expr.t ->
  Optimized.Expr.t option
