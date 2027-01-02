(** A function that puts one row in front of the rows that it is given. *)
type step = private {
  known : Optimized.Declaration.param list;
  item : Optimized.Expr.expr_lambda_param;
  row : Optimized.Expr.t;
}

val step_of : Optimized.Declaration.t -> step option

(** A map that stands for a fold, and the names that are open inside it. *)
type map = private { map : Optimized.Expr.t; bound : Data.Name.Set.t }

(** A fold that only puts a row for every item in front of the rest, as a map over the list of the items. *)
val map_of :
  step:(Data.Name.t -> step option) ->
  own:Optimized.Declaration.t Data.Name.Map.t ->
  imported:(Data.Name.t -> Typed.Type.t option) ->
  bound:Data.Name.Set.t ->
  Optimized.Expr.t ->
  map option
