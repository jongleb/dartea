(** A part of a value: the name that holds the value and the fields that lead from it to the part. *)
module Part : sig
  type t [@@deriving equal]

  val whole : Data.Name.t -> t
  val root : t -> Data.Name.t

  val fields : t -> string list
end

(** What a local name stands for: a part of something in scope, or a value made on the way. *)
type meaning = Part of Part.t | Made

(** The most parts worth watching: beyond them a parameter is read whole. *)
val limit : int

(** What every function of a module reads of each of its parameters. *)
type summaries

val summaries : Optimized.Declaration.t list -> summaries

(** The summaries of no function: a call reads its arguments whole. *)
val unknown : summaries

val part : meanings:meaning Data.Name.Map.t -> Optimized.Expr.t -> Part.t option
val of_expression : summaries:summaries -> meanings:meaning Data.Name.Map.t -> Optimized.Expr.t -> Part.t list
