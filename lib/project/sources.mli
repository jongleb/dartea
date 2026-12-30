type t

val load :
  provided:string list -> Fpath.t -> (t, Diagnostic.Failure.t) result

val of_list : Elm_file.t list -> t
val files : t -> Elm_file.t list

(** The file that a path leads to, however the path is written. *)
val at : path:string -> t -> Elm_file.t option

val distinct : Elm_file.t list -> unit
