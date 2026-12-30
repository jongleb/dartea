type count = One | Several

(** How a value of a declared type stands at run time. *)
type layout = Bare | Block

(** An object is told from another by where it was made. *)
type 'held value = Itself of 'held | Object of { place : int; held : 'held }

let layout ~constructors ~fields =
  match (constructors, fields) with One, One -> Bare | One, Several | Several, (One | Several) -> Block

let build layout ~place held = match layout with Bare -> Itself held | Block -> Object { place; held }
let opened value = match value with Itself held -> held | Object { held; _ } -> held

let same one other =
  match (one, other) with
  | Itself one, Itself other -> one = other
  | Object one, Object other -> one.place = other.place
  | Itself _, Object _ | Object _, Itself _ -> false
