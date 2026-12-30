(** What one function reads itself and which functions it hands the model to. *)
type ('name, 'field) body = { own : 'field list; calls : 'name list }

type ('name, 'field) walk = { todo : 'name list; seen : 'name list; found : 'field list }

(** A hole that shows what the first function makes of the model. *)
type 'field page = { watched : 'field list; held : 'field list; shown : 'field list; ran : bool }

let start first = { todo = [ first ]; seen = []; found = [] }

let step (body : ('name, 'field) body) walk =
  match walk.todo with
  | [] -> walk
  | name :: todo when List.mem name walk.seen -> { walk with todo }
  | name :: todo -> { todo = body.calls @ todo; seen = name :: walk.seen; found = body.own @ walk.found }

(** [on] are the fields that differ from the first model, [fresh] is what the view makes of them. *)
let draw ~on ~fresh page =
  if List.exists (fun field -> List.mem field on <> List.mem field page.held) page.watched then
    { page with held = on; shown = fresh; ran = true }
  else { page with ran = false }
