(** What one function reads itself and which functions it hands the model to. *)
type ('name, 'field) body = { own : 'field list; calls : 'name list }

(** The fields that one function is known to read so far. *)
type ('name, 'field) summary = { name : 'name; found : 'field list }

(** A hole that shows what the first function makes of the model. *)
type 'field page = { watched : 'field list; held : 'field list; shown : 'field list; ran : bool }

let start names = List.map (fun name -> { name; found = [] }) names

let grown (body : ('name, 'field) body) summaries summary =
  let called = List.filter (fun one -> List.mem one.name body.calls) summaries in
  let reads = body.own @ List.concat_map (fun one -> one.found) called in
  { summary with found = List.fold_left (fun found field -> if List.mem field found then found else found @ [ field ]) summary.found reads }

(** [on] are the fields that differ from the first model, [fresh] is what the view makes of them. *)
let draw ~on ~fresh page =
  if List.exists (fun field -> List.mem field on <> List.mem field page.held) page.watched then
    { page with held = on; shown = fresh; ran = true }
  else { page with ran = false }
