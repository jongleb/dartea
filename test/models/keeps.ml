(** A page whose rows come from a list that is made from one part of the model and drawn with another. *)
type ('part, 'view) t = {
  part : 'part;
  view : 'view;
  watched : ('part * 'view) option;  (** What the hole was last drawn for. *)
  gathered_for : 'part option;
  list : 'part option;  (** The list, known by the part that it was made from. *)
  page : ('part * 'view) option;
  made : int;  (** The lists made since the part last changed or the page was renewed. *)
}

let empty part view =
  { part; view; watched = None; gathered_for = None; list = None; page = None; made = 0 }

let change part state = if state.part = part then state else { state with part; made = 0 }
let look view state = { state with view }
let renew state = { state with watched = None; gathered_for = None; made = 0 }

let gather state =
  if state.gathered_for = Some state.part then state
  else { state with gathered_for = Some state.part; list = Some state.part; made = state.made + 1 }

let draw state =
  if state.watched = Some (state.part, state.view) then state
  else
    let gathered = gather state in
    {
      gathered with
      watched = Some (state.part, state.view);
      page = Option.map (fun list -> (list, state.view)) gathered.list;
    }
