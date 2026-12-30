(** A row on the page: the item it was made for and what its node shows. *)
type ('view, 'item) row = { item : 'item; shown : 'view * 'item }

type ('view, 'item) walk = { kept : ('view, 'item) row list; held : ('view, 'item) row list; rest : 'item list }

type ('view, 'item) phase =
  | Stale
  | Walk of ('view, 'item) walk
  | Drawn

type ('view, 'item) t = {
  view : 'view;
  items : 'item list;
  drawn_by : 'view;
  rows : ('view, 'item) row list;
  runs : int;
  phase : ('view, 'item) phase;
}

let empty view = { view; items = []; drawn_by = view; rows = []; runs = 0; phase = Drawn }

let want view items state =
  match state.phase with
  | Stale | Drawn -> { state with view; items; phase = Stale }
  | Walk _ -> state

let start state =
  match state.phase with
  | Stale -> { state with runs = 0; phase = Walk { kept = []; held = state.rows; rest = state.items } }
  | Walk _ | Drawn -> state

let step state =
  let made item = { item; shown = (state.view, item) } in
  match state.phase with
  | Stale | Drawn -> state
  | Walk { kept; rest = []; _ } -> { state with rows = List.rev kept; drawn_by = state.view; phase = Drawn }
  | Walk { kept; held = row :: held; rest = item :: rest } when row.item = item && state.drawn_by = state.view ->
      { state with phase = Walk { kept = row :: kept; held; rest } }
  | Walk { kept; held = _ :: held; rest = item :: rest } ->
      { state with runs = state.runs + 1; phase = Walk { kept = made item :: kept; held; rest } }
  | Walk { kept; held = []; rest = item :: rest } ->
      { state with runs = state.runs + 1; phase = Walk { kept = made item :: kept; held = []; rest } }
