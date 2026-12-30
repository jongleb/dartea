type view = Before | After
type item = One | Two | Three

module[@tla.model] Model = struct
  type t = (view, item) Rows.t

  let init : t = Rows.empty Before
  let add (state : t) item : t = if List.length state.items < 3 then Rows.want state.view (state.items @ [ item ]) state else state

  let drop (state : t) : t =
    match state.items with [] -> state | _ :: items -> Rows.want state.view items state

  let look (state : t) view : t = Rows.want view state.items state
  let start (state : t) : t = Rows.start state
  let step (state : t) : t = Rows.step state

  let[@tla.invariant] every_row_shows_its_item (state : t) =
    List.for_all (fun (row : (view, item) Rows.row) -> row.shown = (state.drawn_by, row.item)) state.rows

  let[@tla.invariant] the_page_shows_the_model (state : t) =
    match state.phase with
    | Drawn -> List.map (fun (row : (view, item) Rows.row) -> row.shown) state.rows = List.map (fun item -> (state.view, item)) state.items
    | Stale | Walk _ -> true

  let[@tla.invariant] a_walk_loses_no_item (state : t) =
    match state.phase with
    | Walk { kept; rest; _ } -> List.rev (List.map (fun (row : (view, item) Rows.row) -> row.item) kept) @ rest = state.items
    | Stale | Drawn -> true

  let[@tla.invariant] the_same_view_never_runs_more_than_it_shows (state : t) =
    match state.phase with Drawn -> state.runs <= List.length state.items | Stale | Walk _ -> true
end
