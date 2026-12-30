type name = First | Second | Third
type field = Teas | Cart

module[@tla.model] Model = struct
  type phase =
    | Writing
    | Settling of (name, field) Reads.summary list
    | Showing of { page : field Reads.page; before : field list; drawn : bool }

  type t = {
    first : (name, field) Reads.body;
    second : (name, field) Reads.body;
    third : (name, field) Reads.body;
    on : field list;
    phase : phase;
  }

  let empty : (name, field) Reads.body = { own = []; calls = [] }
  let init : t = { first = empty; second = empty; third = empty; on = []; phase = Writing }

  let body (state : t) name =
    match name with First -> state.first | Second -> state.second | Third -> state.third

  let[@tla.ignore] put (state : t) name (body : (name, field) Reads.body) : t =
    match name with
    | First -> { state with first = body }
    | Second -> { state with second = body }
    | Third -> { state with third = body }

  let read (state : t) name field : t =
    let held = body state name in
    match state.phase with
    | Writing when not (List.mem field held.own || List.mem Teas held.own) -> put state name { held with own = field :: held.own }
    | Writing | Settling _ | Showing _ -> state

  let call (state : t) name other : t =
    let held = body state name in
    let room = match name with First -> 2 | Second | Third -> 1 in
    match state.phase with
    | Writing when List.length held.calls < room && not (List.mem other held.calls || List.mem First held.calls) ->
        put state name { held with calls = other :: held.calls }
    | Writing | Settling _ | Showing _ -> state

  let reads (state : t) field name = List.mem field (body state name).own

  let reaches (state : t) field =
    reads state field First
    || List.exists
         (fun one ->
           reads state field one || List.exists (fun two -> reads state field two) (body state one).calls)
         state.first.calls

  let fresh (state : t) = List.filter (fun field -> reaches state field) state.on

  let compile (state : t) : t =
    match state.phase with
    | Writing -> { state with phase = Settling (Reads.start [ First; Second; Third ]) }
    | Settling _ | Showing _ -> state

  let step (state : t) : t =
    match state.phase with
    | Settling summaries ->
        let next = List.map (fun (one : (name, field) Reads.summary) -> Reads.grown (body state one.name) summaries one) summaries in
        if next = summaries then
          let watched =
            List.concat_map (fun (one : (name, field) Reads.summary) -> if one.name = First then one.found else []) summaries
          in
          { state with phase = Showing { page = { watched; held = []; shown = []; ran = false }; before = []; drawn = true } }
        else { state with phase = Settling next }
    | Writing | Showing _ -> state

  let change (state : t) field : t =
    match state.phase with
    | Showing { page; before; drawn } ->
        let on =
          if List.mem field state.on then List.filter (fun one -> one <> field) state.on
          else List.filter (fun one -> one = field || List.mem one state.on) [ Teas; Cart ]
        in
        { state with on; phase = Showing { page; before = (if drawn then state.on else before); drawn = false } }
    | Writing | Settling _ -> state

  let draw (state : t) : t =
    match state.phase with
    | Showing { page; before; drawn = false } ->
        { state with phase = Showing { page = Reads.draw ~on:state.on ~fresh:(fresh state) page; before; drawn = true } }
    | Showing { drawn = true; _ } | Writing | Settling _ -> state

  let[@tla.invariant] the_page_shows_the_model (state : t) =
    match state.phase with
    | Showing { page; drawn = true; _ } -> page.shown = fresh state
    | Showing { drawn = false; _ } | Writing | Settling _ -> true

  let[@tla.invariant] only_what_is_read_is_watched (state : t) =
    match state.phase with
    | Showing { page; _ } -> List.for_all (fun field -> reaches state field) page.watched
    | Writing | Settling _ -> true

  let[@tla.invariant] it_runs_only_for_a_field_it_reads (state : t) =
    match state.phase with
    | Showing { page = { ran = true; _ }; before; drawn = true } ->
        List.exists (fun field -> reaches state field && List.mem field state.on <> List.mem field before) [ Teas; Cart ]
    | Showing _ | Writing | Settling _ -> true
end
