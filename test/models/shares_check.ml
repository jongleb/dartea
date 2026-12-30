type name = First | Second | Third

module[@tla.model] Model = struct
  type phase = Writing | Compiled of { first : int; second : int; third : int }

  type t = { first : Shares.written; second : Shares.written; third : Shares.written; phase : phase }

  let plain : Shares.written = { params = 0; body = Rest }
  let init : t = { first = plain; second = plain; third = plain; phase = Writing }

  let[@tla.ignore] put (state : t) name (written : Shares.written) : t =
    match name with
    | First -> { state with first = written }
    | Second -> { state with second = written }
    | Third -> { state with third = written }

  let written (state : t) name = match name with First -> state.first | Second -> state.second | Third -> state.third

  let add_parameter (state : t) name : t =
    let held = written state name in
    match state.phase with
    | Writing when held.params < 2 -> put state name { held with params = held.params + 1 }
    | Writing | Compiled _ -> state

  let give_work (state : t) name : t =
    match state.phase with
    | Writing -> put state name { (written state name) with body = Work }
    | Compiled _ -> state

  let hand_on (state : t) name : t =
    match (state.phase, name) with
    | Writing, (First | Second) -> put state name { (written state name) with body = Hand_to_next }
    | Writing, Third | Compiled _, (First | Second | Third) -> state

  let compile (state : t) : t =
    match state.phase with
    | Writing ->
        let third = Shares.arity state.third ~next:2 in
        let second = Shares.arity state.second ~next:third in
        let first = Shares.arity state.first ~next:second in
        { state with phase = Compiled { first; second; third } }
    | Compiled _ -> state

  let stage (state : t) ~first ~second ~third =
    let last = Shares.stage state.third ~arity:third ~next:Never in
    let middle = Shares.stage state.second ~arity:second ~next:last in
    Shares.stage state.first ~arity:first ~next:middle

  let[@tla.invariant] work_is_done_as_often_as_written (state : t) =
    match state.phase with
    | Writing -> true
    | Compiled { first; second; third } ->
        stage state ~first ~second ~third
        = stage state ~first:state.first.params ~second:state.second.params ~third:state.third.params

  let[@tla.invariant] without_work_all_arguments_come_at_once (state : t) =
    match state.phase with
    | Writing -> true
    | Compiled { first; second; third } ->
        stage state ~first ~second ~third <> Shares.Never || first = 2
end
