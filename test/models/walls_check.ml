type name = One | Two | Three

module[@tla.model] Model = struct
  type t = name Walls.t

  let init : t = { whole = []; gifts = []; phase = Draft }
  let take (state : t) name : t = Walls.take name state

  let give (state : t) (pair : name * name) : t =
    match pair with
    | Two, One -> Walls.give ~giver:One ~taker:Two state
    | Three, One -> Walls.give ~giver:One ~taker:Three state
    | Three, Two -> Walls.give ~giver:Two ~taker:Three state
    | _ -> state

  let start (state : t) : t = Walls.start [ One; Two; Three ] state
  let close (state : t) name : t = Walls.close name state

  let[@tla.invariant] a_module_keeps_its_walls_only_for_a_reason (state : t) =
    match state.phase with
    | Draft -> true
    | Settle without ->
        List.for_all (fun name -> List.mem name without || Walls.stuck state without name) [ One; Two; Three ]

  let[@tla.invariant] once_settled_nothing_is_taken_whole (state : t) =
    match state.phase with
    | Draft -> true
    | Settle without ->
        List.exists (Walls.stuck state without) without
        || List.for_all
             (fun name ->
               (not (List.mem name state.whole))
               && List.for_all (fun (taker, giver) -> giver <> name || List.mem taker without) state.gifts)
             without
end
