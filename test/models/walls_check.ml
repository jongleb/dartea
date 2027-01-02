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

  let[@tla.invariant] walls_stand_only_around_what_is_needed_whole (state : t) =
    match state.phase with
    | Draft -> true
    | Settle without ->
        List.for_all (fun name -> List.mem name without || List.mem name (Walls.needed_whole state)) [ One; Two; Three ]

  let[@tla.invariant] once_settled_all_that_is_needed_whole_has_its_walls (state : t) =
    match state.phase with
    | Draft -> true
    | Settle without ->
        List.exists (Walls.stuck state without) without
        || List.for_all (fun name -> not (List.mem name without)) (Walls.needed_whole state)
end
