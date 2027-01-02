type name = X | Y | Z

module[@tla.model] Model = struct
  type t = name Moves.t

  let rest : (name * name) list = [ (X, X); (Y, Y); (Z, Z) ]
  let init : t = { held = rest; kept = []; rest = []; wanted = rest }

  let round (state : t) (x : name) (y : name) (z : name) : t =
    if state.rest = [] && state.kept = [] then
      Moves.start [ { target = X; source = x }; { target = Y; source = y }; { target = Z; source = z } ] state
    else state

  let step (state : t) : t = Moves.step state

  let[@tla.invariant] every_parameter_gets_what_was_held_before (state : t) =
    state.rest <> [] || state.kept <> [] || state.held = state.wanted
end
