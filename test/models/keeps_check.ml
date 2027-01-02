type part = One | Two | Three
type view = Before | After

module[@tla.model] Model = struct
  type t = (part, view) Keeps.t

  let init : t = Keeps.empty One Before
  let change (state : t) part : t = Keeps.change part state
  let look (state : t) view : t = Keeps.look view state
  let renew (state : t) : t = Keeps.renew state
  let draw (state : t) : t = Keeps.draw state

  let[@tla.invariant] a_list_matches_what_it_was_made_for (state : t) =
    match state.gathered_for with None -> true | Some part -> state.list = Some part

  let[@tla.invariant] a_drawn_page_shows_the_model (state : t) =
    if state.watched = Some (state.part, state.view) then state.page = Some (state.part, state.view) else true

  let[@tla.invariant] a_part_makes_its_list_once (state : t) = state.made <= 1
end
