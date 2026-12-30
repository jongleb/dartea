type held = Seven | Eight

module[@tla.model] Model = struct
  type page = { watched : held Wrappers.value; shown : held; ran : bool }

  type t = {
    constructors : Wrappers.count;
    fields : Wrappers.count;
    place : int;
    asked : held;
    value : held Wrappers.value;
    page : page;
    drawn : bool;
    kept : bool;
  }

  let made constructors fields place held =
    Wrappers.build (Wrappers.layout ~constructors ~fields) ~place held

  let init : t =
    let value = made Wrappers.One Wrappers.One 0 Seven in
    {
      constructors = One;
      fields = One;
      place = 0;
      asked = Seven;
      value;
      page = { watched = value; shown = Seven; ran = true };
      drawn = true;
      kept = false;
    }

  let declare (state : t) (constructors : Wrappers.count) (fields : Wrappers.count) : t =
    if state.place > 0 then state
    else
      let value = made constructors fields 1 Seven in
      { state with constructors; fields; place = 1; value; page = { watched = value; shown = Seven; ran = true } }

  let make (state : t) held : t =
    if state.place = 0 || state.place > 4 || not state.drawn then state
    else
      let place = state.place + 1 in
      { state with place; asked = held; value = made state.constructors state.fields place held; drawn = false; kept = held = state.asked }

  let draw (state : t) : t =
    if state.drawn then state
    else if Wrappers.same state.value state.page.watched then { state with drawn = true; page = { state.page with ran = false } }
    else { state with drawn = true; page = { watched = state.value; shown = Wrappers.opened state.value; ran = true } }

  let[@tla.invariant] what_was_put_in_comes_out (state : t) = Wrappers.opened state.value = state.asked
  let[@tla.invariant] the_page_shows_the_value (state : t) = (not state.drawn) || state.page.shown = state.asked

  let[@tla.invariant] a_wrapper_made_again_runs_nothing (state : t) =
    not (state.constructors = One && state.fields = One && state.drawn && state.kept && state.page.ran)
end
