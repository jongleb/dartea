type binding = Shared | Helper | Own | Repeat
type letter = A | B | C

module[@tla.model] Model = struct
  type t = (binding, letter) Spellings.t

  let init : t =
    { outer = [ Shared; Helper ]; inner = [ Own ]; uses = []; second = [ (Repeat, Shared) ]; given = [] }

  let use (state : t) (place : Spellings.place) (meant : binding) : t =
    let fits = place = Spellings.Inner || meant = Shared || meant = Helper in
    let use : binding Spellings.use = { place; meant } in
    if state.given = [] && fits && not (List.mem use state.uses) then { state with uses = use :: state.uses } else state

  let give (state : t) (binding : binding) (letter : letter) : t =
    if binding = Repeat then state else Spellings.give binding letter state

  let[@tla.invariant] every_use_finds_what_it_meant (state : t) =
    List.length state.given < 3
    || List.for_all
         (fun (use : binding Spellings.use) ->
           let meant = Spellings.meaning state use.meant in
           match Spellings.letter_of state meant with
           | Some letter -> Spellings.found_by_javascript state use.place letter = Some meant
           | None -> false)
         state.uses
end
