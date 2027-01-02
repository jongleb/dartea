type 'name phase = Draft | Settle of 'name list  (** The modules that are still without walls. *)

(** Modules of a bundle: which are taken whole, and which are handed to another one. *)
type 'name t = { whole : 'name list; gifts : ('name * 'name) list; phase : 'name phase }

let take name state =
  match state.phase with
  | Draft when not (List.mem name state.whole) -> { state with whole = name :: state.whole }
  | Draft | Settle _ -> state

let give ~giver ~taker state =
  match state.phase with
  | Draft when not (List.mem (taker, giver) state.gifts) -> { state with gifts = (taker, giver) :: state.gifts }
  | Draft | Settle _ -> state

let start names state = match state.phase with Draft -> { state with phase = Settle names } | Settle _ -> state

let needed_whole state =
  let along found (taker, giver) = if List.mem taker found && not (List.mem giver found) then giver :: found else found in
  let round found = List.fold_left along found state.gifts in
  List.fold_left (fun found _ -> round found) state.whole state.gifts

let stuck state without name =
  List.mem name state.whole
  || List.exists (fun (taker, giver) -> giver = name && not (List.mem taker without)) state.gifts

let close name state =
  match state.phase with
  | Settle without when List.mem name without && stuck state without name ->
      { state with phase = Settle (List.filter (fun other -> other <> name) without) }
  | Settle _ | Draft -> state
