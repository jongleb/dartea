(** Where a use of a name stands: in the outer function or in the one inside it. *)
type place = Outer | Inner

type 'binding use = { place : place; meant : 'binding }

type ('binding, 'letter) t = {
  outer : 'binding list;
  inner : 'binding list;
  uses : 'binding use list;
  second : ('binding * 'binding) list;  (** Constants that only repeat another, each with what it repeats. *)
  given : ('binding * 'letter) list;
}

let meaning state binding = match List.assoc_opt binding state.second with Some other -> other | None -> binding

let taken_from_outside state =
  List.filter_map
    (fun use ->
      let meant = meaning state use.meant in
      if use.place = Inner && List.mem meant state.outer then Some meant else None)
    state.uses

let letter_of state binding = List.assoc_opt binding state.given

let give binding letter state =
  let apart others = List.for_all (fun other -> letter_of state other <> Some letter) others in
  let free =
    if List.mem binding state.outer then apart state.outer
    else apart state.inner && apart (taken_from_outside state)
  in
  let outer_first = List.mem binding state.outer || List.for_all (fun other -> letter_of state other <> None) state.outer in
  if free && outer_first && letter_of state binding = None then { state with given = (binding, letter) :: state.given }
  else state

let found_by_javascript state place letter =
  let holder names = List.find_opt (fun binding -> letter_of state binding = Some letter) names in
  match place with
  | Outer -> holder state.outer
  | Inner -> begin
      match holder state.inner with Some binding -> Some binding | None -> holder state.outer
    end
