(** What a parameter of a loop gets for the next round: what one of them holds now. *)
type 'name move = { target : 'name; source : 'name }

type 'value t = {
  held : ('value * 'value) list;  (** The parameters, each with what it holds. *)
  kept : ('value * 'value) list;  (** What waits in a constant until all is read. *)
  rest : 'value move list;
  wanted : ('value * 'value) list;
}

let read held name = List.assoc name held
let write held name value = List.map (fun (other, old) -> (other, if other = name then value else old)) held

let start moves state =
  {
    state with
    rest = List.filter (fun move -> move.target <> move.source) moves;
    wanted = List.map (fun (name, old) ->
      (name, match List.find_opt (fun move -> move.target = name) moves with
        | Some move -> read state.held move.source
        | None -> old)) state.held;
  }

let step state =
  match state.rest with
  | { target; source } :: rest ->
      let value = read state.held source in
      if List.exists (fun move -> move.source = target) rest then
        { state with kept = (target, value) :: state.kept; rest }
      else { state with held = write state.held target value; rest }
  | [] -> begin
      match state.kept with
      | (target, value) :: kept -> { state with held = write state.held target value; kept }
      | [] -> state
    end
