(** An attribute as a view writes it. *)
type 'word fact = Class of 'word list | Title of 'word | Click of 'word

(** What the node on the page holds and how often its attributes were written. *)
type 'word page = { classes : 'word list; title : 'word option; click : 'word option; writes : int }

let blank = { classes = []; title = None; click = None; writes = 0 }

let alike one other =
  match (one, other) with
  | Class _, Class _ | Title _, Title _ | Click _, Click _ -> true
  | Class _, (Title _ | Click _) | Title _, (Class _ | Click _) | Click _, (Class _ | Title _) -> false

let join held fact = match (held, fact) with Class one, Class other -> Class (one @ other) | _, fact -> fact

let put facts fact =
  if List.exists (alike fact) facts then List.map (fun held -> if alike fact held then join held fact else held) facts
  else facts @ [ fact ]

let write page fact =
  match fact with
  | Class classes -> { page with classes; writes = page.writes + 1 }
  | Title word -> { page with title = Some word; writes = page.writes + 1 }
  | Click word -> { page with click = Some word }

let erase page fact =
  match fact with
  | Class _ -> { page with classes = [] }
  | Title _ -> { page with title = None }
  | Click _ -> { page with click = None }

let listen page fact = match fact with Click _ -> write page fact | Class _ | Title _ -> page

let settled held fact =
  match (held, fact) with
  | Click _, Click _ -> true
  | Class one, Class other -> one = other
  | Title one, Title other -> one = other
  | Class _, (Title _ | Click _) | Title _, (Class _ | Click _) | Click _, (Class _ | Title _) -> false

let rec steady before after =
  match (before, after) with
  | [], [] -> true
  | held :: before, fact :: after -> settled held fact && steady before after
  | [], _ :: _ | _ :: _, [] -> false

let compare_all ~before ~after page =
  let before = List.fold_left put [] before in
  let after = List.fold_left put [] after in
  let kept = List.fold_left (fun page held -> if List.exists (alike held) after then page else erase page held) page before in
  List.fold_left (fun page fact -> if List.exists (settled fact) before then listen page fact else write page fact) kept after

let patch ~before ~after page =
  let page = { page with writes = 0 } in
  if steady before after then List.fold_left listen page after else compare_all ~before ~after page
