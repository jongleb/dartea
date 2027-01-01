type word = Red | Blue
type name = Of_class | Of_title | Of_click

module[@tla.model] Model = struct
  type t = { wanted : word Facts.fact list; drawn : word Facts.fact list; page : word Facts.page }

  let init : t = { wanted = []; drawn = []; page = Facts.blank }

  let add (state : t) name word : t =
    let fact : word Facts.fact = match name with Of_class -> Class [ word ] | Of_title -> Title word | Of_click -> Click word in
    if List.length state.wanted < 3 then { state with wanted = state.wanted @ [ fact ] } else state

  let drop (state : t) : t = match state.wanted with [] -> state | _ :: wanted -> { state with wanted }

  let draw (state : t) : t =
    { state with drawn = state.wanted; page = Facts.patch ~before:state.drawn ~after:state.wanted state.page }

  let classes facts = List.concat_map (fun (fact : word Facts.fact) -> match fact with Class words -> words | Title _ | Click _ -> []) facts

  let title facts =
    List.fold_left (fun held (fact : word Facts.fact) -> match fact with Title word -> Some word | Class _ | Click _ -> held) None facts

  let click facts =
    List.fold_left (fun held (fact : word Facts.fact) -> match fact with Click word -> Some word | Class _ | Title _ -> held) None facts

  let[@tla.invariant] the_page_shows_what_was_drawn (state : t) =
    state.page.classes = classes state.drawn && state.page.title = title state.drawn && state.page.click = click state.drawn

  let[@tla.step] only_a_change_is_written (before : t) (after : t) =
    before.wanted <> after.wanted
    || after.page.writes
       = (if after.page.classes <> before.page.classes && after.page.classes <> [] then 1 else 0)
         + if after.page.title <> before.page.title && after.page.title <> None then 1 else 0

  let[@tla.step] the_short_way_ends_where_the_long_one_does (before : t) (after : t) =
    before.wanted <> after.wanted
    || after.page = Facts.compare_all ~before:before.drawn ~after:after.drawn { before.page with writes = 0 }
end
