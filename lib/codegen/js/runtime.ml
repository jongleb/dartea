(** The modules that the compiler ships. *)
module File = struct
  type t =
    | Runtime [@rename "Dartea_runtime"]
    | Browser [@rename "Dartea_browser"]
    | Json [@rename "Dartea_json"]
    | Parser [@rename "Dartea_parser"]
    | Regex [@rename "Dartea_regex"]
    | Array [@rename "Dartea_array"]
    | Bytes [@rename "Dartea_bytes"]
    | Linear [@rename "Dartea_linear"]
    | Webgl [@rename "Dartea_webgl"]
    | Markdown [@rename "Dartea_markdown"]
  [@@deriving enumerate, equal, to_string]

  let source = function
    | Runtime -> Runtime_source.dartea_runtime
    | Browser -> Runtime_source.dartea_browser
    | Json -> Runtime_source.dartea_json
    | Parser -> Runtime_source.dartea_parser
    | Regex -> Runtime_source.dartea_regex
    | Array -> Runtime_source.dartea_array
    | Bytes -> Runtime_source.dartea_bytes
    | Linear -> Runtime_source.dartea_linear
    | Webgl -> Runtime_source.dartea_webgl
    | Markdown -> Runtime_source.dartea_markdown
end

(** What [File.Runtime] exports for the generated code. *)
module Helper = struct
  type t =
    | Curry [@rename "$$curry"]
    | Append [@rename "$$append"]
    | Equal [@rename "$$eq"]
    | Deep_equal [@rename "$$deepEqual"]
    | List_pending [@rename "$$listPending"]
    | Compare [@rename "$$cmp"]
    | Mod_by [@rename "$$modBy"]
    | Char_to_code [@rename "$$charToCode"]
    | Char_from_code [@rename "$$charFromCode"]
    | String_to_list [@rename "$$stringToList"]
    | String_is_int [@rename "$$stringIsInt"]
    | String_to_int [@rename "$$stringToInt"]
    | String_is_float [@rename "$$stringIsFloat"]
    | String_from_list [@rename "$$stringFromList"]
    | List_of [@rename "$$listOf"]
    | List_map [@rename "$$listMap"]
    | List_indexed_map [@rename "$$listIndexedMap"]
    | List_filter [@rename "$$listFilter"]
    | List_reverse [@rename "$$listReverse"]
    | List_length [@rename "$$listLength"]
    | List_sort [@rename "$$listSort"]
    | List_sort_by [@rename "$$listSortBy"]
    | List_sort_with [@rename "$$listSortWith"]
    | String_split [@rename "$$stringSplit"]
    | String_join [@rename "$$stringJoin"]
    | String_words [@rename "$$stringWords"]
    | Debug_to_string [@rename "$$debugToString"]
    | Debug_log [@rename "$$debugLog"]
    | Debug_todo [@rename "$$debugTodo"]
    | Show_number [@rename "$$showNumber"]
    | Show_char [@rename "$$showChar"]
    | Show_text [@rename "$$showText"]
    | Show_bool [@rename "$$showBool"]
    | Show_unit [@rename "$$showUnit"]
    | Show_function [@rename "$$showFunction"]
    | Show_internals [@rename "$$showInternals"]
    | Show_tuple [@rename "$$showTuple"]
    | Show_record [@rename "$$showRecord"]
    | Show_list [@rename "$$showList"]
    | Show_dict [@rename "$$showDict"]
    | Show_set [@rename "$$showSet"]
    | Show_array [@rename "$$showArray"]
    | Show_variant [@rename "$$showVariant"]
    | Show_wrapper [@rename "$$showWrapper"]
    | Show_logger [@rename "$$showLogger"]
  [@@deriving enumerate, to_string]
end

(** What the engine of a bundle defines. *)
module Engine = struct
  type t =
    | Mount [@rename "$$mount"]
    | Still [@rename "$$still"]
    | Flag_prim [@rename "$$flagPrim"]
    | Flag_maybe [@rename "$$flagMaybe"]
    | Flag_list [@rename "$$flagList"]
    | Flag_array [@rename "$$flagArray"]
    | Flag_tuple [@rename "$$flagTuple"]
    | Flag_record [@rename "$$flagRecord"]
    | Port_list [@rename "$$portList"]
    | Port_array [@rename "$$portArray"]
  [@@deriving to_string]
end

(** A parameter or a variable of a generated function. *)
module Local = struct
  type t =
    | Block_state [@rename "$$b"]
    | Put [@rename "$$put"]
    | Carrier [@rename "$$v"]
    | Item [@rename "$$i"]
    | Position [@rename "$$k"]
    | Raw [@rename "$$raw"]
    | Element [@rename "$$e"]
    | Xs [@rename "xs"]
    | Ys [@rename "ys"]
    | Left [@rename "left"]
    | Right [@rename "right"]
    | Root [@rename "root"]
    | Last [@rename "last"]
    | Rest [@rename "rest"]
    | Copied [@rename "copied"]
    | Ordering [@rename "ordering"]
    | A [@rename "a"]
    | B [@rename "b"]
    | Pending [@rename "pending"]
    | R [@rename "r"]
    | X [@rename "x"]
    | Value [@rename "value"]
    | Path [@rename "path"]
    | Given [@rename "given"]
  [@@deriving to_string]
end

(** A field of a generated object. *)
module Field = struct
  type t =
    | Tag [@rename "TAG"]
    | Head [@rename "hd"]
    | Tail [@rename "tl"]
    | Deps [@rename "deps"]
  [@@deriving to_string]
end

(** What the name of a function made for one type begins with. *)
module Instance = struct
  type t =
    | Equality [@rename "$eq$"]
    | List_equality [@rename "$eq$List$"]
    | Order [@rename "$cmp$"]
    | List_order [@rename "$cmp$List$"]
    | Append [@rename "$append$"]
    | Show [@rename "$show$"]
  [@@deriving to_string]
end

(** Names that differ by a number. *)
module Family = struct
  type t =
    | Form [@rename "$$form"]
    | Refresher [@rename "$$r"]
    | Aim [@rename "$$aim"]
    | Carried [@rename "a"]
    | Payload [@rename "_"]
    | Printer [@rename "show"]
    | Order [@rename "ordering"]
    | Apply [@rename "$$apply"]
    | Shared_branch [@rename "$dt"]
    | Match_end [@rename "$end"]
    | Copy [@rename "$copy"]
  [@@deriving to_string]

  let member family index = to_string family ^ string_of_int index
end

(** A colour of [Dict], named as Elm names it and stored as its spelling here. *)
module Colour = struct
  type t = Red_elm_builtin [@rename "$R"] | Black_elm_builtin [@rename "$B"]
  [@@deriving enumerate, show { with_path = false }, to_string]
end

let block = "block"
let port_label = "port"
let port_where name = port_label ^ " " ^ name
let widest_apply = 9
let deepest_list = 64
let files = List.map (fun file -> (File.to_string file, File.source file)) File.all

let exports =
  List.init widest_apply (fun index -> Family.member Apply (index + 1)) @ List.map Helper.to_string Helper.all
