let module_name = "Dartea_runtime"
let source = Runtime_source.dartea_runtime
let browser_module_name = "Dartea_browser"
let browser_source = Runtime_source.dartea_browser
let json_module_name = "Dartea_json"
let json_source = Runtime_source.dartea_json
let parser_module_name = "Dartea_parser"
let parser_source = Runtime_source.dartea_parser
let regex_module_name = "Dartea_regex"
let regex_source = Runtime_source.dartea_regex
let array_module_name = "Dartea_array"
let array_source = Runtime_source.dartea_array
let bytes_module_name = "Dartea_bytes"
let bytes_source = Runtime_source.dartea_bytes
let linear_module_name = "Dartea_linear"
let linear_source = Runtime_source.dartea_linear
let webgl_module_name = "Dartea_webgl"
let webgl_source = Runtime_source.dartea_webgl
let mount = "$$mount"
let still = "$$still"
let tag = "TAG"
let dict_colours = [ ("Red_elm_builtin", "$R"); ("Black_elm_builtin", "$B") ]
let block = "block"
let head = "hd"
let tail = "tl"
let payload index = "_" ^ string_of_int index

let form index = "$$form" ^ string_of_int index
let refresher index = "$$r" ^ string_of_int index
let aim index = "$$aim" ^ string_of_int index
let carried index = "a" ^ string_of_int index
let block_state = "$$b"
let put = "$$put"
let carrier = "$$v"
let item = "$$i"
let position = "$$k"
let deps = "deps"

let flag_prim = "$$flagPrim"
let flag_maybe = "$$flagMaybe"
let flag_list = "$$flagList"
let flag_array = "$$flagArray"
let flag_tuple = "$$flagTuple"
let flag_record = "$$flagRecord"
let port_list = "$$portList"
let port_array = "$$portArray"
let raw = "$$raw"
let port_label = "port"
let port_where name = port_label ^ " " ^ name

let engine_source = Runtime_source.dartea_engine
let curry = "$$curry"
let widest_apply = 9
let apply index = "$$apply" ^ string_of_int index
let apply1 = apply 1
let apply2 = apply 2
let append = "$$append"
let equal = "$$eq"
let compare = "$$cmp"
let mod_by = "$$modBy"
let char_to_code = "$$charToCode"
let char_from_code = "$$charFromCode"
let string_to_list = "$$stringToList"
let string_is_int = "$$stringIsInt"
let string_is_float = "$$stringIsFloat"
let string_from_list = "$$stringFromList"
let list_map = "$$listMap"
let list_indexed_map = "$$listIndexedMap"
let list_filter = "$$listFilter"
let list_reverse = "$$listReverse"
let list_length = "$$listLength"
let string_split = "$$stringSplit"
let debug_to_string = "$$debugToString"
let debug_log = "$$debugLog"

(** A printer of the runtime, one for each way a value is stored. *)
type debug =
  | Number | Char | Text | Bool | Unit | Function | Internals
  | Tuple | Record | List | Dict | Set | Array | Variant | Logger
[@@deriving enumerate, to_string]

let debug printer = "$$show" ^ string_of_debug printer
let debug_todo = "$$debugTodo"

let files =
  [
    (module_name, source);
    (browser_module_name, browser_source);
    (json_module_name, json_source);
    (parser_module_name, parser_source);
    (regex_module_name, regex_source);
    (array_module_name, array_source);
    (bytes_module_name, bytes_source);
    (linear_module_name, linear_source);
    (webgl_module_name, webgl_source);
  ]

let all =
  (curry :: List.init widest_apply (fun index -> apply (index + 1)))
  @ [
      append; equal; compare; mod_by; char_to_code; char_from_code;
      string_to_list; string_is_int; string_is_float; string_from_list; string_split; list_map; list_indexed_map; list_filter; list_reverse; list_length;
      debug_to_string; debug_log; debug_todo;
    ]
  @ List.map debug all_of_debug