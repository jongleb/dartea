type nullary =
  | Basics_pi [@rename "Basics.pi"]
  | Basics_e [@rename "Basics.e"]
[@@deriving show, enumerate, to_string]

type unary =
  | String_length [@rename "String.length"]
  | String_from_number [@rename "String.fromNumber"]
  | String_is_int [@rename "String.isInt"]
  | String_to_int_unsafe [@rename "String.toIntUnsafe"]
  | String_is_float [@rename "String.isFloat"]
  | String_to_float_unsafe [@rename "String.toFloatUnsafe"]
  | String_to_list [@rename "String.toList"]
  | String_words [@rename "String.words"]
  | String_from_list [@rename "String.fromList"]
  | String_to_upper [@rename "String.toUpper"]
  | String_to_lower [@rename "String.toLower"]
  | String_trim [@rename "String.trim"]
  | String_trim_left [@rename "String.trimLeft"]
  | String_trim_right [@rename "String.trimRight"]
  | Basics_negate [@rename "Basics.negate"]
  | Basics_to_float [@rename "Basics.toFloat"]
  | Basics_round [@rename "Basics.round"]
  | Basics_floor [@rename "Basics.floor"]
  | Basics_ceiling [@rename "Basics.ceiling"]
  | Basics_truncate [@rename "Basics.truncate"]
  | Basics_is_nan [@rename "Basics.isNaN"]
  | Basics_is_infinite [@rename "Basics.isInfinite"]
  | Basics_sqrt [@rename "Basics.sqrt"]
  | Basics_log [@rename "Basics.log"]
  | Basics_cos [@rename "Basics.cos"]
  | Basics_sin [@rename "Basics.sin"]
  | Basics_tan [@rename "Basics.tan"]
  | Basics_acos [@rename "Basics.acos"]
  | Basics_asin [@rename "Basics.asin"]
  | Basics_atan [@rename "Basics.atan"]
  | Basics_not [@rename "Basics.not"]
  | Char_to_code [@rename "Char.toCode"]
  | Char_from_code [@rename "Char.fromCode"]
  | Char_to_upper [@rename "Char.toUpper"]
  | Char_to_locale_upper [@rename "Char.toLocaleUpper"]
  | Char_to_locale_lower [@rename "Char.toLocaleLower"]
  | Char_to_lower [@rename "Char.toLower"]
  | List_reverse [@rename "List.reverse"]
  | List_length [@rename "List.length"]
  | List_sort [@rename "List.sort"]
  | Bitwise_complement [@rename "Bitwise.complement"]
  | Debug_to_string [@rename "Debug.toString"]
  | Debug_todo [@rename "Debug.todo"]
[@@deriving show, enumerate, to_string]

type binary =
  | String_append [@rename "String.append"]
  | String_split [@rename "String.split"]
  | String_join [@rename "String.join"]
  | String_take_left [@rename "String.takeLeft"]
  | String_drop_left [@rename "String.dropLeft"]
  | Utils_compare [@rename "Utils.compare"]
  | Basics_mod_by [@rename "Basics.modBy"]
  | Basics_remainder_by [@rename "Basics.remainderBy"]
  | Basics_atan2 [@rename "Basics.atan2"]
  | Basics_xor [@rename "Basics.xor"]
  | List_map [@rename "List.map"]
  | List_indexed_map [@rename "List.indexedMap"]
  | List_filter [@rename "List.filter"]
  | List_sort_by [@rename "List.sortBy"]
  | List_sort_with [@rename "List.sortWith"]
  | Bitwise_and [@rename "Bitwise.and"]
  | Bitwise_or [@rename "Bitwise.or"]
  | Bitwise_xor [@rename "Bitwise.xor"]
  | Bitwise_shift_left_by [@rename "Bitwise.shiftLeftBy"]
  | Bitwise_shift_right_by [@rename "Bitwise.shiftRightBy"]
  | Bitwise_shift_right_zf_by [@rename "Bitwise.shiftRightZfBy"]
  | Debug_log [@rename "Debug.log"]
[@@deriving show, enumerate, to_string]

type language = Nullary of nullary | Unary of unary | Binary of binary
[@@deriving show, enumerate]

type platform = { name : Name.t; arity : int } [@@deriving show]

type direction = Incoming [@rename "Port.incoming"] | Outgoing [@rename "Port.outgoing"]
[@@deriving show, enumerate, equal, to_string]

type port = { direction : direction; carried : Carried.t } [@@deriving show]
type t = Language of language | Platform of platform | Port of port [@@deriving show]

let language_arity = function Nullary _ -> 0 | Unary _ -> 1 | Binary _ -> 2

let arity = function
  | Language language -> language_arity language
  | Platform platform -> platform.arity
  | Port _ -> 2

let origin language =
  Name.of_lexeme
    begin
      match language with
      | Nullary nullary -> string_of_nullary nullary
      | Unary unary -> string_of_unary unary
      | Binary binary -> string_of_binary binary
    end

let port_name direction = Name.of_lexeme (string_of_direction direction)

let by_origin =
  Hashtbl.of_seq
    (Seq.map
       (fun kernel -> (origin kernel, kernel))
       (List.to_seq all_of_language))

type reference =
  | Not_kernel
  | Unknown of { name : Name.t; module_name : string; exported_name : string }
  | Known of t

let namespace = "Elm.Kernel."

let referred_to_by (name : Name.t) : reference =
  match name with
  | Name.Local _ -> Not_kernel
  | Name.Global { module_name; _ }
    when not (String.starts_with ~prefix:namespace module_name) ->
      Not_kernel
  | Name.Global { module_name; exported_name } -> begin
      let kernel_module =
        String.sub module_name (String.length namespace)
          (String.length module_name - String.length namespace)
      in
      let inside = Name.global ~module_name:kernel_module ~exported_name in
      match Hashtbl.find_opt by_origin inside with
      | Some kernel -> Known (Language kernel)
      | None -> Unknown { name = inside; module_name; exported_name }
    end
