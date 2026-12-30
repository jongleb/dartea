type unterminated =
  | Character [@rename "character literal"]
  | Text [@rename "string"]
  | Block_text [@rename "multi-line string"]
  | Block_comment [@rename "block comment"]
[@@deriving show, to_string]

type unfinished =
  | Definition [@rename "definition"]
  | Branch [@rename "`case` branch"]
  | Custom_type [@rename "`type` declaration"]
  | Type_alias [@rename "`type alias` declaration"]
  | Port [@rename "`port` declaration"]
[@@deriving show, to_string]

type t =
  | Unexpected_input of { found : string }
  | Unfinished of { what : unfinished }
  | Unknown_character of { found : string }
  | Unterminated of { what : unterminated }
  | Empty_character
  | Crowded_character
  | Unknown_escape of { found : string }
  | Number_too_big of { found : string }
  | Leading_zeros
  | Weird_number of { found : string }
  | Bad_code_point of { digits : string }
  | Tab
  | Reserved_word of { found : string }
  | Unknown_operator of { found : string }
  | Underscore_name of { found : string }
  | Too_many_tuple_parts of { given : int }
  | Module_name_mismatch of { expected : string }
  | Endless_shader
  | Shader_problem of { lines : string list }
[@@deriving show]

let describe_open = string_of_unterminated
