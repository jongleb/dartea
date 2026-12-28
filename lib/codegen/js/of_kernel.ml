module J = Ast

let member = J.member
let call callee arguments = J.call (J.Identifier callee) arguments
let method_call object_ method_ arguments = J.call (J.member object_ method_) arguments
let math name arguments = method_call (J.Identifier "Math") name arguments
let binary left op right = J.binary op left right

let runtime name arguments =
  J.call (J.member (J.Identifier Runtime.module_name) name) arguments

let nullary_value (kernel : Data.Kernel.nullary) : J.expr =
  match kernel with
  | Basics_pi -> member (J.Identifier "Math") "PI"
  | Basics_e -> member (J.Identifier "Math") "E"

let unary_operation (kernel : Data.Kernel.unary) (subject : J.expr) : J.expr =
  match kernel with
  | String_length -> member subject "length"
  | String_from_number -> call "String" [ subject ]
  | String_to_int_unsafe -> call "Number" [ subject ]
  | String_is_int -> runtime Runtime.string_is_int [ subject ]
  | String_to_float_unsafe -> call "Number" [ subject ]
  | String_is_float -> runtime Runtime.string_is_float [ subject ]
  | String_to_list -> runtime Runtime.string_to_list [ subject ]
  | String_from_list -> runtime Runtime.string_from_list [ subject ]
  | Basics_to_float -> subject
  | Basics_round -> math "round" [ subject ]
  | Basics_floor -> math "floor" [ subject ]
  | Basics_ceiling -> math "ceil" [ subject ]
  | Basics_truncate -> binary subject J.BitOr (J.Literal (J.Int 0))
  | Basics_is_nan -> call "isNaN" [ subject ]
  | Basics_is_infinite ->
      binary
        (binary subject J.StrictEqual (J.Identifier "Infinity"))
        J.Or
        (binary subject J.StrictEqual
           (J.Unary { op = J.Negative; arg = J.Identifier "Infinity" }))
  | Basics_sqrt -> math "sqrt" [ subject ]
  | Basics_log -> math "log" [ subject ]
  | Basics_cos -> math "cos" [ subject ]
  | Basics_sin -> math "sin" [ subject ]
  | Basics_tan -> math "tan" [ subject ]
  | Basics_acos -> math "acos" [ subject ]
  | Basics_asin -> math "asin" [ subject ]
  | Basics_atan -> math "atan" [ subject ]
  | Basics_not -> J.Unary { op = J.Not; arg = subject }
  | Char_to_code -> runtime Runtime.char_to_code [ subject ]
  | Char_from_code -> runtime Runtime.char_from_code [ subject ]
  | String_trim -> method_call subject "trim" []
  | String_trim_left -> method_call subject "trimStart" []
  | String_trim_right -> method_call subject "trimEnd" []
  | String_to_upper | Char_to_upper -> method_call subject "toUpperCase" []
  | Char_to_locale_upper -> method_call subject "toLocaleUpperCase" []
  | Char_to_locale_lower -> method_call subject "toLocaleLowerCase" []
  | String_to_lower | Char_to_lower -> method_call subject "toLowerCase" []
  | Bitwise_complement -> J.Unary { op = J.BitNot; arg = subject }
  | Debug_to_string -> runtime Runtime.debug_to_string [ subject ]
  | Debug_todo -> runtime Runtime.debug_todo [ subject ]
  | List_reverse -> runtime Runtime.list_reverse [ subject ]
  | List_length -> runtime Runtime.list_length [ subject ]

let binary_operation (kernel : Data.Kernel.binary) (left : J.expr)
    (right : J.expr) : J.expr =
  match kernel with
  | String_append -> binary left J.Plus right
  | String_split -> runtime Runtime.string_split [ left; right ]
  | String_take_left ->
      method_call right "slice" [ J.Literal (J.Int 0); left ]
  | String_drop_left -> method_call right "slice" [ left ]
  | Utils_compare -> runtime Runtime.compare [ left; right ]
  | List_map -> runtime Runtime.list_map [ left; right ]
  | List_indexed_map -> runtime Runtime.list_indexed_map [ left; right ]
  | List_filter -> runtime Runtime.list_filter [ left; right ]
  | Basics_mod_by -> runtime Runtime.mod_by [ left; right ]
  | Basics_remainder_by -> binary right J.Modulo left
  | Basics_atan2 -> math "atan2" [ left; right ]
  | Basics_xor -> binary left J.StrictNotEqual right
  | Bitwise_and -> binary left J.BitAnd right
  | Bitwise_or -> binary left J.BitOr right
  | Bitwise_xor -> binary left J.BitXor right
  | Bitwise_shift_left_by -> binary right J.ShiftLeft left
  | Bitwise_shift_right_by -> binary right J.ShiftRight left
  | Bitwise_shift_right_zf_by -> binary right J.ShiftRightZf left
  | Debug_log -> runtime Runtime.debug_log [ left; right ]

let value (kernel : Data.Kernel.t) : J.expr =
  let arrow parameters body =
    J.Arrow { params = parameters; body = J.ArrowExpr body }
  in
  match kernel with
  | Language (Nullary nullary) -> nullary_value nullary
  | Language (Unary unary) ->
      arrow [ "x" ] (unary_operation unary (J.Identifier "x"))
  | Language (Binary binary) ->
      arrow [ "a"; "b" ]
        (binary_operation binary (J.Identifier "a") (J.Identifier "b"))
  | Platform platform -> Platform_kernel.reference platform.name
  | Port port -> Platform_kernel.reference (Data.Kernel.port_name port.direction)
