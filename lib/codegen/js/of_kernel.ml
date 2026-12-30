module J = Ast

let call callee arguments = J.call (J.global callee) arguments
let method_call object_ method_ arguments = J.call (J.read object_ method_) arguments
let math name arguments = method_call (J.global Math) name arguments
let binary left op right = J.binary op left right

let runtime helper arguments = J.call (Names.runtime_reference helper) arguments

let nullary_value (kernel : Data.Kernel.nullary) : J.expr =
  match kernel with
  | Basics_pi -> J.read (J.global Math) Pi
  | Basics_e -> J.read (J.global Math) E

let unary_operation (kernel : Data.Kernel.unary) (subject : J.expr) : J.expr =
  match kernel with
  | String_length -> J.read subject Length
  | String_from_number -> call String [ subject ]
  | String_to_int_unsafe -> runtime String_to_int [ subject ]
  | String_is_int -> runtime String_is_int [ subject ]
  | String_to_float_unsafe -> call Number [ subject ]
  | String_is_float -> runtime String_is_float [ subject ]
  | String_to_list -> runtime String_to_list [ subject ]
  | String_from_list -> runtime String_from_list [ subject ]
  | Basics_negate -> J.Unary { op = J.Negative; arg = subject }
  | Basics_to_float -> subject
  | Basics_round -> math Round [ subject ]
  | Basics_floor -> math Floor [ subject ]
  | Basics_ceiling -> math Ceil [ subject ]
  | Basics_truncate -> binary subject J.BitOr (J.Literal (J.Int 0))
  | Basics_is_nan -> call Is_nan [ subject ]
  | Basics_is_infinite ->
      binary
        (binary subject J.StrictEqual (J.global Infinity))
        J.Or
        (binary subject J.StrictEqual
           (J.Unary { op = J.Negative; arg = J.global Infinity }))
  | Basics_sqrt -> math Sqrt [ subject ]
  | Basics_log -> math Log [ subject ]
  | Basics_cos -> math Cos [ subject ]
  | Basics_sin -> math Sin [ subject ]
  | Basics_tan -> math Tan [ subject ]
  | Basics_acos -> math Acos [ subject ]
  | Basics_asin -> math Asin [ subject ]
  | Basics_atan -> math Atan [ subject ]
  | Basics_not -> J.Unary { op = J.Not; arg = subject }
  | Char_to_code -> runtime Char_to_code [ subject ]
  | Char_from_code -> runtime Char_from_code [ subject ]
  | String_words -> runtime String_words [ subject ]
  | String_trim -> method_call subject Trim []
  | String_trim_left -> method_call subject Trim_start []
  | String_trim_right -> method_call subject Trim_end []
  | String_to_upper | Char_to_upper -> method_call subject To_upper_case []
  | Char_to_locale_upper -> method_call subject To_locale_upper_case []
  | Char_to_locale_lower -> method_call subject To_locale_lower_case []
  | String_to_lower | Char_to_lower -> method_call subject To_lower_case []
  | Bitwise_complement -> J.Unary { op = J.BitNot; arg = subject }
  | Debug_to_string -> runtime Debug_to_string [ subject ]
  | Debug_todo -> runtime Debug_todo [ subject ]
  | List_reverse -> runtime List_reverse [ subject ]
  | List_length -> runtime List_length [ subject ]
  | List_sort -> runtime List_sort [ subject ]

let binary_operation (kernel : Data.Kernel.binary) (left : J.expr)
    (right : J.expr) : J.expr =
  match kernel with
  | String_append -> binary left J.Plus right
  | String_split -> runtime String_split [ left; right ]
  | String_join -> runtime String_join [ left; right ]
  | String_take_left ->
      method_call right Slice [ J.Literal (J.Int 0); left ]
  | String_drop_left -> method_call right Slice [ left ]
  | Utils_compare -> runtime Compare [ left; right ]
  | List_map -> runtime List_map [ left; right ]
  | List_indexed_map -> runtime List_indexed_map [ left; right ]
  | List_filter -> runtime List_filter [ left; right ]
  | List_sort_by -> runtime List_sort_by [ left; right ]
  | List_sort_with -> runtime List_sort_with [ left; right ]
  | Basics_mod_by -> runtime Mod_by [ left; right ]
  | Basics_remainder_by -> binary right J.Modulo left
  | Basics_atan2 -> math Atan2 [ left; right ]
  | Basics_xor -> binary left J.StrictNotEqual right
  | Bitwise_and -> binary left J.BitAnd right
  | Bitwise_or -> binary left J.BitOr right
  | Bitwise_xor -> binary left J.BitXor right
  | Bitwise_shift_left_by -> binary right J.ShiftLeft left
  | Bitwise_shift_right_by -> binary right J.ShiftRight left
  | Bitwise_shift_right_zf_by -> binary right J.ShiftRightZf left
  | Debug_log -> runtime Debug_log [ left; right ]

let value (kernel : Data.Kernel.t) : J.expr =
  let arrow parameters body =
    J.Arrow { params = List.map Runtime.Local.to_string parameters; body = J.ArrowExpr body }
  in
  match kernel with
  | Language (Nullary nullary) -> nullary_value nullary
  | Language (Unary unary) ->
      arrow [ X ] (unary_operation unary (Names.local X))
  | Language (Binary binary) ->
      arrow [ A; B ]
        (binary_operation binary (Names.local A) (Names.local B))
  | Platform platform -> Platform_kernel.reference platform.name
  | Port port -> Platform_kernel.reference (Data.Kernel.port_name port.direction)
