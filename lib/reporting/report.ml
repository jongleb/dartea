module Title = struct
  type t =
    | Parse_error
    | Unknown_character
    | Endless_literal
    | Empty_char
    | Char_too_big
    | Unknown_escape
    | Number_too_big
    | Leading_zeros
    | Weird_number
    | Bad_unicode_escape
    | No_tabs
    | Unknown_operator
    | Reserved_word
    | Unexpected_name
    | Bad_tuple
    | Name_mismatch
    | Endless_shader
    | Shader_problem
    | Module_not_found
    | Bad_import
    | Unknown_export
    | Bad_export
    | Ambiguous_name
    | Unknown_kernel
    | Missing_annotation
    | Bad_kernel_arity
    | Name_clash
    | Redundant_export
    | Unbound_type_variable
    | Unused_type_variable
    | Shadowing
    | Alias_problem
    | Unexpected_ports
    | No_ports
    | Naming_error
    | Import_cycle
    | Cyclic_definition
    | Too_many_args
    | Type_mismatch
    | Infinite_type
    | Too_few_args
    | Bad_port
    | Port_error
    | Empty_case
    | Unknown_folder
    | No_source_files
    | Bad_json
    | Bad_field
    | Bad_value
    | Missing_directory
    | Duplicate_module
    | Unknown_entry
    | No_entry_point
    | Entry_not_exposed
    | Bad_main_type
    | Bad_flags
    | Missing_lock_file
    | No_manifest
    | Existing_project
    | Not_a_package
    | Missing_exposed_module
    | No_npm
    | No_connection
    | Unknown_package
    | No_version
    | Range_i_do_not_know
    | Bad_tarball
    | Kernel_package
    | Missing_package
  [@@deriving to_string ~capitalize:"UPPER SENTENCE CASE"]
end

type t = {
  title : string;
  region : Data.Region.t;
  suggestions : string list;
  message : Doc.t;
}

let title_of_syntax (problem : Syntax_error.t) : Title.t =
  match problem with
  | Unexpected_input _ | Unfinished _ -> Parse_error
  | Unknown_character _ -> Unknown_character
  | Unterminated _ -> Endless_literal
  | Empty_character -> Empty_char
  | Crowded_character -> Char_too_big
  | Unknown_escape _ -> Unknown_escape
  | Number_too_big _ -> Number_too_big
  | Leading_zeros -> Leading_zeros
  | Weird_number _ -> Weird_number
  | Bad_code_point _ -> Bad_unicode_escape
  | Tab -> No_tabs
  | Unknown_operator _ -> Unknown_operator
  | Reserved_word _ -> Reserved_word
  | Underscore_name _ -> Unexpected_name
  | Too_many_tuple_parts _ -> Bad_tuple
  | Module_name_mismatch _ -> Name_mismatch
  | Endless_shader -> Endless_shader
  | Shader_problem _ -> Shader_problem

let title_of_name (problem : Name_error.t) : Title.t =
  match problem with
  | Unknown_module _ -> Module_not_found
  | Not_exposed _ -> Bad_import
  | Unknown_export _ -> Unknown_export
  | Alias_opened { place = In_import; _ } -> Bad_import
  | Alias_opened { place = In_export; _ } -> Bad_export
  | Ambiguous _ -> Ambiguous_name
  | Unknown_kernel _ -> Unknown_kernel
  | Kernel_needs_annotation _ -> Missing_annotation
  | Kernel_arity_mismatch _ -> Bad_kernel_arity
  | Duplicate_declaration _ -> Name_clash
  | Duplicate_binder _ | Duplicate_field _ | Duplicate_type_parameter _ -> Name_clash
  | Duplicate_export _ -> Redundant_export
  | Unbound_type_variable _ -> Unbound_type_variable
  | Unused_type_variable _ -> Unused_type_variable
  | Annotation_mismatch _ -> Name_mismatch
  | Shadow _ -> Shadowing
  | Recursive_alias _ -> Alias_problem
  | Unexpected_port _ -> Unexpected_ports
  | Missing_ports -> No_ports
  | Unbound_value _ -> Naming_error
  | Unknown_constructor _ -> Naming_error
  | Unknown_type _ -> Naming_error
  | Import_cycle _ -> Import_cycle
  | Recursive_value _ -> Cyclic_definition

let title_of_type (problem : Type_error.t) : Title.t =
  match problem with
  | Bad_expression { expected = From_context { context = Call_arity _; _ }; _ } ->
      Too_many_args
  | Bad_expression _ -> Type_mismatch
  | Bad_pattern _ -> Type_mismatch
  | Infinite_type _ -> Infinite_type
  | Bad_arity { expects; given; _ } ->
      if given < expects then Too_few_args else Too_many_args
  | Bad_port _ -> Bad_port
  | Uncarried _ -> Port_error
  | Bad_main _ -> Bad_main_type
  | Bad_flags _ -> Bad_flags
  | Case_without_branches -> Empty_case

let title_of_project (problem : Diagnostic.Project_error.t) : Title.t =
  match problem with
  | Unknown_folder _ -> Unknown_folder
  | No_sources _ -> No_source_files
  | Bad_json _ -> Bad_json
  | Bad_field _ -> Bad_field
  | Bad_value _ -> Bad_value
  | Missing_source_directory _ -> Missing_directory
  | Duplicate_module _ -> Duplicate_module
  | Unknown_entry _ -> Unknown_entry
  | No_entry _ -> No_entry_point
  | Entry_not_exposed _ -> Entry_not_exposed
  | Missing_lock _ -> Missing_lock_file
  | Missing_manifest _ -> No_manifest
  | Existing_project _ -> Existing_project
  | Not_a_package _ -> Not_a_package
  | Missing_exposed _ -> Missing_exposed_module
  | No_npm _ -> No_npm
  | Offline _ -> No_connection
  | Unknown_package _ -> Unknown_package
  | No_version _ -> No_version
  | Bad_range _ -> Range_i_do_not_know
  | Bad_tarball _ -> Bad_tarball
  | Kernel_package _ -> Kernel_package
  | Missing_package _ -> Missing_package
  | Delivery_needs_entry _ -> No_entry_point

let title (problem : Error.problem) =
  Title.to_string
    begin
      match problem with
      | Error.Syntax problem -> title_of_syntax problem
      | Error.Name problem -> title_of_name problem
      | Error.Type problem -> title_of_type problem
      | Error.Project problem -> title_of_project problem
    end

let quote written = "`" ^ written ^ "`"
let indent inner = Doc.indent 4 inner

let args count =
  let noun = if count = 1 then "argument" else "arguments" in
  Printf.sprintf "%d %s" count noun

let ordinal index =
  let suffix =
    match (index mod 100, index mod 10) with
    | (11 | 12 | 13), _ -> "th"
    | _, 1 -> "st"
    | _, 2 -> "nd"
    | _, 3 -> "rd"
    | _, _ -> "th"
  in
  string_of_int index ^ suffix

let bullet_list written =
  match List.rev written with
  | [] -> ""
  | [ only ] -> quote only
  | last :: rest ->
      String.concat ", " (List.rev_map quote rest) ^ " and " ^ quote last

let simple_hint written = Doc.words ("Hint: " ^ written)
let note written = Doc.words ("Note: " ^ written)

let show ~snippet headline body =
  Doc.stack [ Doc.words headline; snippet; body ]

let explain ~snippet headline explanation =
  show ~snippet headline (Doc.words explanation)

let mixing_hint =
  simple_hint
    "Everything in a list must be the same type of value. This way, we never run into unexpected values partway through a List.map, List.foldl, etc. Read <https://elm-lang.org/0.19.1/custom-types> to learn how to \"mix\" types."

let imports_link =
  simple_hint
    "Read <https://elm-lang.org/0.19.1/imports> to see how `import` declarations work in Elm."

let no_implicit_casts =
  note
    "Read <https://elm-lang.org/0.19.1/implicit-casts> to learn why Elm does not implicitly convert Ints to Floats."

let annotations_link =
  Doc.words "Read <https://elm-lang.org/0.19.1/type-annotations> for more advice!"

let hint_of (problem : Hint.t) =
  match problem with
  | Int_float ->
      [
        note
          "Read <https://elm-lang.org/0.19.1/implicit-casts> to learn why Elm does not implicitly convert Ints to Floats. Use toFloat and round to do explicit conversions.";
      ]
  | String_from_int ->
      [
        simple_hint
          "Want to convert an Int into a String? Use the String.fromInt function!";
      ]
  | String_from_float ->
      [
        simple_hint
          "Want to convert a Float into a String? Use the String.fromFloat function!";
      ]
  | String_to_int ->
      [
        simple_hint
          "Want to convert a String into an Int? Use the String.toInt function!";
      ]
  | String_to_float ->
      [
        simple_hint
          "Want to convert a String into a Float? Use the String.toFloat function!";
      ]
  | Anything_to_bool ->
      [
        simple_hint
          "Elm does not have \"truthiness\" such that ints and strings and lists are automatically converted to booleans. Do that conversion explicitly!";
      ]
  | Anything_from_maybe ->
      [
        simple_hint
          "Use Maybe.withDefault to handle possible errors. Longer term, it is usually better to write out the full `case` though!";
      ]
  | Arity_mismatch { found; expected } ->
      let observation =
        if found < expected then
          Printf.sprintf
            "It looks like it takes too few arguments. I was expecting %d more."
            (expected - found)
        else
          Printf.sprintf
            "It looks like it takes too many arguments. I see %d extra."
            (found - expected)
      in
      [ simple_hint observation ]
  | Rigid_pair (one, other) ->
      [
        simple_hint
          (Printf.sprintf
             "Your type annotation uses %s and %s as separate type variables. Your code seems to be saying they are the same though. Maybe they should be the same in your type annotation? Maybe your code uses them in a weird way?"
             (quote one) (quote other));
        annotations_link;
      ]
  | Rigid_wants { written; wanted } ->
      let value name = Some (Printf.sprintf "a %s value" (quote name)) in
      let wanted =
        match Typed.Type.head wanted with
        | TVar variable -> begin
            match Typed.Variable.constraint_of variable with
            | Some (Appendable as carried) ->
                Some (Printf.sprintf "an %s value" (quote (Data.Constraint.name carried)))
            | Some ((Number | Comparable | Comp_appendable) as carried) ->
                value (Data.Constraint.name carried)
            | None -> None
          end
        | TFun _ -> Some "a function"
        | TTup _ -> Some "a tuple"
        | TUnit -> Some "a unit value"
        | TRecord _ | TRowExtend _ | TRowEmpty -> Some "a record"
        | TCustom (name, _) -> value (Data.Name.base name)
        | (TInt | TFloat | TChar | TBool | TStr) as scalar -> value (Message.of_type scalar)
      in
      let promise =
        let things flow =
          Printf.sprintf "The %s in your type annotation is saying that %s can flow through"
            (quote written) flow
        in
        match Data.Constraint.of_written written with
        | None ->
            Printf.sprintf
              "Your type annotation uses type variable %s which means ANY type of value can flow through"
              (quote written)
        | Some Number -> things "ints AND floats"
        | Some Comparable -> things "ints, floats, chars, strings, lists, and tuples"
        | Some (Appendable | Comp_appendable) -> things "strings AND lists"
      in
      Option.fold ~none:[]
        ~some:(fun wanted ->
          [
            simple_hint
              (Printf.sprintf
                 "%s, but your code is saying it specifically wants %s. Maybe change your type annotation to be more specific? Maybe change the code to be more general?"
                 promise wanted);
            annotations_link;
          ])
        wanted
  | Bad_flex_super { direction; required; found } -> begin
      match (required : Data.Constraint.t) with
      | Comparable -> begin
          match Typed.Type.head found with
          | TRecord _ | TRowExtend _ | TRowEmpty ->
              [
                simple_hint
                  "I do not know how to compare records. I can only compare ints, floats, chars, strings, lists of comparable values, and tuples of comparable values. Check out <https://elm-lang.org/0.19.1/comparing-records> for ideas on how to proceed.";
              ]
          | TCustom (name, _) ->
              [
                simple_hint
                  (Printf.sprintf
                     "I do not know how to compare %s values. I can only compare ints, floats, chars, strings, lists of comparable values, and tuples of comparable values."
                     (quote (Data.Name.base name)));
                Doc.words
                  "Check out <https://elm-lang.org/0.19.1/comparing-custom-types> for ideas on how to proceed.";
              ]
          | TVar _ | TInt | TFloat | TChar | TBool | TStr | TUnit | TFun _
          | TTup _ ->
              [
                simple_hint
                  "I only know how to compare ints, floats, chars, strings, lists of comparable values, and tuples of comparable values.";
              ]
        end
      | Appendable -> [ simple_hint "I only know how to append strings and lists." ]
      | Comp_appendable ->
          [ simple_hint "Only strings and lists are both comparable and appendable." ]
      | Number -> begin
          match (Typed.Type.head found, direction) with
          | TStr, Have ->
              [ simple_hint "Try using String.fromInt to convert it to a string?" ]
          | TStr, Need ->
              [ simple_hint "Try using String.toInt to convert it to an integer?" ]
          | ( ( TVar _ | TInt | TFloat | TChar | TBool | TUnit | TFun _
              | TTup _ | TCustom _ | TRecord _ | TRowExtend _ | TRowEmpty ),
              (Have | Need) ) ->
              [ simple_hint "Only Int and Float values work as numbers." ]
        end
    end
  | Fields_missing fields -> begin
      match fields with
      | [] -> []
      | [ only ] ->
          [
            simple_hint
              (Printf.sprintf "Looks like the %s field is missing." (quote only));
          ]
      | _ ->
          [
            simple_hint
              (Printf.sprintf "Looks like fields %s are missing." (bullet_list fields));
          ]
    end
  | Field_typo { typo; possibilities } -> begin
      match Suggest.nearest ~target:typo possibilities with
      | [] -> []
      | nearest :: _ ->
          [
            simple_hint
              (Printf.sprintf
                 "Seems like a record field typo. Maybe %s should be %s?"
                 (quote typo) (quote nearest));
          ]
    end

let hints problems =
  match problems with [] -> [] | problem :: _ -> hint_of problem

let name_of_callee (callee : Category.maybe_name) =
  match callee with
  | No_name -> "this function"
  | Func_name name | Ctor_name name -> quote (Data.Name.base name)
  | Op_name name -> "(" ^ Data.Name.base name ^ ")"

let this_value (callee : Category.maybe_name) =
  match callee with
  | No_name -> "This value"
  | Func_name name | Ctor_name name ->
      Printf.sprintf "The %s value" (quote (Data.Name.base name))
  | Op_name name -> Printf.sprintf "The (%s) operator" (Data.Name.base name)

let this_function (callee : Category.maybe_name) =
  match callee with
  | No_name -> "This function"
  | Func_name name ->
      Printf.sprintf "The %s function" (quote (Data.Name.base name))
  | Ctor_name name ->
      Printf.sprintf "The %s constructor" (quote (Data.Name.base name))
  | Op_name name -> Printf.sprintf "The (%s) operator" (Data.Name.base name)

let with_category this_is (category : Category.t) =
  match category with
  | Local name | Foreign name ->
      Printf.sprintf "This %s value is a:" (quote (Data.Name.base name))
  | Access field -> Printf.sprintf "The value at .%s is a:" field
  | Accessor field ->
      Printf.sprintf "This .%s field access function has type:" field
  | If -> "This `if` expression produces:"
  | Case -> "This `case` expression produces:"
  | List -> this_is ^ " a list of type:"
  | Number -> this_is ^ " a number of type:"
  | Float -> this_is ^ " a float of type:"
  | String -> this_is ^ " a string of type:"
  | Char -> this_is ^ " a character of type:"
  | Shader -> this_is ^ " a GLSL shader of type:"
  | Lambda -> this_is ^ " an anonymous function of type:"
  | Record -> this_is ^ " a record of type:"
  | Tuple -> this_is ^ " a tuple of type:"
  | Unit -> this_is ^ " a unit value:"
  | Call_result callee -> begin
      match callee with
      | No_name | Op_name _ -> this_is ^ ":"
      | Func_name name | Ctor_name name ->
          Printf.sprintf "This %s call produces:" (quote (Data.Name.base name))
    end

let with_pattern_category trying_to_match (category : Category.pattern) =
  trying_to_match
  ^
  match category with
  | P_record -> " record values of type:"
  | P_unit -> " unit values:"
  | P_tuple -> " tuples of type:"
  | P_list -> " lists of type:"
  | P_ctor name ->
      Printf.sprintf " %s values of type:" (quote (Data.Name.base name))
  | P_int -> " integers:"
  | P_str -> " strings:"
  | P_chr -> " characters:"

let comparison namer ~found ~expected ~i_am_seeing ~instead_of ~details =
  let found_doc, expected_doc, problems =
    Message.comparison namer ~found ~expected
  in
  Doc.stack
    ([
       Doc.words i_am_seeing;
       indent found_doc;
       Doc.words instead_of;
       indent expected_doc;
     ]
    @ details @ hints problems)

let lone namer ~found ~expected ~i_am_seeing ~details =
  let found_doc, _, problems = Message.comparison namer ~found ~expected in
  Doc.stack
    ([ Doc.words i_am_seeing; indent found_doc ] @ details @ hints problems)

let mismatch namer ~snippet ~found ~see ~problem ~this_is ~instead_of
    ~details expected =
  show ~snippet problem
    (comparison namer ~found ~expected ~i_am_seeing:(see this_is)
       ~instead_of ~details)

let is_string ty =
  match Typed.Type.head ty with TStr -> true | _ -> false

let is_int ty = match Typed.Type.head ty with TInt -> true | _ -> false
let is_float ty = match Typed.Type.head ty with TFloat -> true | _ -> false

let number_name ty =
  match Typed.Type.head ty with
  | TInt -> Some ("Int", "String.fromInt")
  | TFloat -> Some ("Float", "String.fromFloat")
  | TVar variable -> begin
      match Typed.Variable.constraint_of variable with
      | Some Number -> Some ("number", "String.fromInt")
      | Some (Comparable | Appendable | Comp_appendable) | None -> None
    end
  | TChar | TBool | TStr | TUnit | TFun _ | TTup _ | TCustom _ | TRecord _
  | TRowExtend _ | TRowEmpty ->
      None

let of_operator namer ~snippet ~category ~found ~expected ~side ~operator =
  let written = Data.Name.base operator in
  let problem_and_body = show ~snippet in
  let lone_with ~i_am_seeing ~details =
    lone namer ~found ~expected ~i_am_seeing ~details
  in
  let this_side =
    with_category
      (Printf.sprintf "The %s side of (%s) is" side written)
      category
  in
  let bad_math operation =
    problem_and_body
      (operation ^ " does not work with this value:")
      (lone_with ~i_am_seeing:this_side
         ~details:
           [
             Doc.words
               (Printf.sprintf
                  "But (%s) only works with Int and Float values." written);
           ])
  in
  let bad_comparison () =
    problem_and_body "I cannot do a comparison with this value:"
      (lone_with ~i_am_seeing:this_side
         ~details:
           [
             Doc.words
               (Printf.sprintf
                  "But (%s) only works on Int, Float, Char, and String values. \
                   It can work on lists and tuples of comparable values as \
                   well, but it is usually better to find a different path."
                  written);
           ])
  in
  let bad_bool () =
    problem_and_body "I am struggling with this boolean operation:"
      (lone_with
         ~i_am_seeing:
           (Printf.sprintf
              "Both sides of (%s) must be Bool values, but the %s side is:"
              written side)
         ~details:[])
  in
  let bad_division ~kind ~needs ~mistaken ~advice ~examples =
    let body =
      if mistaken then
        Doc.stack
          [
            Doc.words advice;
            Doc.above (List.map (fun line -> indent (Doc.text line)) examples);
            no_implicit_casts;
          ]
      else
        lone_with
          ~i_am_seeing:
            (Printf.sprintf
               "The %s side of (%s) must be %s, but instead I am seeing:" side
               written needs)
          ~details:[]
    in
    problem_and_body
      (Printf.sprintf "The (%s) operator is specifically for %s division:"
         written kind)
      body
  in
  let bad_float_division () =
    bad_division ~kind:"floating-point" ~needs:"a Float"
      ~mistaken:(is_int found)
      ~advice:
        (Printf.sprintf
           "The %s side of (/) must be a Float, but I am seeing an Int. I recommend:"
           side)
      ~examples:
        [
          "toFloat for explicit conversions     (toFloat 5 / 2) == 2.5";
          "(//)    for integer division         (5 // 2)        == 2";
        ]
  in
  let bad_integer_division () =
    bad_division ~kind:"integer" ~needs:"an Int" ~mistaken:(is_float found)
      ~advice:
        (Printf.sprintf
           "The %s side of (//) must be an Int, but I am seeing a Float. I recommend doing the conversion explicitly with one of these functions:"
           side)
      ~examples:
        [
          "round 3.5     == 4";
          "floor 3.5     == 3";
          "ceiling 3.5   == 4";
          "truncate 3.5  == 3";
        ]
  in
  let bad_append () =
    match number_name found with
    | Some (thing, conversion) ->
        problem_and_body
          (Printf.sprintf
             "The (++) operator can append List and String values, but not %s \
              values like this:"
             thing)
          (Doc.words
             (Printf.sprintf
                "Try using %s to turn it into a string? Or put it in [] to \
                 make it a list? Or switch to the (::) operator?"
                conversion))
    | None ->
        problem_and_body "The (++) operator cannot append this type of value:"
          (lone_with
             ~i_am_seeing:(with_category "I am seeing" category)
             ~details:
               [
                 Doc.words
                   "But the (++) operator is only for appending List and \
                    String values. Maybe put this value in [] to make it a \
                    list?";
               ])
  in
  let both_sides ~note_about =
    problem_and_body
      (Printf.sprintf "I need both sides of (%s) to be the same type:" written)
      (comparison namer ~found:expected ~expected:found
         ~i_am_seeing:(Printf.sprintf "The left side of (%s) is:" written)
         ~instead_of:"But the right side is:" ~details:[ Doc.words note_about ])
  in
  match (written, side) with
  | "+", _ when is_string found ->
      problem_and_body
        "I cannot do addition with String values like this one:"
        (Doc.stack
           [
             Doc.words "The (+) operator only works with Int and Float values.";
             simple_hint "Switch to the (++) operator to append strings!";
           ])
  | "+", _ -> bad_math "Addition"
  | "-", _ -> bad_math "Subtraction"
  | "*", _ -> bad_math "Multiplication"
  | "^", _ -> bad_math "Exponentiation"
  | "/", _ -> bad_float_division ()
  | "//", _ -> bad_integer_division ()
  | ("&&" | "||"), _ -> bad_bool ()
  | ("<" | ">" | "<=" | ">="), "left" -> bad_comparison ()
  | ("<" | ">" | "<=" | ">="), _ ->
      both_sides
        ~note_about:
          (Printf.sprintf
             "I cannot compare different types though! Which side of (%s) is \
              the problem?"
             written)
  | ("==" | "/="), _ ->
      if is_float found || is_float expected then
        both_sides
          ~note_about:
            "Note: Equality on floats is not 100% reliable due to the design \
             of IEEE 754. I recommend a check like (abs (x - y) < 0.0001) \
             instead."
      else
        both_sides
          ~note_about:
            "Different types can never be equal though! Which side is messed up?"
  | "++", _ -> bad_append ()
  | _, _ ->
      problem_and_body
        (Printf.sprintf "The %s argument of (%s) is causing problems:" side
           written)
        (comparison namer ~found ~expected
           ~i_am_seeing:
             (with_category (Printf.sprintf "The %s argument is" side) category)
           ~instead_of:
             (Printf.sprintf "But (%s) needs the %s argument to be:" written
                side)
           ~details:[])

let of_expression source region category found (expected : Expectation.t) =
  let namer = Message.namer () in
  let snippet = Snippet.of_region source region in
  let see this_is = with_category this_is category in
  let mismatch = mismatch namer ~snippet ~found ~see in
  let bad_type ~problem ~this_is ~details expected =
    show ~snippet problem
      (lone namer ~found ~expected ~i_am_seeing:(see this_is) ~details)
  in
  match expected with
  | No_expectation expected ->
      mismatch expected
        ~problem:"This expression is being used in an unexpected way:"
        ~this_is:"It is" ~instead_of:"But you are trying to use it as:"
        ~details:[]
  | From_annotation { name; sub; expected } ->
      let thing =
        match sub with
        | Typed_body -> Printf.sprintf "body of the %s definition:" (quote name)
      in
      let this_is = match sub with Typed_body -> "The body is" in
      mismatch expected
        ~problem:("Something is off with the " ^ thing)
        ~this_is
        ~instead_of:
          (Printf.sprintf "But the type annotation on %s says it should be:"
             (quote name))
        ~details:[]
  | From_context { context; expected } -> begin
      match context with
      | List_entry index ->
          let ith = ordinal index in
          mismatch expected
            ~problem:
              ("The " ^ ith
             ^ " element of this list does not match all the previous elements:")
            ~this_is:("The " ^ ith ^ " element is")
            ~instead_of:"But all the previous elements in the list are:"
            ~details:[ mixing_hint ]
      | Negate ->
          bad_type expected
            ~problem:"I do not know how to negate this type of value:"
            ~this_is:"It is"
            ~details:
              [ Doc.words "But I only now how to negate Int and Float values." ]
      | Op_left operator ->
          of_operator namer ~snippet ~category ~found ~expected ~side:"left"
            ~operator
      | Op_right operator ->
          of_operator namer ~snippet ~category ~found ~expected ~side:"right"
            ~operator
      | If_condition ->
          bad_type expected
            ~problem:
              "This `if` condition does not evaluate to a boolean value, True or False."
            ~this_is:"It is"
            ~details:
              [ Doc.words "But I need this `if` condition to be a Bool value." ]
      | If_branch index ->
          let ith = ordinal index in
          mismatch expected
            ~problem:
              ("The " ^ ith
             ^ " branch of this `if` does not match all the previous branches:")
            ~this_is:("The " ^ ith ^ " branch is")
            ~instead_of:"But all the previous branches result in:"
            ~details:
              [
                simple_hint
                  "All branches in an `if` must produce the same type of values. This way, no matter which branch we take, the result is always a consistent shape. Read <https://elm-lang.org/0.19.1/custom-types> to learn how to \"mix\" types.";
              ]
      | Case_branch index ->
          let ith = ordinal index in
          mismatch expected
            ~problem:
              ("The " ^ ith
             ^ " branch of this `case` does not match all the previous branches:")
            ~this_is:("The " ^ ith ^ " branch is")
            ~instead_of:"But all the previous branches result in:"
            ~details:
              [
                simple_hint
                  "All branches in a `case` must produce the same type of values. This way, no matter which branch we take, the result is always a consistent shape. Read <https://elm-lang.org/0.19.1/custom-types> to learn how to \"mix\" types.";
              ]
      | Call_arity { callee; given } ->
          let takes = Typed.Type.arrows found in
          let complaint =
            if takes = 0 then
              Printf.sprintf "%s is not a function, but it was given %s."
                (this_value callee) (args given)
            else
              Printf.sprintf "%s expects %s, but it got %d instead."
                (this_function callee) (args takes) given
          in
          Doc.stack
            [
              Doc.words complaint;
              snippet;
              Doc.words "Are there any missing commas? Or missing parentheses?";
            ]
      | Call_arg { callee; index } ->
          let ith = ordinal index in
          let earlier_arguments =
            if index = 1 then []
            else
              [
                simple_hint
                  "I always figure out the argument types from left to right. If an argument is acceptable, I assume it is \"correct\" and move on. So the problem may actually be in one of the previous arguments!";
              ]
          in
          mismatch expected
            ~problem:
              (Printf.sprintf "The %s argument to %s is not what I expect:" ith
                 (name_of_callee callee))
            ~this_is:"This argument is"
            ~instead_of:
              (Printf.sprintf "But %s needs the %s argument to be:"
                 (name_of_callee callee) ith)
            ~details:earlier_arguments
      | Record_access { field } ->
          bad_type expected
            ~problem:"This is not a record, so it has no fields to access!"
            ~this_is:"It is"
            ~details:
              [
                Doc.words
                  (Printf.sprintf "But I need a record with a %s field!" field);
              ]
      | Record_update_value field ->
          mismatch expected
            ~problem:
              (Printf.sprintf "I cannot update the %s field like this:"
                 (quote field))
            ~this_is:"You are trying to update it to be"
            ~instead_of:"But it should be:" ~details:[]
    end

let of_pattern source region category found (expected : Expectation.pattern) =
  let namer = Message.namer () in
  let snippet = Snippet.of_region source region in
  let see this_is = with_pattern_category this_is category in
  let mismatch = mismatch namer ~snippet ~found ~see in
  match expected with
  | Pattern_no_expectation expected ->
      mismatch expected
        ~problem:"This pattern is being used in an unexpected way:"
        ~this_is:"It is" ~instead_of:"But it needs to match:" ~details:[]
  | Pattern_from_context { context; expected } -> begin
      match context with
      | P_case_match index ->
          if index = 1 then
            mismatch expected
              ~problem:"The 1st pattern in this `case` causing a mismatch:"
              ~this_is:"The first pattern is trying to match"
              ~instead_of:"But the expression between `case` and `of` is:"
              ~details:
                [
                  Doc.words
                    "These can never match! Is the pattern the problem? Or is it the expression?";
                ]
          else
            let ith = ordinal index in
            mismatch expected
              ~problem:
                (Printf.sprintf
                   "The %s pattern in this `case` does not match the previous ones."
                   ith)
              ~this_is:("The " ^ ith ^ " pattern is trying to match")
              ~instead_of:"But all the previous patterns match:"
              ~details:
                [
                  note
                    "A `case` expression can only handle one type of value, so you may want to use <https://elm-lang.org/0.19.1/custom-types> to handle \"mixing\" types.";
                ]
      | P_ctor_arg { name; index } ->
          let ith = ordinal index in
          mismatch expected
            ~problem:
              (Printf.sprintf "The %s argument to %s is weird." ith
                 (quote (Data.Name.base name)))
            ~this_is:"It is trying to match"
            ~instead_of:
              (Printf.sprintf "But %s needs its %s argument to be:"
                 (quote (Data.Name.base name))
                 ith)
            ~details:[]
      | P_list_entry index ->
          let ith = ordinal index in
          mismatch expected
            ~problem:
              (Printf.sprintf
                 "The %s pattern in this list does not match all the previous ones:"
                 ith)
            ~this_is:("The " ^ ith ^ " pattern is trying to match")
            ~instead_of:"But all the previous patterns in the list are:"
            ~details:[ mixing_hint ]
      | P_tail ->
          mismatch expected ~problem:"The pattern after (::) is causing issues."
            ~this_is:"The pattern after (::) is trying to match"
            ~instead_of:"But it needs to match lists like this:" ~details:[]
    end

let of_type_problem source region (problem : Type_error.t) =
  let snippet = Snippet.of_region source region in
  let explain = explain ~snippet in
  match problem with
  | Bad_expression { category; found; expected } ->
      of_expression source region category found expected
  | Bad_pattern { category; found; expected } ->
      of_pattern source region category found expected
  | Infinite_type { category; found } ->
      let namer = Message.namer () in
      Doc.stack
        [
          Doc.words
            begin
              match category with
              | Category.Local name | Category.Foreign name ->
                  Printf.sprintf
                    "I am inferring a weird self-referential type for %s:"
                    (quote (Data.Name.base name))
              | List | Number | Float | String | Char | Shader | If | Case
              | Call_result _ | Lambda | Accessor _ | Access _ | Record | Tuple
              | Unit ->
                  "I am inferring a weird self-referential type here:"
            end;
          snippet;
          Doc.words
            "Here is my best effort at writing down the type. You will see ? for parts of the type that repeat something already printed out infinitely.";
          indent (Message.alone namer found);
          simple_hint
            "The problem is often in the most recently added pattern or function. Try commenting out that code to see if it helps.";
        ]
  | Bad_arity { thing; name; expects; given } ->
      let what = match thing with A_type -> "type" | A_variant -> "variant" in
      let question =
        if given < expects then
          "What is missing? Are some parentheses misplaced?"
        else if given - expects = 1 then
          "Which is the extra one? Maybe some parentheses are missing?"
        else "Which are the extra ones? Maybe some parentheses are missing?"
      in
      explain
        (Printf.sprintf "The %s %s needs %s, but I see %d instead:"
           (quote (Data.Name.base name))
           what (args expects) given)
        question
  | Bad_port { name; fault } ->
      let opening, advice =
        match fault with
        | Neither_effect ->
            ( Printf.sprintf "I am confused about the %s port declaration:" (quote name),
              "Ports need to produce a command (Cmd) or a subscription (Sub), but this is neither." )
        | Several_values ->
            ( Printf.sprintf "The %s port can only send ONE value out to JavaScript:" (quote name),
              "Put all of these items into a tuple or a record to send them out." )
        | Silent_message ->
            ( Printf.sprintf "The %s port cannot send any messages to the `update` function:" (quote name),
              "It must produce a (Cmd msg) type. Notice the lower case `msg` type variable. The command will trigger some JavaScript, but it will not send anything back." )
        | Crooked_subscription ->
            ( Printf.sprintf "There is something off about this %s port declaration:" (quote name),
              Printf.sprintf
                "To receive messages from JavaScript, define a port like `port %s : (Int -> msg) -> Sub msg`. The only thing you can change here is the `Int` type."
                name )
      in
      explain opening advice
  | Uncarried { name; part } ->
      let what, advice =
        match part with
        | Unspecified ->
            ( "an unspecified type",
              "Type variables cannot flow through ports. I need to know exactly what type of data I am getting, so that unexpected data cannot sneak in and crash the program." )
        | Extended_record ->
            ( "an extended record",
              "But the exact shape of the record must be known at compile time. No type variables!" )
        | Unknown_value typ ->
            ( Printf.sprintf "a %s value" (quote (Message.of_type typ)),
              "I cannot handle that. The types that CAN flow in and out are Ints, Floats, Bools, Strings, Maybes, Lists, Arrays, tuples, records, and JSON values. With JSON encoders and decoders you can let any other type through." )
      in
      explain (Printf.sprintf "The %s port is trying to transmit %s:" (quote name) what) advice
  | Bad_main { found } ->
      Doc.stack
        [
          Doc.words "I cannot handle this type of `main` value:";
          snippet;
          Doc.words "The type of `main` value I am seeing is:";
          indent (Doc.text (Message.of_type found));
          Doc.words
            "I only know how to handle Html, Svg, and Programs though. Modify `main` to be one of those types of values!";
        ]
  | Bad_flags { part } ->
      let what, advice =
        match part with
        | Unspecified ->
            ( "an unspecified type",
              "But type variables like `flags` cannot be given as flags. I need to know exactly what type of data I am getting, so that unexpected data cannot sneak in and crash the program." )
        | Extended_record ->
            ( "an extended record",
              "But the exact shape of the record must be known at compile time. No type variables!" )
        | Unknown_value typ ->
            ( Printf.sprintf "a %s value" (quote (Message.of_type typ)),
              "I cannot handle that. The types that CAN be in flags are Ints, Floats, Bools, Strings, Maybes, Lists, Arrays, tuples, records, and JSON values. With JSON decoders you can let any other type through." )
      in
      explain (Printf.sprintf "Your `main` program wants %s from JavaScript:" what) advice
  | Case_without_branches ->
      explain "This `case` does not have any branches:"
        "A `case` needs at least one branch, so I know what to do with the value it is given."

let highlight written =
  Doc.above
    (List.map (fun text -> indent (Doc.yellow (Doc.text text))) written)

let closest heading written =
  Doc.above [ Doc.words heading; Doc.blank; highlight written ]

let cycle written =
  indent (Doc.text (String.concat " -> " (written @ [ List.hd written ])))

let cannot_find ~snippet ~what ~name ~bare ~prefix ~near =
  let without, with_names =
    match (prefix : Name_error.prefix) with
    | No_prefix ->
        ( "Is there an `import` or `exposing` missing up top?",
          "These names seem close though:" )
    | Unknown_prefix qualifier ->
        ( Printf.sprintf "I cannot find a %s module. Is there an `import` for it?"
            (quote qualifier),
          Printf.sprintf
            "I cannot find a %s import. These names seem close though:"
            (quote qualifier) )
    | Known_prefix qualifier ->
        let absent =
          Printf.sprintf "The %s module does not expose a %s %s."
            (quote qualifier) (quote bare) what
        in
        (absent, absent ^ " These names seem close though:")
  in
  Doc.stack
    ([
       Doc.words (Printf.sprintf "I cannot find a %s %s:" (quote name) what);
       snippet;
     ]
    @ begin
        match near with
        | [] -> [ Doc.words without ]
        | _ -> [ closest with_names near ]
      end
    @ [ imports_link ])

let of_name_problem source region (problem : Name_error.t) =
  let snippet = Snippet.of_region source region in
  let explain = explain ~snippet in
  let show = show ~snippet in
  match problem with
  | Unknown_module { qualifier; near } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "You are trying to import a %s module:"
               (quote qualifier));
          snippet;
          begin
            match near with
            | [] -> Doc.words "I cannot find it anywhere in this project!"
            | _ ->
                closest
                  "I looked through the modules of this project, but I cannot find it! Maybe it is a typo for one of these names?"
                  near
          end;
          imports_link;
        ]
  | Not_exposed { module_name; name; near } ->
      show
        (Printf.sprintf "The %s module does not expose %s:"
           (quote module_name) (quote name))
        begin
          match near with
          | [] ->
              Doc.words
                "I cannot find any super similar exposed names. Maybe it is private?"
          | [ only ] ->
              Doc.words
                (Printf.sprintf "Maybe you want %s instead?" (quote only))
          | _ -> closest "These names seem close though:" near
        end
  | Unknown_export { kind; name; near } ->
      show
        (Printf.sprintf "You are trying to expose a %s named %s but I cannot find its definition."
           (Name_error.string_of_exported kind) (quote name))
        begin
          match near with
          | [] ->
              Doc.words
                "I do not see any super similar names in this file. Is the definition missing?"
          | [ only ] -> Doc.words (Printf.sprintf "Maybe you want %s instead?" (quote only))
          | _ -> closest "These names seem close though:" near
        end
  | Alias_opened { place; type_name } ->
      explain
        (Printf.sprintf "The %s type alias cannot be followed by (..) like this:" (quote type_name))
        begin
          match place with
          | In_import -> "Remove the (..) and it should work."
          | In_export ->
              "The (..) syntax exposes the variants of a custom type, and an alias has none. Remove the (..) and you should be fine!"
        end
  | Ambiguous { name; modules } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "This usage of %s is ambiguous:" (quote name));
          snippet;
          Doc.words
            (Printf.sprintf "It could refer to a value from %s."
               (bullet_list modules));
          Doc.words
            "Whatever it is, use a qualified name to say which one you want.";
        ]
  | Unknown_kernel { module_name; exported_name } ->
      explain
        (Printf.sprintf "There is no %s kernel value:"
           (quote (module_name ^ "." ^ exported_name)))
        "Kernel values are the primitives the compiler knows about, and this is not one of them."
  | Kernel_needs_annotation { name } ->
      explain
        (Printf.sprintf
           "The %s definition has a kernel body, so it needs a type annotation:"
           (quote name))
        "A kernel value takes its type from the annotation alone, so I cannot work it out without one."
  | Kernel_arity_mismatch { declared; kernel } ->
      explain
        (Printf.sprintf
           "This annotation takes %s, but the kernel value it names takes %s:"
           (args declared) (args kernel))
        "The two have to agree."
  | Duplicate_declaration { name } ->
      explain
        (Printf.sprintf "This file has multiple %s declarations." (quote name))
        "How can I know which one you want? Rename one of them!"
  | Duplicate_binder { name } ->
      show
        (Printf.sprintf "This pattern uses %s more than once:" (quote name))
        (simple_hint
           "Rename one of them to make it clear which one you want. Elm does not allow a name to be defined twice.")
  | Duplicate_export { name } ->
      explain
        (Printf.sprintf "You are trying to expose %s multiple times!" (quote name))
        "Remove one of them and you should be all set!"
  | Duplicate_field { name } ->
      explain
        (Printf.sprintf "This record has multiple %s fields:" (quote name))
        "How can I know which one you want? Rename one of them!"
  | Duplicate_type_parameter { type_name; name } ->
      explain
        (Printf.sprintf "The %s type has multiple %s type variables:" (quote type_name) (quote name))
        "Rename one of them so that I can tell them apart."
  | Unbound_type_variable { type_name; name } ->
      explain
        (Printf.sprintf "The %s type uses an unbound type variable %s in its definition:"
           (quote type_name) (quote name))
        (Printf.sprintf
           "Add it to the declaration, like %s. Otherwise the variable would be a hidden type that nobody can name."
           (quote (type_name ^ " " ^ name)))
  | Unused_type_variable { type_name; name } ->
      explain
        (Printf.sprintf "Type alias %s does not use the %s type variable:" (quote type_name)
           (quote name))
        "I recommend removing it from the declaration."
  | Annotation_mismatch { annotated; defined } ->
      explain
        (Printf.sprintf "I just saw a type annotation for %s, but it is followed by a definition for %s:"
           (quote annotated) (quote defined))
        "These names do not match! Is there a typo?"
  | Shadow { name } ->
      show
        (Printf.sprintf "The name %s is already defined, but it is defined AGAIN over here:"
           (quote name))
        (Doc.stack
           [
             Doc.words
               "Think of a more helpful name for one of them and you should be all set!";
             simple_hint
               "Two things with one name are easy to confuse, so I do not allow it. Read <https://elm-lang.org/0.19.1/shadowing> for more details on this choice.";
           ])
  | Recursive_alias { names = [ _ ] } ->
      explain "This type alias is recursive, forming an infinite type!"
        "When I expand a recursive type alias, it just keeps getting bigger and bigger. Try this instead: turn it into a custom type, whose variants can mention the type itself."
  | Recursive_alias { names } ->
      Doc.stack
        [
          Doc.words "This type alias is part of a mutually recursive set of type aliases:";
          snippet;
          cycle names;
          Doc.words
            "When I expand them, they just keep getting bigger and bigger. Turn at least one of them into a custom type.";
        ]
  | Unexpected_port { name } ->
      explain
        (Printf.sprintf "You are declaring the port %s in a normal module:" (quote name))
        "Switch this to say `port module` instead, marking that this module contains port declarations."
  | Missing_ports ->
      explain "This module does not declare any ports, but it says it will:"
        "Switch this to `module` and you should be all set!"
  | Unbound_value { name; prefix; near } ->
      cannot_find ~snippet ~what:"variable" ~name:(Data.Name.to_string name)
        ~bare:(Data.Name.base name) ~prefix ~near
  | Unknown_constructor { name; prefix; near } ->
      cannot_find ~snippet ~what:"variant" ~name:(Data.Name.to_string name)
        ~bare:(Data.Name.base name) ~prefix ~near
  | Unknown_type { name; prefix; near } ->
      cannot_find ~snippet ~what:"type" ~name:(Data.Name.to_string name)
        ~bare:(Data.Name.base name) ~prefix ~near
  | Import_cycle { modules } ->
      Doc.stack
        [
          Doc.words "Your module imports form a cycle:";
          snippet;
          cycle modules;
          Doc.words
            "Learn more about why this is not allowed at <https://elm-lang.org/0.19.1/import-cycles>.";
        ]
  | Recursive_value { names } ->
      Doc.stack
        [
          Doc.words "This definition is causing an infinite loop:";
          snippet;
          cycle names;
          Doc.words
            "The definition depends on itself, so I cannot compute its value. Functions may call each other, but values may not.";
        ]

let of_syntax_problem source region (problem : Syntax_error.t) =
  let snippet = Snippet.of_region source region in
  let explain = explain ~snippet in
  match problem with
  | Unexpected_input { found } ->
      explain "I got stuck here:"
        (Printf.sprintf "I was not expecting %s at this point." (quote found))
  | Unfinished { what } ->
      explain
        (Printf.sprintf "This %s stops before it is finished:" (Syntax_error.string_of_unfinished what))
        "I was expecting more of it. Lines that continue it must be indented further than its first line."
  | Unknown_character { found } ->
      explain
        (Printf.sprintf "I do not know what %s means here:" (quote found))
        "This character cannot start anything I know of."
  | Unterminated { what } ->
      explain
        (Printf.sprintf
           "I cannot find the end of this %s:"
           (Syntax_error.describe_open what))
        "Add the closing mark, or delete it and start again."
  | Empty_character ->
      explain "I thought I was parsing a character, but I got stuck here:"
        "Characters look like 'c' and hold exactly one character. For text, use double quotes instead."
  | Crowded_character ->
      explain "This character literal holds more than one character:"
        "Characters hold exactly one character. Use double quotes for text of any length."
  | Unknown_escape { found } ->
      explain
        (Printf.sprintf "I do not know the escape %s:" (quote ("\\" ^ found)))
        "The escapes I know are \\n, \\t, \\r, \\\", \\', \\\\ and \\u{...}."
  | Number_too_big { found } ->
      explain
        (Printf.sprintf "I cannot hold a whole number as big as %s:" (quote found))
        "Whole numbers are exact only up to 9007199254740991. Write a Float like 1.0e20 for anything this big."
  | Leading_zeros ->
      explain "I do not accept numbers with leading zeros:"
        "Just delete the leading zeros and it should work!"
  | Weird_number { found } ->
      explain
        (Printf.sprintf "I thought I was reading a number, but %s is not one:" (quote found))
        "Numbers look like 42, 0x002B, 3.14 and 6.022e23."
  | Bad_code_point { digits } ->
      explain "Every code point needs four to six digits:"
        (Option.fold ~none:"The biggest code point is \\u{10FFFF}."
           ~some:(Printf.sprintf "Try \\u{%04X} instead?")
           (int_of_string_opt ("0x" ^ digits)))
  | Tab ->
      explain "I ran into a tab, but tabs are not allowed in Elm files."
        "Replace the tab with spaces."
  | Unknown_operator { found } ->
      explain
        (Printf.sprintf "I do not recognize the %s operator." (quote found))
        "Check its spelling, or put a space between two operators that stand side by side."
  | Reserved_word { found } ->
      explain
        (Printf.sprintf "It looks like you are trying to use %s here:" (quote found))
        "But this is a reserved word! Try using a different name."
  | Underscore_name { found } ->
      explain
        (Printf.sprintf "Names cannot start with an underscore like %s does:" (quote found))
        "You can either have an underscore like _ to ignore the value, or you can have a name like x to use the matched value."
  | Too_many_tuple_parts { given } ->
      explain
        (Printf.sprintf
           "I only accept tuples of two or three parts, but this one has %d:"
           given)
        "Switch to a record. Records can hold as many values as you need, and each one has a name."
  | Module_name_mismatch { expected } ->
      explain "It looks like this module name is out of sync:"
        (Printf.sprintf
           "I need it to match the file path, so I was expecting to see %s here. Usually a mismatch like this means the file was moved or renamed. Change the name to match the path, or move the file to match the name."
           (quote expected))
  | Endless_shader ->
      explain "I cannot find the end of this shader:"
        "Add a |] somewhere after this to end the shader."
  | Shader_problem { lines } ->
      show ~snippet "I ran into a problem while parsing this GLSL block."
        (Doc.stack
           [
             Doc.words
               "I use a 3rd party GLSL parser for now, and I did my best to extract their error message:";
             indent (Doc.above (List.map Doc.text lines));
           ])

let suggestions_of (problem : Error.problem) =
  match problem with
  | Error.Name (Unbound_value { near; _ })
  | Error.Name (Unknown_constructor { near; _ })
  | Error.Name (Unknown_type { near; _ })
  | Error.Name (Unknown_module { near; _ })
  | Error.Name (Not_exposed { near; _ })
  | Error.Name (Unknown_export { near; _ }) ->
      near
  | Error.Name
      ( Alias_opened _ | Ambiguous _ | Unknown_kernel _
      | Kernel_needs_annotation _ | Kernel_arity_mismatch _
      | Duplicate_declaration _ | Duplicate_binder _ | Import_cycle _
      | Recursive_value _ | Duplicate_export _ | Duplicate_field _ | Duplicate_type_parameter _
      | Unbound_type_variable _ | Unused_type_variable _ | Annotation_mismatch _ | Shadow _
      | Recursive_alias _ | Unexpected_port _ | Missing_ports )
  | Error.Type _ | Error.Syntax _ | Error.Project _ ->
      []

let rec drawn ~inside (pattern : Typed.Pattern.t) =
  match pattern.pattern with
  | P_T_anything | P_T_var _ -> "_"
  | P_T_unit -> "()"
  | P_T_int value -> string_of_int value
  | P_T_str text -> "\"" ^ text ^ "\""
  | P_T_chr letter -> "'" ^ letter ^ "'"
  | P_T_record fields -> "{ " ^ String.concat ", " fields ^ " }"
  | P_T_alias (aliased, _) -> drawn ~inside aliased
  | P_T_tuple items ->
      "( " ^ String.concat ", " (List.map (drawn ~inside:false) items) ^ " )"
  | P_T_list items ->
      "[" ^ String.concat "," (List.map (drawn ~inside:false) items) ^ "]"
  | P_T_cons (head, tail) ->
      let written =
        drawn ~inside:true head ^ " :: " ^ drawn ~inside:false tail
      in
      if inside then "(" ^ written ^ ")" else written
  | P_T_ctor (name, []) -> Data.Name.base name
  | P_T_ctor (name, arguments) ->
      let written =
        Data.Name.base name ^ " "
        ^ String.concat " " (List.map (drawn ~inside:true) arguments)
      in
      if inside then "(" ^ written ^ ")" else written

let of_warning source (warning : Warning.t) =
  let snippet = Snippet.of_region source warning.region in
  let report title message =
    { title; region = warning.region; suggestions = []; message }
  in
  match warning.problem with
  | Missing_patterns { unhandled } ->
      report "MISSING PATTERNS"
        (Doc.stack
           [
             Doc.words
               "This `case` does not have branches for all possibilities:";
             snippet;
             closest "Missing possibilities include:"
               (List.map (drawn ~inside:false) unhandled);
             Doc.words
               "I would have to crash if I saw one of those. Add branches for them!";
           ])
  | Redundant_pattern { index } ->
      report "REDUNDANT PATTERN"
        (explain ~snippet
           (Printf.sprintf "The %s pattern is redundant:" (ordinal index))
           "Any value with this shape will be handled by a previous pattern, so it should be removed.")

let of_project_problem source region (problem : Diagnostic.Project_error.t) =
  let snippet () = Snippet.of_region source region in
  match problem with
  | Unknown_folder { folder } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "I cannot find the folder %s." (quote folder));
          Doc.words
            "Point me at a folder that exists, and I will look for source files there.";
        ]
  | No_sources { folder } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf
               "I looked for source files in %s and every folder inside it, but I found none."
               (quote folder));
          Doc.words
            "Point me at the folder that holds your source files, and I will start from there.";
        ]
  | Bad_json { problem; _ } ->
      Doc.stack
        [
          Doc.words "I got stuck while reading this file as JSON:";
          indent (Doc.words problem);
          Doc.words
            "JSON wants commas between fields, double quotes around every name, and no trailing comma before a closing brace.";
        ]
  | Bad_field { field; _ } ->
      Doc.words
        (Printf.sprintf
           "The %s field is missing from this file, or it is not what I expected."
           (quote field))
  | Bad_value { expected; _ } ->
      Doc.words
        (Printf.sprintf "Something in this file is not what I expected. I need %s there."
           expected)
  | Missing_source_directory { folder; _ } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf
               "One of the source directories is %s, but there is no such folder."
               (quote folder));
          Doc.words
            "Create it, or take it out of the `source-directories` field.";
        ]
  | Unknown_entry { path } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf
               "I was told to start from %s, but there is no such file in this project."
               (quote path));
          Doc.words
            "Check the spelling, or put the file in one of the source directories.";
        ]
  | No_entry { module_name; declaration } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf
               "I was told to start from %s, but it has no %s declaration."
               (quote module_name) (quote declaration));
          Doc.words
            (Printf.sprintf "A program starts from %s. Add it, and I will know what to run."
               (quote declaration));
        ]
  | Entry_not_exposed { delivery; module_name; declaration } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "I start from this %s value, but %s keeps it to itself:"
               (quote declaration) (quote module_name));
          snippet ();
          Doc.words
            (Printf.sprintf
               "The %s delivery reaches the entry point through the exports of its module. Put %s in the exposing list of %s."
               (quote delivery) (quote declaration) (quote module_name));
        ]
  | Missing_manifest { file } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "I do not see a %s file here." (quote file));
          Doc.words
            "That file says what your project is called and which packages it needs, and I install from it.";
        ]
  | Existing_project { file } ->
      Doc.words
        (Printf.sprintf
           "There is a project file here already, %s, so there is nothing for me to initialize!"
           (quote file))
  | Not_a_package { file } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "I can only publish packages, but %s describes an application."
               (quote file));
          Doc.words
            {|Set "type" to "package" and add "name", "version", "summary", "license" and "exposed-modules".|};
        ]
  | Missing_exposed { file; module_name } ->
      Doc.words
        (Printf.sprintf
           "%s exposes %s, but there is no such module in src. Add it, or take it out of \"exposed-modules\"."
           (quote file) (quote module_name))
  | No_npm _ ->
      Doc.stack
        [
          Doc.words "I publish through npm, but I cannot find the npm command.";
          Doc.words "Install Node.js, which comes with npm, and try again.";
        ]
  | Offline { url; problem } ->
      Doc.stack
        [
          Doc.words "I could not reach the package registry.";
          indent (Doc.words problem);
          Doc.words (Printf.sprintf "I was asking %s." (quote url));
        ]
  | Unknown_package { package; asked_by; _ } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "%s asks for %s, and the registry has never heard of it."
               (quote asked_by) (quote package));
          Doc.words "Check the spelling, or publish it first.";
        ]
  | No_version { package; asked; _ } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "I cannot find one version of %s that everyone agrees on."
               (quote package));
          indent
            (Doc.above
               (List.map
                  (fun (who, range) ->
                    Doc.words
                      (Printf.sprintf "%s wants %s" (quote who) (quote range)))
                  asked));
          Doc.words
            "Widen one of these ranges, or ask for a version that works with the rest.";
        ]
  | Bad_range { package; version; dependency; range; _ } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "%s %s asks for %s at %s, and I do not know that way of writing a range."
               (quote package) (quote version) (quote dependency)
               (quote range));
          Doc.words
            "I know an exact version like `1.2.0`, and a caret range like `^1.2.0`. I am not a full npm client, and packages written for npm may ask in ways I cannot follow.";
        ]
  | Bad_tarball { package; version; problem; _ } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "I downloaded %s %s, and something is wrong with it."
               (quote package) (quote version));
          indent (Doc.words problem);
          Doc.words "I have not unpacked it, so your project is untouched.";
        ]
  | Kernel_package { package; version; _ } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf
               "%s %s is written against the runtime of Elm, with kernel JavaScript or an effect module, and dartea cannot run it."
               (quote package) (quote version));
          Doc.words
            "dartea brings its own versions of packages like this one, and this one is not among them yet.";
        ]
  | Missing_lock { file; lock } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf
               "The %s file lists dependencies, but I do not see a %s file next to it."
               (quote file) (quote lock));
          Doc.words
            "I compile against exact versions, so I need the resolved ones written down.";
          Doc.words "Run `dartea install`, and I will work them out and save them.";
        ]
  | Missing_package { package; version; looked; _ } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "I need %s at version %s, and I cannot find it."
               (quote package) (quote version));
          Doc.words (Printf.sprintf "I looked in %s." (quote looked));
          Doc.words
            "Run `dartea install` to fetch it, or drop it from the dependencies.";
        ]
  | Delivery_needs_entry { delivery } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "The %s delivery needs to know where the program starts."
               (quote delivery));
          Doc.words
            "Name the file it lives in, and I will start from there.";
        ]
  | Duplicate_module { name; one; other } ->
      Doc.stack
        [
          Doc.words
            (Printf.sprintf "I found more than one file for the module %s:"
               (quote name));
          indent (Doc.above [ Doc.text one; Doc.text other ]);
          Doc.words
            "I cannot tell which one you mean. Delete one of them, or move it out of the source directories.";
        ]

let of_error source (error : Error.t) =
  let message =
    match error.problem with
    | Error.Syntax problem -> of_syntax_problem source error.region problem
    | Error.Name problem -> of_name_problem source error.region problem
    | Error.Type problem -> of_type_problem source error.region problem
    | Error.Project problem ->
        of_project_problem source error.region problem
  in
  {
    title = title error.problem;
    region = error.region;
    suggestions = suggestions_of error.problem;
    message;
  }

let width = 80

let bar ~title ~path =
  let taken = 4 + String.length title + 1 + String.length path in
  Doc.cyan
    (Doc.text
       ("-- " ^ title ^ " " ^ String.make (max 1 (width - taken)) '-' ^ " " ^ path))

let to_string ~colours report =
  Doc.to_string ~colours
    (Doc.above
       [
         bar ~title:report.title ~path:report.region.file;
         Doc.blank;
         report.message;
         Doc.blank;
       ])
