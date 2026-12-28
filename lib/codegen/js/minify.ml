type token =
  | Word of { text : string; keyword : Vocabulary.Keyword.t option }
  | Number of string
  | Quoted of string
  | Regex of string
  | Punct of Vocabulary.Punct.t
  | Template_whole of string
  | Template_head of string
  | Template_middle of string
  | Template_tail of string
  | Kept of string

type gap = Joined | Broken

exception Unsupported

type scope = {
  parent : scope option;
  holds : (string, binding) Hashtbl.t;
  mutable inner : scope list;
  mutable reaching : binding list;
  mutable outside : string list;
}

and binding = { original : string; home : scope; mutable uses : int; mutable given : string }

type shape = Bare | Shorthand

type role =
  | Plain
  | Declared of binding * shape
  | Used of scope * string * shape
  | Resolved of binding * shape

type kind = Script | Module

let minified kind source =
  let word text = Word { text; keyword = Vocabulary.Keyword.of_string text } in
  let tokens source =
    let word_start letter =
      (letter >= 'a' && letter <= 'z')
      || (letter >= 'A' && letter <= 'Z')
      || Char.equal letter '_' || Char.equal letter '$' || Char.code letter >= 128
    in
    let word_part letter = word_start letter || (letter >= '0' && letter <= '9') in
    let length = String.length source in
    let found = ref [] in
    let gap = ref Joined in
    let braces = ref 0 in
    let resumes = ref [] in
    let add token =
      found := (token, !gap) :: !found;
      gap := Joined
    in
    let at index = if index < length then source.[index] else '\000' in
    let regex_allowed () =
      match !found with
      | [] -> true
      | (Punct (Close_paren | Close_bracket | Close_brace | Increment | Decrement), _) :: _ -> false
      | (Punct _, _) :: _ -> true
      | ( Word
            {
              keyword =
                Some
                  ( Return | Typeof | Instanceof | In | Of | New | Delete | Void | Throw | Case | Do | Else
                  | Yield | Await );
              _;
            },
          _ )
        :: _ ->
          true
      | (Word _, _) :: _ -> false
      | (Kept _, _) :: rest -> begin
          match rest with [] -> true | (Punct _, _) :: _ -> true | _ -> false
        end
      | ( ( Number _ | Quoted _ | Regex _ | Template_whole _ | Template_head _ | Template_middle _
          | Template_tail _ ),
          _ )
        :: _ ->
          false
    in
    let rec template index =
      match at index with
      | '\\' -> template (index + 2)
      | '`' -> (index + 1, `Closed)
      | '$' when Char.equal (at (index + 1)) '{' -> (index + 2, `Opened)
      | '\000' when index >= length -> raise Unsupported
      | _ -> template (index + 1)
    in
    let rec skip_string quote index =
      match at index with
      | '\\' -> skip_string quote (index + 2)
      | letter when Char.equal letter quote -> index + 1
      | '\000' when index >= length -> raise Unsupported
      | _ -> skip_string quote (index + 1)
    in
    let rec skip_regex index ~in_class =
      match at index with
      | '\\' -> skip_regex (index + 2) ~in_class
      | '[' -> skip_regex (index + 1) ~in_class:`Inside
      | ']' -> skip_regex (index + 1) ~in_class:`Outside
      | '/' when (match in_class with `Outside -> true | `Inside -> false) ->
          let rec flags index = if word_part (at index) then flags (index + 1) else index in
          flags (index + 1)
      | '\n' | '\000' -> raise Unsupported
      | _ -> skip_regex (index + 1) ~in_class
    in
    let rec number index =
      let letter = at index in
      if word_part letter || Char.equal letter '.' then
        if
          (Char.equal letter 'e' || Char.equal letter 'E')
          && (Char.equal (at (index + 1)) '+' || Char.equal (at (index + 1)) '-')
        then number (index + 2)
        else number (index + 1)
      else index
    in
    let rec step index =
      if index < length then
        let letter = source.[index] in
        match letter with
        | '\n' | '\r' ->
            gap := Broken;
            step (index + 1)
        | ' ' | '\t' | '\012' | '\011' -> step (index + 1)
        | '/' when Char.equal (at (index + 1)) '/' ->
            let ending = Option.value ~default:length (String.index_from_opt source index '\n') in
            step ending
        | '/' when Char.equal (at (index + 1)) '*' ->
            let rec close index =
              if index + 1 >= length then raise Unsupported
              else if Char.equal source.[index] '*' && Char.equal source.[index + 1] '/' then index + 2
              else close (index + 1)
            in
            let ending = close (index + 2) in
            let text = String.sub source index (ending - index) in
            if Char.equal (at (index + 2)) '!' then add (Kept text)
            else if String.contains text '\n' then gap := Broken;
            step ending
        | '/' when regex_allowed () ->
            let ending = skip_regex (index + 1) ~in_class:`Outside in
            add (Regex (String.sub source index (ending - index)));
            step ending
        | '"' | '\'' ->
            let ending = skip_string letter (index + 1) in
            add (Quoted (String.sub source index (ending - index)));
            step ending
        | '`' ->
            let ending, closing = template (index + 1) in
            let text = String.sub source index (ending - index) in
            begin
              match closing with
              | `Closed -> add (Template_whole text)
              | `Opened ->
                  resumes := !braces :: !resumes;
                  add (Template_head text)
            end;
            step ending
        | '}' when (match !resumes with depth :: _ -> depth = !braces | [] -> false) ->
            let ending, closing = template (index + 1) in
            let text = String.sub source index (ending - index) in
            begin
              match closing with
              | `Closed ->
                  resumes := List.tl !resumes;
                  add (Template_tail text)
              | `Opened -> add (Template_middle text)
            end;
            step ending
        | _ when word_start letter ->
            let rec ending index = if word_part (at index) then ending (index + 1) else index in
            let stop = ending index in
            add (word (String.sub source index (stop - index)));
            step stop
        | _ when (letter >= '0' && letter <= '9') || (Char.equal letter '.' && at (index + 1) >= '0' && at (index + 1) <= '9') ->
            let stop = number index in
            add (Number (String.sub source index (stop - index)));
            step stop
        | _ -> begin
            match
              List.find_opt
                (fun punct ->
                  let written = Vocabulary.Punct.to_string punct in
                  let size = String.length written in
                  index + size <= length && String.equal (String.sub source index size) written
                  && not
                       (Vocabulary.Punct.equal punct Optional_dot
                       && at (index + 2) >= '0' && at (index + 2) <= '9'))
                Vocabulary.Punct.all
            with
            | Some punct ->
                begin
                  match punct with
                  | Open_brace -> incr braces
                  | Close_brace -> decr braces
                  | _ -> ()
                end;
                add (Punct punct);
                step (index + String.length (Vocabulary.Punct.to_string punct))
            | None -> raise Unsupported
          end
    in
    step 0;
    Array.of_list (List.rev !found)
  in
  let resolve tokens =
    let scope_in parent =
      let made = { parent; holds = Hashtbl.create 8; inner = []; reaching = []; outside = [] } in
      Option.iter (fun parent -> parent.inner <- made :: parent.inner) parent;
      made
    in
    let count = Array.length tokens in
    let roles = Array.make count Plain in
    let partner = Array.make count (-1) in
    let rec pair index open_ =
      if index < count then
        match fst tokens.(index) with
        | Punct (Open_paren | Open_bracket | Open_brace) -> pair (index + 1) (index :: open_)
        | Punct (Close_paren | Close_bracket | Close_brace) -> begin
            match open_ with
            | top :: rest ->
                partner.(top) <- index;
                pair (index + 1) rest
            | [] -> raise Unsupported
          end
        | _ -> pair (index + 1) open_
    in
    pair 0 [];
    let declared = ref [] in
    let edits = ref [] in
    let unbound = ref [] in
    let position = ref 0 in
    let current () = if !position < count then Some (fst tokens.(!position)) else None in
    let ahead offset =
      if !position + offset < count then Some (fst tokens.(!position + offset)) else None
    in
    let broken () = !position < count && match snd tokens.(!position) with Broken -> true | Joined -> false in
    let advance () = incr position in
    let fail () = raise Unsupported in
    let expect punct =
      match current () with
      | Some (Punct found) when Vocabulary.Punct.equal found punct -> advance ()
      | _ -> fail ()
    in
    let is punct = match current () with Some (Punct found) -> Vocabulary.Punct.equal found punct | _ -> false in
    let is_word wanted =
      match current () with
      | Some (Word { keyword; _ }) -> Option.equal Vocabulary.Keyword.equal keyword (Some wanted)
      | _ -> false
    in
    let optional punct = if is punct then advance () in
    let terminate () =
      if is Semicolon then begin
        begin
          match ahead 1 with
          | Some (Punct Close_brace) -> edits := (!position, `Dropped) :: !edits
          | _ -> ()
        end;
        advance ()
      end
    in
    let spell ~into at pieces =
      match current () with
      | Some (Punct (Dot | Optional_dot | Open_bracket | Open_paren | Power) | Template_whole _ | Template_head _) -> ()
      | _ -> into := (at, `Spelled pieces) :: !into
    in
    let declare scope ~shape name =
      let binding =
        match Hashtbl.find_opt scope.holds name with
        | Some binding -> binding
        | None ->
            let binding = { original = name; home = scope; uses = 0; given = name } in
            Hashtbl.replace scope.holds name binding;
            binding
      in
      binding.uses <- binding.uses + 1;
      roles.(!position) <- Declared (binding, shape);
      advance ()
    in
    let use scope ~shape name =
      roles.(!position) <- Used (scope, name, shape);
      advance ()
    in
    let literal keyword =
      match (keyword : Vocabulary.Keyword.t) with
      | True | False | Null | This | Super -> Some keyword
      | _ -> None
    in
    let rec statement scope ~body =
      match current () with
      | None -> fail ()
      | Some (Punct Open_brace) ->
          advance ();
          statements (scope_in (Some scope)) ~body;
          expect Close_brace
      | Some (Punct Semicolon | Kept _) -> advance ()
      | Some (Word { keyword = Some ((Const | Let | Var) as keyword); _ }) ->
          let target = match current () with Some (Word { keyword = Some Var; _ }) -> body | _ -> scope in
          let start = !position in
          advance ();
          declarations scope ~target;
          if is Semicolon then begin
            declared := (keyword, start, Some !position) :: !declared;
            terminate ()
          end
          else declared := (keyword, start, None) :: !declared
      | Some (Word { keyword = Some Function; _ }) -> function_declaration scope
      | Some (Word { keyword = Some Async; _ }) when (match ahead 1 with Some (Word { keyword = Some Function; _ }) -> true | _ -> false) ->
          advance ();
          function_declaration scope
      | Some (Word { keyword = Some Export; _ }) when (match ahead 1 with Some (Word { keyword = Some Default; _ }) -> true | _ -> false) ->
          advance ();
          advance ();
          expression scope;
          terminate ()
      | Some (Word { keyword = Some (Class | With | Import | Export); _ }) -> fail ()
      | Some (Word { keyword = Some If; _ }) ->
          advance ();
          expect Open_paren;
          expression scope;
          expect Close_paren;
          statement scope ~body;
          if is_word Else then begin
            advance ();
            statement scope ~body
          end
      | Some (Word { keyword = Some For; _ }) ->
          advance ();
          if is_word Await then advance ();
          expect Open_paren;
          let looped = scope_in (Some scope) in
          begin
            match current () with
            | Some (Word { keyword = Some (Const | Let | Var); _ }) ->
                let target = match current () with Some (Word { keyword = Some Var; _ }) -> body | _ -> looped in
                advance ();
                declarations looped ~target
            | Some (Punct Semicolon) -> ()
            | _ -> expression looped
          end;
          if is_word Of || is_word In then begin
            advance ();
            expression looped
          end
          else begin
            expect Semicolon;
            if not (is Semicolon) then expression looped;
            expect Semicolon;
            if not (is Close_paren) then expression looped
          end;
          expect Close_paren;
          statement looped ~body
      | Some (Word { keyword = Some While; _ }) ->
          advance ();
          expect Open_paren;
          expression scope;
          expect Close_paren;
          statement scope ~body
      | Some (Word { keyword = Some Do; _ }) ->
          advance ();
          statement scope ~body;
          if not (is_word While) then fail ();
          advance ();
          expect Open_paren;
          expression scope;
          expect Close_paren;
          terminate ()
      | Some (Word { keyword = Some (Return | Throw | Yield); _ }) ->
          advance ();
          if not (is Semicolon || is Close_brace || broken () || Option.is_none (current ())) then expression scope;
          terminate ()
      | Some (Word { keyword = Some (Break | Continue); _ }) ->
          advance ();
          begin
            match current () with
            | Some (Word _) when not (broken ()) -> advance ()
            | _ -> ()
          end;
          terminate ()
      | Some (Word { keyword = Some Try; _ }) ->
          advance ();
          statement scope ~body;
          if is_word Catch then begin
            advance ();
            let caught = scope_in (Some scope) in
            if is Open_paren then begin
              advance ();
              pattern caught ~target:caught;
              expect Close_paren
            end;
            expect Open_brace;
            statements caught ~body;
            expect Close_brace
          end;
          if is_word Finally then begin
            advance ();
            statement scope ~body
          end
      | Some (Word { keyword = Some Switch; _ }) ->
          advance ();
          expect Open_paren;
          expression scope;
          expect Close_paren;
          expect Open_brace;
          let cases = scope_in (Some scope) in
          let rec clauses () =
            match current () with
            | Some (Punct Close_brace) -> advance ()
            | Some (Word { keyword = Some Case; _ }) ->
                advance ();
                expression cases;
                expect Colon;
                clauses ()
            | Some (Word { keyword = Some Default; _ }) ->
                advance ();
                expect Colon;
                clauses ()
            | Some _ ->
                statement cases ~body;
                clauses ()
            | None -> fail ()
          in
          clauses ()
      | Some (Word { keyword; _ })
        when (match ahead 1 with Some (Punct Colon) -> true | _ -> false)
             && Option.is_none (Option.bind keyword literal) ->
          advance ();
          advance ();
          statement scope ~body
      | Some _ ->
          expression scope;
          terminate ()
    and statements scope ~body =
      while not (is Close_brace || Option.is_none (current ())) do
        statement scope ~body
      done
    and declarations scope ~target =
      pattern scope ~target;
      if is Assign then begin
        advance ();
        assignment scope
      end;
      if is Comma then begin
        advance ();
        declarations scope ~target
      end
    and function_declaration scope =
      advance ();
      optional Times;
      begin
        match current () with Some (Word { text = name; _ }) -> declare scope ~shape:Bare name | _ -> fail ()
      end;
      function_rest scope ~named:None
    and function_rest scope ~named =
      let inside = scope_in (Some scope) in
      Option.iter (declare inside ~shape:Bare) named;
      expect Open_paren;
      parameters inside;
      expect Open_brace;
      statements inside ~body:inside;
      expect Close_brace
    and parameters inside =
      let rec each () =
        if is Close_paren then advance ()
        else begin
          if is Ellipsis then advance ();
          pattern inside ~target:inside;
          if is Assign then begin
            advance ();
            assignment inside
          end;
          optional Comma;
          each ()
        end
      in
      each ()
    and pattern scope ~target =
      match current () with
      | Some (Word { text = name; _ }) -> declare target ~shape:Bare name
      | Some (Punct Open_bracket) ->
          advance ();
          let rec each () =
            match current () with
            | Some (Punct Close_bracket) -> advance ()
            | Some (Punct Comma) ->
                advance ();
                each ()
            | _ ->
                if is Ellipsis then advance ();
                pattern scope ~target;
                if is Assign then begin
                  advance ();
                  assignment scope
                end;
                optional Comma;
                each ()
          in
          each ()
      | Some (Punct Open_brace) ->
          advance ();
          let rec each () =
            match (current (), ahead 1) with
            | Some (Punct Close_brace), _ -> advance ()
            | Some (Punct Ellipsis), _ ->
                advance ();
                pattern scope ~target;
                optional Comma;
                each ()
            | Some (Punct Open_bracket), _ ->
                advance ();
                expression scope;
                expect Close_bracket;
                expect Colon;
                element ()
            | Some (Word _ | Quoted _ | Number _), Some (Punct Colon) ->
                advance ();
                advance ();
                element ()
            | Some (Word { text = name; _ }), _ ->
                declare target ~shape:Shorthand name;
                if is Assign then begin
                  advance ();
                  assignment scope
                end;
                optional Comma;
                each ()
            | _ -> fail ()
          and element () =
            pattern scope ~target;
            if is Assign then begin
              advance ();
              assignment scope
            end;
            optional Comma;
            each ()
          in
          each ()
      | _ -> fail ()
    and expression scope =
      assignment scope;
      if is Comma then begin
        advance ();
        expression scope
      end
    and arrow scope =
      let inside = scope_in (Some scope) in
      begin
        match current () with
        | Some (Word { text = name; _ }) -> declare inside ~shape:Bare name
        | Some (Punct Open_paren) ->
            advance ();
            parameters inside
        | _ -> fail ()
      end;
      expect Arrow;
      if is Open_brace then begin
        advance ();
        statements inside ~body:inside;
        expect Close_brace
      end
      else assignment inside
    and assignment scope =
      let arrow_after index =
        match (if index + 1 < count then Some (fst tokens.(index + 1)) else None) with
        | Some (Punct Arrow) -> true
        | _ -> false
      in
      match current () with
      | Some (Word { keyword = Some Async; _ })
        when (match ahead 1 with
             | Some (Word _) -> arrow_after (!position + 1)
             | Some (Punct Open_paren) -> arrow_after partner.(!position + 1)
             | _ -> false) ->
          advance ();
          arrow scope
      | Some (Word { keyword; _ }) when arrow_after !position && Option.is_none (Option.bind keyword literal) ->
          arrow scope
      | Some (Punct Open_paren) when arrow_after partner.(!position) -> arrow scope
      | _ -> operations scope
    and operations scope =
      unary scope;
      match current () with
      | Some (Punct Question) ->
          advance ();
          assignment scope;
          expect Colon;
          assignment scope
      | Some
          (Punct
             ( Assign | Assign_plus | Assign_minus | Assign_times | Assign_divide | Assign_modulo | Assign_power
             | Assign_shift_left | Assign_shift_right | Assign_shift_right_zf | Assign_bit_and | Assign_bit_or
             | Assign_bit_xor | Assign_and | Assign_or | Assign_nullish )) ->
          advance ();
          assignment scope
      | Some
          (Punct
             ( Plus | Minus | Times | Slash | Percent | Power | Equal | Not_equal | Strict_equal | Strict_not_equal
             | Less | Greater | Less_or_equal | Greater_or_equal | And | Or | Nullish | Bit_and | Bit_or | Bit_xor
             | Shift_left | Shift_right | Shift_right_zf )) ->
          advance ();
          operations scope
      | Some (Word { keyword = Some (In | Instanceof); _ }) ->
          advance ();
          operations scope
      | _ -> ()
    and unary scope =
      match current () with
      | Some (Punct (Bang | Tilde | Plus | Minus | Increment | Decrement)) | Some (Word { keyword = Some (Typeof | Void | Delete | Await | New); _ }) ->
          advance ();
          unary scope
      | Some (Word { keyword = Some Yield; _ }) ->
          advance ();
          if not (is Semicolon || is Close_paren || is Close_bracket || is Close_brace || is Comma || broken ()) then unary scope
      | _ ->
          primary scope;
          postfix scope
    and template scope =
      let rec rest () =
        expression scope;
        match current () with
        | Some (Template_middle _) ->
            advance ();
            rest ()
        | Some (Template_tail _) -> advance ()
        | _ -> fail ()
      in
      advance ();
      rest ()
    and primary scope =
      match current () with
      | Some (Word { keyword = Some Function; _ }) ->
          advance ();
          optional Times;
          let named = match current () with Some (Word { text = name; _ }) -> Some name | _ -> None in
          function_rest scope ~named
      | Some (Word { keyword = Some Async; _ }) when (match ahead 1 with Some (Word { keyword = Some Function; _ }) -> true | _ -> false) ->
          advance ();
          primary scope
      | Some (Word { keyword = Some Class; _ }) -> fail ()
      | Some (Word { keyword = Some (Null | This | Super); _ }) -> advance ()
      | Some (Word { keyword = Some ((True | False) as truth); _ }) ->
          let at = !position in
          advance ();
          let negated = if Vocabulary.Keyword.equal truth True then 0 else 1 in
          spell ~into:edits at [ Punct Bang; Number (string_of_int negated) ]
      | Some (Word { keyword = Some Eval; _ }) -> fail ()
      | Some (Word { text = name; _ }) ->
          let at = !position in
          use scope ~shape:Bare name;
          if Option.equal Vocabulary.Global.equal (Vocabulary.Global.of_string name) (Some Undefined) then
            spell ~into:unbound at [ word (Vocabulary.Keyword.to_string Void); Number "0" ]
      | Some (Number _ | Quoted _ | Regex _ | Template_whole _) -> advance ()
      | Some (Template_head _) -> template scope
      | Some (Punct Open_paren) ->
          advance ();
          expression scope;
          expect Close_paren
      | Some (Punct Open_bracket) ->
          advance ();
          let rec each () =
            match current () with
            | Some (Punct Close_bracket) -> advance ()
            | Some (Punct Comma) ->
                advance ();
                each ()
            | _ ->
                if is Ellipsis then advance ();
                assignment scope;
                optional Comma;
                each ()
          in
          each ()
      | Some (Punct Open_brace) ->
          advance ();
          object_literal scope
      | _ -> fail ()
    and object_literal scope =
      let key_follows offset =
        match ahead offset with
        | Some (Word _ | Quoted _ | Number _ | Punct Open_bracket) -> true
        | _ -> false
      in
      let method_rest () =
        let inside = scope_in (Some scope) in
        expect Open_paren;
        parameters inside;
        expect Open_brace;
        statements inside ~body:inside;
        expect Close_brace
      in
      let rec member () =
        match (current (), ahead 1) with
        | Some (Punct Close_brace), _ -> advance ()
        | Some (Punct Comma), _ ->
            advance ();
            member ()
        | Some (Punct Ellipsis), _ ->
            advance ();
            assignment scope;
            member ()
        | Some (Word { keyword = Some (Get | Set | Async); _ }), _ when key_follows 1 ->
            advance ();
            optional Times;
            key ()
        | Some (Punct Times), _ ->
            advance ();
            key ()
        | _ -> key ()
      and key () =
        match (current (), ahead 1) with
        | Some (Punct Open_bracket), _ ->
            advance ();
            assignment scope;
            expect Close_bracket;
            value ()
        | Some (Word { text = name; _ }), Some (Punct (Comma | Close_brace)) ->
            use scope ~shape:Shorthand name;
            member ()
        | Some (Word _ | Quoted _ | Number _), _ ->
            advance ();
            value ()
        | _ -> fail ()
      and value () =
        match current () with
        | Some (Punct Colon) ->
            advance ();
            assignment scope;
            member ()
        | Some (Punct Open_paren) ->
            method_rest ();
            member ()
        | _ -> fail ()
      in
      member ()
    and postfix scope =
      match current () with
      | Some (Punct (Dot | Optional_dot)) -> begin
          advance ();
          match current () with
          | Some (Word _) ->
              advance ();
              postfix scope
          | Some (Punct (Open_paren | Open_bracket)) -> postfix scope
          | _ -> fail ()
        end
      | Some (Punct Open_bracket) ->
          advance ();
          expression scope;
          expect Close_bracket;
          postfix scope
      | Some (Punct Open_paren) ->
          advance ();
          let rec each () =
            if is Close_paren then advance ()
            else begin
              if is Ellipsis then advance ();
              assignment scope;
              optional Comma;
              each ()
            end
          in
          each ();
          postfix scope
      | Some (Template_whole _) ->
          advance ();
          postfix scope
      | Some (Template_head _) ->
          template scope;
          postfix scope
      | Some (Punct (Increment | Decrement)) when not (broken ()) -> advance ()
      | _ -> ()
    in
    let root = scope_in None in
    statements root ~body:root;
    if Option.is_some (current ()) then fail ();
    Array.iteri
      (fun index role ->
        match role with
        | Used (scope, name, shape) ->
            let rec find (held : scope) =
              match Hashtbl.find_opt held.holds name with
              | Some binding -> Some binding
              | None -> Option.bind held.parent find
            in
            begin
              match find scope with
              | Some binding ->
                  binding.uses <- binding.uses + 1;
                  let rec mark (held : scope) =
                    if held != binding.home then begin
                      held.reaching <- binding :: held.reaching;
                      Option.iter mark held.parent
                    end
                  in
                  mark scope;
                  roles.(index) <- Resolved (binding, shape)
              | None ->
                  let rec mark (held : scope) =
                    held.outside <- name :: held.outside;
                    Option.iter mark held.parent
                  in
                  mark scope
            end
        | Plain | Declared _ | Resolved _ -> ())
      roles;
    let spelled =
      List.filter (fun (at, _) -> match roles.(at) with Used _ -> true | Plain | Declared _ | Resolved _ -> false) !unbound
    in
    let joins =
      List.fold_left
        (fun (joins, later) (keyword, start, semicolon) ->
          let joined =
            match (semicolon, later) with
            | Some semicolon, Some (later_keyword, later_start) ->
                Vocabulary.Keyword.equal keyword later_keyword && semicolon + 1 = later_start
            | Some _, None | None, (Some _ | None) -> false
          in
          ((if joined then Option.to_list semicolon else []) @ joins, Some (keyword, start)))
        ([], None) !declared
      |> fst
    in
    (root, roles, joins, spelled @ !edits)
  in
  let rename root =
    let name_of number =
      let first = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ_$" in
      let rest = first ^ "0123456789" in
      let rec spell number written =
        if number < String.length rest then String.make 1 rest.[number] ^ written
        else
          spell ((number / String.length rest) - 1) (String.make 1 rest.[number mod String.length rest] ^ written)
      in
      if number < String.length first then String.make 1 first.[number]
      else
        let shifted = number - String.length first in
        String.make 1 first.[shifted mod String.length first]
        ^ spell (shifted / String.length first) ""
    in
    let rec assign (scope : scope) =
      let taken = Hashtbl.create 64 in
      List.iter (fun (binding : binding) -> Hashtbl.replace taken binding.given ()) scope.reaching;
      List.iter (fun name -> Hashtbl.replace taken name ()) scope.outside;
      let bindings =
        Hashtbl.to_seq_values scope.holds
        |> List.of_seq
        |> List.sort (fun (one : binding) (other : binding) ->
               match Int.compare other.uses one.uses with
               | 0 -> String.compare one.original other.original
               | order -> order)
      in
      let next = ref 0 in
      List.iter
        (fun (binding : binding) ->
          let rec fresh () =
            let name = name_of !next in
            incr next;
            if
              Hashtbl.mem taken name
              || Option.is_some (Vocabulary.Keyword.of_string name)
              || Option.is_some (Vocabulary.Global.of_string name)
            then fresh ()
            else name
          in
          let name = fresh () in
          binding.given <- name;
          Hashtbl.replace taken name ())
        bindings;
      List.iter assign scope.inner
    in
    assign root
  in
  let print tokens roles joins edits =
    let wordish token =
      match token with
      | Word _ | Number _ | Regex _ -> true
      | Quoted _ | Punct _ | Template_whole _ | Template_head _ | Template_middle _ | Template_tail _ | Kept _ ->
          false
    in
    let ends_statement token =
      match token with
      | Word _ | Number _ | Quoted _ | Regex _ | Template_whole _ | Template_tail _ -> true
      | Punct (Close_paren | Close_bracket | Close_brace | Increment | Decrement) -> true
      | Punct _ | Template_head _ | Template_middle _ | Kept _ -> false
    in
    let starts_statement token =
      match token with
      | Word _ | Number _ | Quoted _ | Regex _ | Template_whole _ | Template_head _ -> true
      | Punct (Open_paren | Open_bracket | Open_brace | Plus | Minus | Increment | Decrement | Bang | Tilde | Slash) -> true
      | Punct _ | Template_middle _ | Template_tail _ | Kept _ -> false
    in
    let text token =
      match token with
      | Punct punct -> Vocabulary.Punct.to_string punct
      | Word { text; _ } | Number text | Quoted text | Regex text | Template_whole text
      | Template_head text | Template_middle text | Template_tail text | Kept text ->
          text
    in
    let glued before after =
      match (before, after) with
      | _ when wordish before && wordish after -> true
      | Number _, Punct (Dot | Optional_dot) -> true
      | Punct (Plus | Increment), Punct (Plus | Increment) | Punct (Minus | Decrement), Punct (Minus | Decrement) -> true
      | Punct Slash, (Punct (Slash | Assign_divide) | Regex _) -> true
      | Punct Less, Punct Bang | Punct Decrement, Punct Greater -> true
      | _ -> false
    in
    let shown = Array.map fst tokens in
    let kept = Array.make (Array.length tokens) `Shown in
    List.iter (fun (at, edit) -> kept.(at) <- edit) edits;
    List.iter
      (fun semicolon ->
        shown.(semicolon) <- Punct Comma;
        kept.(semicolon + 1) <- `Dropped)
      joins;
    let buffer = Buffer.create (Array.length tokens * 4) in
    let last = ref None in
    let place gap token written =
      Option.iter
        (fun before ->
          match gap with
          | Broken when ends_statement before && starts_statement token -> Buffer.add_char buffer '\n'
          | Broken | Joined -> if glued before token then Buffer.add_char buffer ' ')
        !last;
      Buffer.add_string buffer written;
      last := Some token;
      match token with Kept _ -> Buffer.add_char buffer '\n' | _ -> ()
    in
    Array.iteri
      (fun index (_, gap) ->
        match kept.(index) with
        | `Dropped -> ()
        | `Spelled pieces ->
            List.iteri (fun at piece -> place (if at = 0 then gap else Joined) piece (text piece)) pieces
        | `Shown ->
            let token = shown.(index) in
            place gap token
              begin
                match roles.(index) with
                | Declared (binding, Shorthand) | Resolved (binding, Shorthand)
                  when not (String.equal binding.original binding.given) ->
                    binding.original ^ ":" ^ binding.given
                | Declared (binding, (Bare | Shorthand)) | Resolved (binding, (Bare | Shorthand)) ->
                    binding.given
                | Plain | Used _ -> text token
              end)
      tokens;
    Buffer.contents buffer
  in
  let wrapped =
    match kind with Script -> "(() => {\n" ^ source ^ "\n})();\n" | Module -> source
  in
  match tokens wrapped with
  | exception Unsupported -> source
  | tokens ->
      let roles, joins, edits =
        match resolve tokens with
        | root, roles, joins, edits ->
            rename root;
            (roles, joins, edits)
        | exception Unsupported -> (Array.make (Array.length tokens) Plain, [], [])
      in
      print tokens roles joins edits
