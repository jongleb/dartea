type token =
  | Word of string
  | Number of string
  | Quoted of string
  | Regex of string
  | Punct of string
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
  let tokens source =
    let punctuators =
      [
        ">>>="; "..."; "==="; "!=="; "**="; "<<="; ">>="; ">>>"; "&&="; "||="; "??="; "=>"; "==";
        "!="; "<="; ">="; "&&"; "||"; "??"; "?."; "++"; "--"; "+="; "-="; "*="; "/="; "%="; "&=";
        "|="; "^="; "**"; "<<"; ">>"; "{"; "}"; "("; ")"; "["; "]"; ";"; ","; "<"; ">"; "+"; "-";
        "*"; "/"; "%"; "&"; "|"; "^"; "!"; "~"; "?"; ":"; "="; "."; "@"; "#";
      ]
    in
    let before_regex =
      [
        "return"; "typeof"; "instanceof"; "in"; "of"; "new"; "delete"; "void"; "throw"; "case"; "do";
        "else"; "yield"; "await";
      ]
    in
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
      | (Punct (")" | "]" | "}" | "++" | "--"), _) :: _ -> false
      | (Punct _, _) :: _ -> true
      | (Word word, _) :: _ -> List.exists (String.equal word) before_regex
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
            add (Word (String.sub source index (stop - index)));
            step stop
        | _ when (letter >= '0' && letter <= '9') || (Char.equal letter '.' && at (index + 1) >= '0' && at (index + 1) <= '9') ->
            let stop = number index in
            add (Number (String.sub source index (stop - index)));
            step stop
        | _ -> begin
            match
              List.find_opt
                (fun punct ->
                  let size = String.length punct in
                  index + size <= length && String.equal (String.sub source index size) punct
                  && not (String.equal punct "?." && at (index + 2) >= '0' && at (index + 2) <= '9'))
                punctuators
            with
            | Some punct ->
                if String.equal punct "{" then incr braces;
                if String.equal punct "}" then decr braces;
                add (Punct punct);
                step (index + String.length punct)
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
        | Punct ("(" | "[" | "{") -> pair (index + 1) (index :: open_)
        | Punct (")" | "]" | "}") -> begin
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
      | Some (Punct found) when String.equal found punct -> advance ()
      | _ -> fail ()
    in
    let is punct = match current () with Some (Punct found) -> String.equal found punct | _ -> false in
    let is_word word = match current () with Some (Word found) -> String.equal found word | _ -> false in
    let optional punct = if is punct then advance () in
    let terminate () =
      if is ";" then begin
        begin
          match ahead 1 with
          | Some (Punct "}") -> edits := (!position, `Dropped) :: !edits
          | _ -> ()
        end;
        advance ()
      end
    in
    let spell ~into at pieces =
      match current () with
      | Some (Punct ("." | "?." | "[" | "(" | "**") | Template_whole _ | Template_head _) -> ()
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
    let keywords = [ "true"; "false"; "null"; "this"; "super" ] in
    let binary =
      [
        "+"; "-"; "*"; "/"; "%"; "**"; "=="; "!="; "==="; "!=="; "<"; ">"; "<="; ">="; "&&"; "||"; "??";
        "&"; "|"; "^"; "<<"; ">>"; ">>>";
      ]
    in
    let assigning =
      [ "="; "+="; "-="; "*="; "/="; "%="; "**="; "<<="; ">>="; ">>>="; "&="; "|="; "^="; "&&="; "||="; "??=" ]
    in
    let rec statement scope ~body =
      match current () with
      | None -> fail ()
      | Some (Punct "{") ->
          advance ();
          statements (scope_in (Some scope)) ~body;
          expect "}"
      | Some (Punct ";" | Kept _) -> advance ()
      | Some (Word (("const" | "let" | "var") as keyword)) ->
          let target = match current () with Some (Word "var") -> body | _ -> scope in
          let start = !position in
          advance ();
          declarations scope ~target;
          if is ";" then begin
            declared := (keyword, start, Some !position) :: !declared;
            terminate ()
          end
          else declared := (keyword, start, None) :: !declared
      | Some (Word "function") -> function_declaration scope
      | Some (Word "async") when (match ahead 1 with Some (Word "function") -> true | _ -> false) ->
          advance ();
          function_declaration scope
      | Some (Word "export") when (match ahead 1 with Some (Word "default") -> true | _ -> false) ->
          advance ();
          advance ();
          expression scope;
          terminate ()
      | Some (Word ("class" | "with" | "import" | "export")) -> fail ()
      | Some (Word "if") ->
          advance ();
          expect "(";
          expression scope;
          expect ")";
          statement scope ~body;
          if is_word "else" then begin
            advance ();
            statement scope ~body
          end
      | Some (Word "for") ->
          advance ();
          if is_word "await" then advance ();
          expect "(";
          let looped = scope_in (Some scope) in
          begin
            match current () with
            | Some (Word ("const" | "let" | "var")) ->
                let target = match current () with Some (Word "var") -> body | _ -> looped in
                advance ();
                declarations looped ~target
            | Some (Punct ";") -> ()
            | _ -> expression looped
          end;
          if is_word "of" || is_word "in" then begin
            advance ();
            expression looped
          end
          else begin
            expect ";";
            if not (is ";") then expression looped;
            expect ";";
            if not (is ")") then expression looped
          end;
          expect ")";
          statement looped ~body
      | Some (Word "while") ->
          advance ();
          expect "(";
          expression scope;
          expect ")";
          statement scope ~body
      | Some (Word "do") ->
          advance ();
          statement scope ~body;
          if not (is_word "while") then fail ();
          advance ();
          expect "(";
          expression scope;
          expect ")";
          terminate ()
      | Some (Word ("return" | "throw" | "yield")) ->
          advance ();
          if not (is ";" || is "}" || broken () || Option.is_none (current ())) then expression scope;
          terminate ()
      | Some (Word ("break" | "continue")) ->
          advance ();
          begin
            match current () with
            | Some (Word _) when not (broken ()) -> advance ()
            | _ -> ()
          end;
          terminate ()
      | Some (Word "try") ->
          advance ();
          statement scope ~body;
          if is_word "catch" then begin
            advance ();
            let caught = scope_in (Some scope) in
            if is "(" then begin
              advance ();
              pattern caught ~target:caught;
              expect ")"
            end;
            expect "{";
            statements caught ~body;
            expect "}"
          end;
          if is_word "finally" then begin
            advance ();
            statement scope ~body
          end
      | Some (Word "switch") ->
          advance ();
          expect "(";
          expression scope;
          expect ")";
          expect "{";
          let cases = scope_in (Some scope) in
          let rec clauses () =
            match current () with
            | Some (Punct "}") -> advance ()
            | Some (Word "case") ->
                advance ();
                expression cases;
                expect ":";
                clauses ()
            | Some (Word "default") ->
                advance ();
                expect ":";
                clauses ()
            | Some _ ->
                statement cases ~body;
                clauses ()
            | None -> fail ()
          in
          clauses ()
      | Some (Word word)
        when (match ahead 1 with Some (Punct ":") -> true | _ -> false)
             && not (List.exists (String.equal word) keywords) ->
          advance ();
          advance ();
          statement scope ~body
      | Some _ ->
          expression scope;
          terminate ()
    and statements scope ~body =
      while not (is "}" || Option.is_none (current ())) do
        statement scope ~body
      done
    and declarations scope ~target =
      pattern scope ~target;
      if is "=" then begin
        advance ();
        assignment scope
      end;
      if is "," then begin
        advance ();
        declarations scope ~target
      end
    and function_declaration scope =
      advance ();
      optional "*";
      begin
        match current () with Some (Word name) -> declare scope ~shape:Bare name | _ -> fail ()
      end;
      function_rest scope ~named:None
    and function_rest scope ~named =
      let inside = scope_in (Some scope) in
      Option.iter (declare inside ~shape:Bare) named;
      expect "(";
      parameters inside;
      expect "{";
      statements inside ~body:inside;
      expect "}"
    and parameters inside =
      let rec each () =
        if is ")" then advance ()
        else begin
          if is "..." then advance ();
          pattern inside ~target:inside;
          if is "=" then begin
            advance ();
            assignment inside
          end;
          optional ",";
          each ()
        end
      in
      each ()
    and pattern scope ~target =
      match current () with
      | Some (Word name) -> declare target ~shape:Bare name
      | Some (Punct "[") ->
          advance ();
          let rec each () =
            match current () with
            | Some (Punct "]") -> advance ()
            | Some (Punct ",") ->
                advance ();
                each ()
            | _ ->
                if is "..." then advance ();
                pattern scope ~target;
                if is "=" then begin
                  advance ();
                  assignment scope
                end;
                optional ",";
                each ()
          in
          each ()
      | Some (Punct "{") ->
          advance ();
          let rec each () =
            match (current (), ahead 1) with
            | Some (Punct "}"), _ -> advance ()
            | Some (Punct "..."), _ ->
                advance ();
                pattern scope ~target;
                optional ",";
                each ()
            | Some (Punct "["), _ ->
                advance ();
                expression scope;
                expect "]";
                expect ":";
                element ()
            | Some (Word _ | Quoted _ | Number _), Some (Punct ":") ->
                advance ();
                advance ();
                element ()
            | Some (Word name), _ ->
                declare target ~shape:Shorthand name;
                if is "=" then begin
                  advance ();
                  assignment scope
                end;
                optional ",";
                each ()
            | _ -> fail ()
          and element () =
            pattern scope ~target;
            if is "=" then begin
              advance ();
              assignment scope
            end;
            optional ",";
            each ()
          in
          each ()
      | _ -> fail ()
    and expression scope =
      assignment scope;
      if is "," then begin
        advance ();
        expression scope
      end
    and arrow scope =
      let inside = scope_in (Some scope) in
      begin
        match current () with
        | Some (Word name) -> declare inside ~shape:Bare name
        | Some (Punct "(") ->
            advance ();
            parameters inside
        | _ -> fail ()
      end;
      expect "=>";
      if is "{" then begin
        advance ();
        statements inside ~body:inside;
        expect "}"
      end
      else assignment inside
    and assignment scope =
      let arrow_after index =
        match (if index + 1 < count then Some (fst tokens.(index + 1)) else None) with
        | Some (Punct "=>") -> true
        | _ -> false
      in
      match current () with
      | Some (Word "async")
        when (match ahead 1 with
             | Some (Word _) -> arrow_after (!position + 1)
             | Some (Punct "(") -> arrow_after partner.(!position + 1)
             | _ -> false) ->
          advance ();
          arrow scope
      | Some (Word name) when arrow_after !position && not (List.exists (String.equal name) keywords) -> arrow scope
      | Some (Punct "(") when arrow_after partner.(!position) -> arrow scope
      | _ -> operations scope
    and operations scope =
      unary scope;
      match current () with
      | Some (Punct "?") ->
          advance ();
          assignment scope;
          expect ":";
          assignment scope
      | Some (Punct operator) when List.exists (String.equal operator) assigning ->
          advance ();
          assignment scope
      | Some (Punct operator) when List.exists (String.equal operator) binary ->
          advance ();
          operations scope
      | Some (Word ("in" | "instanceof")) ->
          advance ();
          operations scope
      | _ -> ()
    and unary scope =
      match current () with
      | Some (Punct ("!" | "~" | "+" | "-" | "++" | "--")) | Some (Word ("typeof" | "void" | "delete" | "await" | "new")) ->
          advance ();
          unary scope
      | Some (Word "yield") ->
          advance ();
          if not (is ";" || is ")" || is "]" || is "}" || is "," || broken ()) then unary scope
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
      | Some (Word "function") ->
          advance ();
          optional "*";
          let named = match current () with Some (Word name) -> Some name | _ -> None in
          function_rest scope ~named
      | Some (Word "async") when (match ahead 1 with Some (Word "function") -> true | _ -> false) ->
          advance ();
          primary scope
      | Some (Word "class") -> fail ()
      | Some (Word word) when List.exists (String.equal word) keywords -> begin
          let at = !position in
          advance ();
          match word with
          | "true" -> spell ~into:edits at [ Punct "!"; Number "0" ]
          | "false" -> spell ~into:edits at [ Punct "!"; Number "1" ]
          | _ -> ()
        end
      | Some (Word name) ->
          if String.equal name "eval" then fail ();
          let at = !position in
          use scope ~shape:Bare name;
          if String.equal name "undefined" then spell ~into:unbound at [ Word "void"; Number "0" ]
      | Some (Number _ | Quoted _ | Regex _ | Template_whole _) -> advance ()
      | Some (Template_head _) -> template scope
      | Some (Punct "(") ->
          advance ();
          expression scope;
          expect ")"
      | Some (Punct "[") ->
          advance ();
          let rec each () =
            match current () with
            | Some (Punct "]") -> advance ()
            | Some (Punct ",") ->
                advance ();
                each ()
            | _ ->
                if is "..." then advance ();
                assignment scope;
                optional ",";
                each ()
          in
          each ()
      | Some (Punct "{") ->
          advance ();
          object_literal scope
      | _ -> fail ()
    and object_literal scope =
      let key_follows offset =
        match ahead offset with
        | Some (Word _ | Quoted _ | Number _ | Punct "[") -> true
        | _ -> false
      in
      let method_rest () =
        let inside = scope_in (Some scope) in
        expect "(";
        parameters inside;
        expect "{";
        statements inside ~body:inside;
        expect "}"
      in
      let rec member () =
        match (current (), ahead 1) with
        | Some (Punct "}"), _ -> advance ()
        | Some (Punct ","), _ ->
            advance ();
            member ()
        | Some (Punct "..."), _ ->
            advance ();
            assignment scope;
            member ()
        | Some (Word ("get" | "set" | "async")), _ when key_follows 1 ->
            advance ();
            optional "*";
            key ()
        | Some (Punct "*"), _ ->
            advance ();
            key ()
        | _ -> key ()
      and key () =
        match (current (), ahead 1) with
        | Some (Punct "["), _ ->
            advance ();
            assignment scope;
            expect "]";
            value ()
        | Some (Word name), Some (Punct ("," | "}")) ->
            use scope ~shape:Shorthand name;
            member ()
        | Some (Word _ | Quoted _ | Number _), _ ->
            advance ();
            value ()
        | _ -> fail ()
      and value () =
        match current () with
        | Some (Punct ":") ->
            advance ();
            assignment scope;
            member ()
        | Some (Punct "(") ->
            method_rest ();
            member ()
        | _ -> fail ()
      in
      member ()
    and postfix scope =
      match current () with
      | Some (Punct ("." | "?.")) -> begin
          advance ();
          match current () with
          | Some (Word _) ->
              advance ();
              postfix scope
          | Some (Punct ("(" | "[")) -> postfix scope
          | _ -> fail ()
        end
      | Some (Punct "[") ->
          advance ();
          expression scope;
          expect "]";
          postfix scope
      | Some (Punct "(") ->
          advance ();
          let rec each () =
            if is ")" then advance ()
            else begin
              if is "..." then advance ();
              assignment scope;
              optional ",";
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
      | Some (Punct ("++" | "--")) when not (broken ()) -> advance ()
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
                String.equal keyword later_keyword && semicolon + 1 = later_start
            | Some _, None | None, (Some _ | None) -> false
          in
          ((if joined then Option.to_list semicolon else []) @ joins, Some (keyword, start)))
        ([], None) !declared
      |> fst
    in
    (root, roles, joins, spelled @ !edits)
  in
  let rename root =
    let reserved =
      [
        "do"; "if"; "in"; "for"; "let"; "new"; "try"; "var"; "case"; "else"; "enum"; "eval"; "null";
        "this"; "true"; "void"; "with"; "await"; "break"; "catch"; "class"; "const"; "false"; "super";
        "throw"; "while"; "yield"; "delete"; "export"; "import"; "public"; "return"; "static";
        "switch"; "typeof"; "default"; "extends"; "finally"; "package"; "private"; "continue";
        "debugger"; "function"; "arguments"; "interface"; "protected"; "implements"; "instanceof";
        "undefined"; "NaN"; "Infinity"; "async"; "of"; "get"; "set"; "let";
      ]
    in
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
            if Hashtbl.mem taken name || List.exists (String.equal name) reserved then fresh () else name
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
      | Punct (")" | "]" | "}" | "++" | "--") -> true
      | Punct _ | Template_head _ | Template_middle _ | Kept _ -> false
    in
    let starts_statement token =
      match token with
      | Word _ | Number _ | Quoted _ | Regex _ | Template_whole _ | Template_head _ -> true
      | Punct ("(" | "[" | "{" | "+" | "-" | "++" | "--" | "!" | "~" | "/") -> true
      | Punct _ | Template_middle _ | Template_tail _ | Kept _ -> false
    in
    let text token =
      match token with
      | Word text | Number text | Quoted text | Regex text | Punct text | Template_whole text
      | Template_head text | Template_middle text | Template_tail text | Kept text ->
          text
    in
    let glued before after =
      match (before, after) with
      | _ when wordish before && wordish after -> true
      | Number _, Punct ("." | "?.") -> true
      | Punct ("+" | "++"), Punct ("+" | "++") | Punct ("-" | "--"), Punct ("-" | "--") -> true
      | Punct "/", (Punct ("/" | "/=") | Regex _) -> true
      | Punct "<", Punct "!" | Punct "--", Punct ">" -> true
      | _ -> false
    in
    let shown = Array.map fst tokens in
    let kept = Array.make (Array.length tokens) `Shown in
    List.iter (fun (at, edit) -> kept.(at) <- edit) edits;
    List.iter
      (fun semicolon ->
        shown.(semicolon) <- Punct ",";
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
