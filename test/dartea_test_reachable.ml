open OUnit2

let measured folder =
  Reachable.shown folder
    (Reachable.measure
       (Sample.delivered ~delivery:Dartea.Delivery.default
          (Sample.compiled_in ~entry:None
             (Filename.concat Sample.playground_root folder))))

let expected =
  [
    "bench 50/52 declarations, 12928/13244 bytes";
    "browser 4/4 declarations, 216/216 bytes";
    "comparison 91/97 declarations, 8946/10044 bytes";
    "counter 10/10 declarations, 1477/1477 bytes";
    "crossmod 12/12 declarations, 1101/1101 bytes";
    "currying 17/17 declarations, 1222/1222 bytes";
    "elm_code 141/141 declarations, 24611/24611 bytes";
    "fib 6/6 declarations, 843/843 bytes";
    "http 122/127 declarations, 25929/26235 bytes";
    "spa 120/125 declarations, 34675/34981 bytes";
    "todomvc 150/150 declarations, 29323/29323 bytes";
    "webgl 118/118 declarations, 34624/34624 bytes";
  ]

let test_playgrounds _ =
  assert_equal ~printer:(String.concat "\n")
    (List.sort String.compare expected)
    (List.sort String.compare (List.map measured Sample.playgrounds))

let names (blocks : Codegen_js.Shake.block list) =
  List.map (fun (block : Codegen_js.Shake.block) -> block.name) blocks

let counted source =
  List.length
    (List.filter
       (fun line -> String.starts_with ~prefix:"const " line)
       (String.split_on_char '\n' source))

let opening = [ "let "; "var "; "function "; "class " ]

let test_runtimes_survive_a_total_shake _ =
  List.iter
    (fun (module_name, source) ->
      let file = Codegen_js.Shake.parse source in
      List.iter
        (fun line ->
          List.iter
            (fun keyword ->
              assert_bool
                (module_name ^ " has a top-level `" ^ String.trim keyword
               ^ "` the shaker cannot see: " ^ line)
                (not (String.starts_with ~prefix:keyword line)))
            opening)
        (String.split_on_char '\n' source);
      assert_equal ~printer:string_of_int
        ~msg:(module_name ^ " has helpers the split did not find")
        (counted source) (List.length file.blocks);
      assert_equal ~printer:Sample.names
        ~msg:(module_name ^ " lost helpers when everything is a root")
        (names file.blocks)
        (names
           (Codegen_js.Shake.parse
              (Codegen_js.Shake.alive ~roots:(names file.blocks) source))
           .blocks);
      List.iter
        (fun exported ->
          assert_bool
            (module_name ^ " exports " ^ exported ^ ", which is not a helper")
            (List.mem exported (names file.blocks)))
        file.exported)
    Codegen_js.Runtime.files

let helpers source = names (Codegen_js.Shake.parse source).blocks

let test_every_declared_kernel_exists _ =
  let language = helpers (Codegen_js.Runtime.File.source Runtime) in
  List.iter
    (fun helper ->
      assert_bool
        (helper ^ " is declared in Runtime but missing from the runtime file")
        (List.mem helper language))
    Codegen_js.Runtime.exports;
  let ports = List.map Data.Kernel.port_name Data.Kernel.all_of_direction in
  List.iter
    (fun name ->
      let home = Option.get (Codegen_js.Platform_kernel.home name) in
      let spelled = Codegen_js.Platform_kernel.runtime_name name in
      assert_bool
        (spelled ^ " is in the kernel table but missing from its runtime file")
        (List.mem spelled (helpers (Codegen_js.Runtime.File.source home))))
    (ports @ List.map Codegen_js.Platform_kernel.name Codegen_js.Platform_kernel.all)

let suite =
  [
    "playgrounds" >:: test_playgrounds;
    "every_declared_kernel_exists" >:: test_every_declared_kernel_exists;
    "runtimes_survive_a_total_shake" >:: test_runtimes_survive_a_total_shake;
  ]
