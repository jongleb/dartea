open OUnit2

let parsed source =
  match Dartea.Glsl.parse ~file:"shader.glsl" source with
  | Ok shader -> shader
  | Error report -> assert_failure report

let vertex =
  parsed
    {|attribute vec3 position;
attribute vec3 color;
uniform mat4 perspective;
varying vec3 vcolor;
void main () {
  gl_Position = perspective * vec4(position, 1.0);
  vcolor = color;
}|}

let fragment =
  parsed
    {|precision mediump float;
uniform float shade;
varying vec3 vcolor;
void main () {
  gl_FragColor = shade * vec4(vcolor, 1.0);
}|}

let linked () =
  match Dartea.Glsl.link ~vertex ~fragment with
  | Ok program -> program
  | Error mismatches -> assert_failure (String.concat "\n" (List.map Dartea.Glsl.mismatch_text mismatches))

let shown inputs =
  String.concat ", "
    (List.map
       (fun (name, (input : Data.Shader.input)) ->
         name ^ " "
         ^
         match input with
         | Int -> "Int"
         | Float -> "Float"
         | Vec2 -> "Vec2"
         | Vec3 -> "Vec3"
         | Vec4 -> "Vec4"
         | Mat4 -> "Mat4"
         | Texture -> "Texture")
       inputs)

let test_a_problem_reads_like_the_compiler _ =
  match Dartea.Glsl.parse ~file:"shader.glsl" "void main() {\n  x = 1\n}" with
  | Ok _ -> assert_failure "the shader parsed"
  | Error report ->
      assert_equal ~printer:Fun.id
        {|-- SHADER PROBLEM -------------------------------------------------- shader.glsl

I ran into a problem while parsing this GLSL block.

3| }
   ^

I use a 3rd party GLSL parser for now, and I did my best to extract their error
message:

    unexpected "}"|}
        (String.trim report)

let test_the_type_is_the_compiler's _ =
  assert_equal ~printer:Fun.id
    "Shader { a | color : Vec3, position : Vec3 } { b | perspective : Mat4 } { vcolor : Vec3 }"
    (Reporting.Message.of_type (Typed.Type.of_shader vertex))

let test_linked_shaders_need_both_uniforms _ =
  let program = linked () in
  assert_equal ~printer:Fun.id
    "color Vec3, position Vec3 | perspective Mat4, shade Float"
    (shown (Dartea.Glsl.attributes program) ^ " | " ^ shown (Dartea.Glsl.uniforms program))

let test_shaders_that_disagree_do_not_link _ =
  let other =
    parsed
      {|precision mediump float;
attribute vec2 corner;
uniform vec3 perspective;
varying vec4 vcolor;
varying float depth;
void main () { gl_FragColor = vcolor; }|}
  in
  match Dartea.Glsl.link ~vertex ~fragment:other with
  | Ok _ -> assert_failure "the shaders linked"
  | Error mismatches ->
      assert_equal ~printer:(String.concat "\n")
        [
          "The fragment shader declares the attributes corner, but only the vertex shader can read attributes.";
          "The fragment shader declares the varying depth, but the vertex shader does not. Both shaders must declare the same varyings.";
          "The varying vcolor is a vec3 in the vertex shader but a vec4 in the fragment shader.";
          "The uniform perspective is a mat4 in the vertex shader but a vec3 in the fragment shader.";
        ]
        (List.map Dartea.Glsl.mismatch_text mismatches)

let test_an_entity_needs_its_mesh_and_uniforms _ =
  let program = linked () in
  (match
     Dartea.Glsl.entity program
       ~attributes:[ ("position", Vec3); ("color", Vec4); ("normal", Vec3) ]
       ~uniforms:[ ("perspective", Mat4) ]
   with
  | Ok _ -> assert_failure "the entity fitted"
  | Error gaps ->
      assert_equal ~printer:(String.concat "\n")
        [
          "The shaders read the attribute color as a vec3, but the mesh gives it as a vec4.";
          "The shaders read the uniform shade as a float, but the uniforms have no shade.";
        ]
        (List.map Dartea.Glsl.gap_text gaps));
  match
    Dartea.Glsl.entity program
      ~attributes:[ ("position", Vec3); ("color", Vec3) ]
      ~uniforms:[ ("perspective", Mat4); ("shade", Float); ("unused", Int) ]
  with
  | Ok entity ->
      assert_equal ~printer:Fun.id (Data.Shader.source fragment) (snd (Dartea.Glsl.sources entity))
  | Error gaps -> assert_failure (String.concat "\n" (List.map Dartea.Glsl.gap_text gaps))

let suite =
  [
    "a_problem_reads_like_the_compiler" >:: test_a_problem_reads_like_the_compiler;
    "the_type_is_the_compiler's" >:: test_the_type_is_the_compiler's;
    "linked_shaders_need_both_uniforms" >:: test_linked_shaders_need_both_uniforms;
    "shaders_that_disagree_do_not_link" >:: test_shaders_that_disagree_do_not_link;
    "an_entity_needs_its_mesh_and_uniforms" >:: test_an_entity_needs_its_mesh_and_uniforms;
  ]
