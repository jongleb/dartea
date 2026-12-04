open OUnit2

type expected =
  | Accepts of { attributes : string list; uniforms : string list }
  | Refuses of Parse.Glsl.problem

let answers_of_elm =
  [
    ("void main() {}", Accepts { attributes = [  ]; uniforms = [  ] });
    ("", Refuses { row = 1; column = 1; lines = [ "unexpected end of input" ] });
    ("#version 100\nvoid main() {}", Refuses { row = 1; column = 1; lines = [ "unexpected \"#\"" ] });
    ("attribute vec3 position; void main() { gl_Position = vec4(position, 1.0); }", Accepts { attributes = [ "position" ]; uniforms = [  ] });
    ("precision mediump float; uniform sampler2D tex; varying vec2 uv; void main() { gl_FragColor = texture2D(tex, uv); }", Accepts { attributes = [  ]; uniforms = [ "tex" ] });
    ("void main() { x = 1 }", Refuses { row = 1; column = 21; lines = [ "unexpected \"}\"" ] });
    ("\nvoid main() {\n  x = 1\n}", Refuses { row = 4; column = 1; lines = [ "unexpected \"}\"" ] });
    ("float a = 08.5;", Refuses { row = 1; column = 13; lines = [ "unexpected \".\""; "Invalid octal number" ] });
    ("float a = 0e5;", Refuses { row = 1; column = 14; lines = [ "unexpected \";\""; "Invalid octal number" ] });
    ("float a = 017.5;", Refuses { row = 1; column = 15; lines = [ "unexpected \"5\"" ] });
    ("float a = 0x1F;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("float a = 1e5;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("float a = .5e-3f;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("float a = 1.;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("int a = 10u;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { for (T i = 0; i < 1; i++) {} }", Refuses { row = 1; column = 22; lines = [ "unexpected \"i\"" ] });
    ("void main() { for (int i = 0; i < 1; i++) {} }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { while (bool b = true) {} }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { while (T b = x) {} }", Refuses { row = 1; column = 24; lines = [ "unexpected \"b\"" ] });
    ("invariant x;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("invariant x, y;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("invariant varying vec3 v;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("invariant gl_Position;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("float a__b;", Refuses { row = 1; column = 11; lines = [ "unexpected \";\""; "a__b is reserved (two consecutive underscores)" ] });
    ("float x = a ^^ b;", Refuses { row = 1; column = 14; lines = [ "unexpected \"^\"" ] });
    ("float class;", Refuses { row = 1; column = 12; lines = [ "unexpected \";\""; "class is reserved" ] });
    ("float in;", Refuses { row = 1; column = 9; lines = [ "unexpected \";\""; "in is a keyword" ] });
    ("void main() { float x = a ? b : c = d; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { a = b += c, d; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { T x; T y = 1, z; T[3] w; T[] q; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { a[2] = 1; a[i].x = 2; a[i][j] = 3; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { T[a = 1] x; }", Refuses { row = 1; column = 24; lines = [ "unexpected \"x\"" ] });
    ("void main() { T[a, b] x; }", Refuses { row = 1; column = 23; lines = [ "unexpected \"x\"" ] });
    ("void main() { vec3 v = vec3(1.0); float f[3]; float[3] g = float[3](1.0, 2.0, 3.0); }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { T[3](1); }", Refuses { row = 1; column = 19; lines = [ "unexpected \"(\"" ] });
    ("void main() { highp vec3 v = highp vec3(1.0); }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { if (a) b = 1; else if (c) d = 2; else { e = 3; } }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { switch (x) { case 1: y = 2; break; default: y = 3; } }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { do { x++; } while (x < 10); }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { discard; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("float f(float x) { return x * 2.0; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("float f(float x);", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void f(in vec3 a, out vec3 b, inout float c, const int d) {}", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void f(void) {}", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { f(void); }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("struct Light { vec3 pos; float power; }; uniform Light light;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("uniform struct L { vec3 p; } light;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("layout(location = 0) in vec3 position;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("uniform Block { mat4 m; } block;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("flat varying vec3 v;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("centroid varying vec2 uv;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("uniform vec3 a, b;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("uniform vec3 lights[4];", Accepts { attributes = [  ]; uniforms = [ "lights" ] });
    ("uniform bool flag;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { x = a.length(); y = v.xyz; z = (a + b).x; w = a++ + ++b; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { x = -a + !b + ~c; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { return; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("/* unterminated", Refuses { row = 1; column = 16; lines = [ "unexpected end of input" ] });
    ("void main() { } /* trailing", Refuses { row = 1; column = 28; lines = [ "unexpected end of input" ] });
    ("void main() {} // line comment", Accepts { attributes = [  ]; uniforms = [  ] });
    ("float x = 1; @", Refuses { row = 1; column = 14; lines = [ "unexpected '@'" ] });
    ("void main() { x = y; ", Refuses { row = 1; column = 22; lines = [ "unexpected end of input" ] });
    ("uniform;", Accepts { attributes = [  ]; uniforms = [  ] });
    ("uniform float t", Refuses { row = 1; column = 14; lines = [ "unexpected \" \""; "float is a keyword" ] });
    ("void main() { int x = 1 << 2 >> 1; bool b = x <= 2 && x >= 1 || x != 3; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { x <<= 1; x >>= 2; x &= 3; x |= 4; x ^= 5; x %= 6; }", Refuses { row = 1; column = 18; lines = [ "unexpected \"<\"" ] });
    ("void main() { case 1: }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("vec3 f(vec3 a[2]) { return a[0]; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { int x = 01; int y = 0; }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { float x = 00.5; }", Refuses { row = 1; column = 28; lines = [ "unexpected \"5\"" ] });
    ("\tvoid main() { x = 1 }", Refuses { row = 1; column = 29; lines = [ "unexpected \"}\"" ] });
    ("uniform vec3 x = ;", Refuses { row = 1; column = 13; lines = [ "unexpected \" \""; "vec3 is a keyword" ] });
    ("uniform T x = ;", Refuses { row = 1; column = 11; lines = [ "unexpected \"x\"" ] });
    ("varying vec2 uv", Refuses { row = 1; column = 13; lines = [ "unexpected \" \""; "vec2 is a keyword" ] });
    ("float x = ;", Refuses { row = 1; column = 11; lines = [ "unexpected \";\"" ] });
    ("void main() { const float x = ; }", Refuses { row = 1; column = 26; lines = [ "unexpected \" \""; "float is a keyword" ] });
    ("void main() { x <<= 1; }", Refuses { row = 1; column = 18; lines = [ "unexpected \"<\"" ] });
    ("void main() { x >>= 1; }", Refuses { row = 1; column = 18; lines = [ "unexpected \">\"" ] });
    ("void main() {} @", Refuses { row = 1; column = 16; lines = [ "unexpected '@'" ] });
    ("void main() { @ }", Refuses { row = 1; column = 15; lines = [ "unexpected \"@\"" ] });
    ("float x = 1;;", Refuses { row = 1; column = 13; lines = [ "unexpected ';'" ] });
    ("layout(location = 0) in vec3 p = ;", Refuses { row = 1; column = 29; lines = [ "unexpected \" \""; "vec3 is a keyword" ] });
    ("centroid varying vec2 uv = 1", Refuses { row = 1; column = 22; lines = [ "unexpected \" \""; "vec2 is a keyword" ] });
    ("flat in T x", Refuses { row = 1; column = 11; lines = [ "unexpected \"x\"" ] });
    ("uniform highp float x = ;", Refuses { row = 1; column = 14; lines = [ "unexpected \" \""; "highp is a keyword" ] });
    ("uniform B { float x = ; } b;", Refuses { row = 1; column = 21; lines = [ "unexpected \"=\"" ] });
    ("void main() { uniform T x = ; }", Refuses { row = 1; column = 25; lines = [ "unexpected \"x\"" ] });
    ("void main() { x = 1; } float y = ; ", Refuses { row = 1; column = 34; lines = [ "unexpected \";\"" ] });
    ("void main() { float x = \"a\"; }", Refuses { row = 1; column = 25; lines = [ "unexpected \"\\\"\"" ] });
    ("void main() { float x = 'a'; }", Refuses { row = 1; column = 25; lines = [ "unexpected \"'\"" ] });
    ("void main() { float x = 1;\n\tfloat y = ; }", Refuses { row = 2; column = 19; lines = [ "unexpected \";\"" ] });
    ("void main() { while (invariant T x = y) {} }", Accepts { attributes = [  ]; uniforms = [  ] });
    ("void main() { for (; invariant T[2] x = y; ) {} }", Accepts { attributes = [  ]; uniforms = [  ] });
  ]

let test_answer (source, expected) =
  String.escaped source >:: fun _ ->
  let names storage shader = List.map fst (Data.Shader.inputs storage shader) in
  let shown = function
    | Accepts { attributes; uniforms } ->
        Printf.sprintf "accepts %s / %s" (String.concat "," attributes) (String.concat "," uniforms)
    | Refuses { row; column; lines } ->
        Printf.sprintf "refuses at %d:%d with %s" row column (String.concat " | " lines)
  in
  let found =
    Result.fold
      ~ok:(fun shader ->
        Accepts { attributes = names Attribute shader; uniforms = names Uniform shader })
      ~error:(fun problem -> Refuses problem)
      (Parse.Glsl.declarations source)
  in
  assert_equal ~printer:shown expected found

let suite = List.map test_answer answers_of_elm
