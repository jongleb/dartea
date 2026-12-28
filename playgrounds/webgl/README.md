# WebGL on dartea

The rotating triangle from the elm-explorations/webgl examples, compiled by dartea. Only the module name is changed, from `Triangle` to `Main`.

```sh
dune build
cd playgrounds/webgl
../../_build/default/bin/main.exe make Main.elm --output build/index.html
open build/index.html
```

The `[glsl| … |]` blocks become plain objects with the shader source and the names of its attributes and uniforms, exactly as Elm emits them. `WebGL`, `WebGL.Settings.*`, `WebGL.Texture` and `Math.*` come with dartea.
