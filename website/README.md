# dartea website

The landing page, the playground and the documentation. Built with Astro Starlight and published to GitHub Pages from `main`.

## Build

The site needs the compiler as a JavaScript bundle, so build that first. It takes OCaml 5.4, the dependencies of dartea and `js_of_ocaml`.

```sh
opam switch create dartea-playground ocaml-base-compiler.5.4.0 --no-switch
opam install --switch=dartea-playground .. --deps-only
opam install --switch=dartea-playground js_of_ocaml

npm ci
OPAMSWITCH=dartea-playground npm run compiler
npm run build
npm run preview
```

`npm run compiler` writes to `_build_playground` at the root of the repository, away from the `_build` of a normal `dune build`. Run it again after a change in `lib`. A normal `dune build` skips the bundle and does not need `js_of_ocaml`.

`npm run dev` serves the site while you edit it.

## Layout

- `compiler/`: the OCaml entry point of the bundle.
- `examples/`: the Elm programs and the pages of the playground. TodoMVC and WebGL come from `../playgrounds`.
- `src/playground/`: the editor, the worker with the compiler, the preview and share links.
- `public/playground/frame.html`: the page inside the preview. It runs in a sandbox without access to the site.
- `src/pages/index.astro`: the landing page. Its counter, its JavaScript and its error message are compiled when the site is built.
- `src/content/docs/`: the documentation.
- `src/components/Mug.astro`: the mug on the landing page. Its label holds the live counter.
- `public/brand/`: logo files, shown on the [brand page](https://jongleb.github.io/dartea/brand/).
