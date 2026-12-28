<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="https://raw.githubusercontent.com/jongleb/dartea/main/website/public/brand/dartea-on-dark.svg">
    <img alt="dartea" src="https://raw.githubusercontent.com/jongleb/dartea/main/website/public/brand/dartea-on-light.svg" width="260">
  </picture>
</p>

<p align="center">
  <a href="https://jongleb.github.io/dartea/playground/">Playground</a> ·
  <a href="https://jongleb.github.io/dartea/guides/getting-started/">Documentation</a> ·
  <a href="https://www.npmjs.com/package/@dartea/cli">npm</a>
</p>

# dartea

A compiler for the Elm language, written in OCaml. It takes the Elm you already write and produces small, fast, modern JavaScript.

- **The same Elm.** Same syntax, types, architecture and friendly error messages.
- **Modern output.** ES modules, `const`, arrow functions, `async` and `fetch`. Code your program never reaches is left out.
- **No virtual DOM diff.** The compiler sees the shape of every `view`, so an update writes only the values that changed.

## Quick start

```sh
npm install --save-dev @dartea/cli
npx dartea init
npx dartea make src/Main.elm --output index.html
```

Open `index.html` in a browser. Binaries are published for macOS and for Linux with glibc, on x64 and arm64.

`--output` decides what you get:

| Output | Result |
| --- | --- |
| `index.html` | A page with the script inside |
| `app.js` | A script, started with `Dartea.Main.init` |
| a folder | One `.mjs` file per Elm module |

Add `--minify` to a page or a script for production. All commands are in the [reference](https://jongleb.github.io/dartea/reference/cli/).

## An existing Elm project

dartea reads `elm.json`. Run `npx dartea install`, then `npx dartea make`. Packages written in plain Elm work as they are.

Not there yet: `Process`, time zones in `elm/time`, `Bytes` and `File` bodies in `elm/http`, and `elm-explorations/markdown`. [Coming from Elm](https://jongleb.github.io/dartea/guides/coming-from-elm/) has the full list.

New packages live on npm. [Packages](https://jongleb.github.io/dartea/guides/packages/) shows how to install and publish them.

## Speed

[js-framework-benchmark](https://github.com/krausest/js-framework-benchmark), weighted geometric mean of slowdowns. Lower is better.

| vanilla | Solid | Svelte | dartea | React |
| ---: | ---: | ---: | ---: | ---: |
| 1.01 | 1.12 | 1.15 | **1.24** | 1.49 |

The official runner, the official programs, one Apple M5. The dartea program is the official Elm one, unchanged. Elm itself has 1.43 in the [published table](https://krausest.github.io/js-framework-benchmark/current.html), where dartea is not listed yet.

Run it yourself with `sh bench/run.sh`. [Benchmarks](https://jongleb.github.io/dartea/guides/benchmarks/) has every number.

## Build from source

You need OCaml 5.4.

```sh
opam install . --deps-only --with-test
dune build
dune test
```

## Licence

BSD 3-Clause. Parts of the standard library come from Elm's own packages by Evan Czaplicki; [LICENSE](LICENSE) lists every such file.

dartea is an independent project, not part of the Elm project and not endorsed by it.
