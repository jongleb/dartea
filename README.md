<p align="center">
  <a href="https://jongleb.github.io/dartea/">
    <img alt="dartea. TEA, compiled for today's browser" src="https://raw.githubusercontent.com/jongleb/dartea/main/website/public/brand/dartea-banner.svg" width="100%">
  </a>
</p>

<p align="center">
  <a href="https://jongleb.github.io/dartea/playground/"><b>Playground</b></a> ·
  <a href="https://jongleb.github.io/dartea/guides/getting-started/"><b>Documentation</b></a> ·
  <a href="https://jongleb.github.io/dartea/guides/examples/"><b>Examples</b></a> ·
  <a href="https://www.npmjs.com/package/@dartea/cli"><b>npm</b></a>
</p>

# dartea

**A compiler for TEA apps in Elm syntax.** TEA is The Elm Architecture: a model, an update and a view. Bring the app you have, dartea turns it into small, fast, modern JavaScript.

- **Your code stays as it is.** All of Elm syntax, the same types, the same friendly error messages.
- **Your packages come along.** dartea reads `elm.json` and installs what it names.
- **Your users get less work.** No virtual DOM, and code your app never reaches is left out.

## One click should not redo the page

Someone adds a tea to the cart. Two things on the page change: the count and the total. The rest is the same as before, so why make it again?

<p align="center">
  <picture>
    <source media="(max-width: 600px)" srcset="https://raw.githubusercontent.com/jongleb/dartea/main/website/public/brand/what-changed-narrow.svg">
    <img alt="Someone adds Mint to the cart, so only the count and the total change. A virtual DOM makes all 11 pieces of the page again, or 5 if you add lazy by hand. From the plain code dartea makes 2: cart.count and cart.total go straight to their holes." src="https://raw.githubusercontent.com/jongleb/dartea/main/website/public/brand/what-changed.svg" width="100%">
  </picture>
</p>

A **hole** is a spot on the page that can change. dartea finds the holes when it compiles your `view`, and ties each one to its value. After a click it fills those holes and leaves the rest alone. A virtual DOM can skip parts of the page too, but you have to mark them yourself with `lazy` or `memo`. Here you write plain code. [How it works](https://jongleb.github.io/dartea/guides/how-it-works/)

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

## Bring your app

In the folder with your `elm.json`:

```sh
npx dartea install
npx dartea make src/Main.elm --output index.html
```

We took 15 open source projects that Elm 0.19.1 builds and gave them to dartea unchanged. 14 build. The other one, `elm-spa-example`, needs `elm-explorations/markdown`. Some of the 14:

| Project | What it is |
| --- | --- |
| [elm-todomvc](https://github.com/evancz/elm-todomvc) | The TodoMVC application |
| [kite](https://github.com/erkal/kite) | An editor for graphs |
| [elmboy](https://github.com/Malax/elmboy) | A Game Boy emulator |
| [elm-ui](https://github.com/mdgriffith/elm-ui) | Layout and style without CSS |
| [elm-playground](https://github.com/evancz/elm-playground) | Pictures, animations and games |
| [list-extra](https://github.com/elm-community/list-extra) | More functions for lists |

Not there yet: `Process`, time zones in `elm/time`, `Bytes` and `File` bodies in `elm/http`, and `elm-explorations/markdown`. [The full list](https://jongleb.github.io/dartea/guides/coming-from-elm/#standard-library) goes package by package. New packages live [on npm](https://jongleb.github.io/dartea/guides/packages/).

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
