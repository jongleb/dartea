<p align="center">
  <a href="https://jongleb.github.io/dartea/"><img alt="dartea" src="https://raw.githubusercontent.com/jongleb/dartea/main/website/public/brand/dartea-banner.svg" width="100%"></a>
</p>

<p align="center">
  <a href="https://jongleb.github.io/dartea/playground/">Playground</a> ·
  <a href="https://jongleb.github.io/dartea/guides/getting-started/">Documentation</a> ·
  <a href="https://www.npmjs.com/package/@dartea/cli">npm</a>
</p>

# Dartea

Dartea is a full compiler, written from scratch in OCaml. It turns TEA apps written in Elm into JavaScript that changes the page directly, without rebuilding it in memory first.

Here the state is a list of 1,000 teas. A click raises the price of one of them:

```elm
type alias Tea =
    { name : String, price : Int }


type Msg
    = Raise String


update : Msg -> List Tea -> List Tea
update (Raise name) teas =
    List.map
        (\tea ->
            if tea.name == name then
                { tea | price = tea.price + 1 }

            else
                tea
        )
        teas
```

The page shows each tea with its price on a button:

```elm
view : List Tea -> Html Msg
view teas =
    ul [] (List.map viewTea teas)


viewTea : Tea -> Html Msg
viewTea tea =
    li []
        [ text tea.name
        , button [ onClick (Raise tea.name) ] [ text (String.fromInt tea.price) ]
        ]
```

You click the price of Tea 501. Only that tea has changed, so how many times does `viewTea` run?

<img alt="After a click on the price of Tea 501, Elm without lazy runs viewTea 1,000 times. Dartea runs it once." src="https://raw.githubusercontent.com/jongleb/dartea/main/website/public/brand/compile.svg" width="100%">

Dartea turns `viewTea` into a check for each value it shows. This is the part for the price, with the names made readable:

```js
if (row.price !== tea.price) {
  row.price = tea.price;
  setText(row, String.fromInt(tea.price));
}
```

**Thinking `lazy`? That's crazy.** Write `List.map (lazy viewTea) teas` and Elm runs `viewTea` once too. Dartea does it with the plain code above.

`lazy` helps only while the other 999 teas are the same records in memory. If `update` makes new records with the same values, Elm builds all 1,000 rows again, with `lazy` or without. Dartea compares the names and prices.

[Click through it in the playground](https://jongleb.github.io/dartea/playground/#example=teas): it counts the `viewTea` runs after each click.

## Speed compared with Elm

[Kite](https://github.com/erkal/kite) is an open source graph editor written in Elm. You draw vertices and edges, select them and drag them around. I built the same code with Elm and with Dartea and ran the same mouse and keyboard events on both pages. Milliseconds for the whole action:

| | Elm | Dartea |
| --- | ---: | ---: |
| Draw 30 vertices | 117 | 99 |
| Move the mouse, 200 steps | 169 | 123 |
| Select with a rectangle, 150 steps | 115 | 91 |
| Drag a vertex, 150 steps | 81 | 66 |
| Click 57 buttons | 27 | 20 |

Dartea takes 16 to 27% less time. In every row its slowest run was faster than Elm's fastest. Kite's JavaScript is bigger with Dartea: 109 KB after gzip, against 82 KB with Elm.

The list of teas from above is a much smaller program. JavaScript time for one click on a price, in milliseconds:

| | Elm | Elm with `lazy` | Dartea |
| --- | ---: | ---: | ---: |
| One click, 1,000 teas | 0.87 | 0.40 | 0.22 |

After that the browser still has to lay out and paint the page. That takes over a millisecond with either compiler, so you won't see the difference on one click. Times this short change a lot from one launch of the script to the next. The order has stayed the same.

Elm is 0.19.1 with `--optimize` and uglify-js, Dartea is 0.3.17 with `--minify`. Medians of 9 runs in Chrome 159 on an Apple M5. [The script](https://github.com/jongleb/dartea/tree/main/bench/elm) builds and measures all of it.

HTML that is put together at runtime, as in elm-ui, still goes through a virtual DOM.

## Use it in your project

In a folder with `elm.json`:

```sh
npm install --save-dev @dartea/cli
npx dartea install
npx dartea make src/Main.elm --output index.html
```

## Building it

You need OCaml 5.4.

```sh
opam install . --deps-only --with-test
dune build
dune test
```

I wrote Dartea from scratch in OCaml. I started in 2023 to learn how compilers work. Since late 2025 I've used LLMs a lot, for code and docs.

BSD 3-Clause. Parts of the standard library come from Elm's own packages by Evan Czaplicki, see [LICENSE](https://github.com/jongleb/dartea/blob/main/LICENSE). Dartea is not part of the Elm project.
