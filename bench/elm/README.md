# Dartea and Elm

Builds the same programs with Elm 0.19.1 and with Dartea from npm, and times them in Chrome.

```sh
npm install
npm run bench
```

You need Google Chrome and git. It takes about four minutes. `ROUNDS=1 npm run bench` is a quick look.

- **Teas** is `src/Teas.elm`, a list of 1,000 rows. A click changes one. "Elm with lazy" is the same file with `lazy viewTea`.
- **Kite** is [a graph editor](https://github.com/erkal/kite) at a fixed commit. The script sends it mouse and keyboard events with a fake clock, so both builds draw the same number of frames.
