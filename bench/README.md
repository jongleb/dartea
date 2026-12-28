# Benchmark

Runs dartea in [js-framework-benchmark](https://github.com/krausest/js-framework-benchmark), next to the official implementations of the other frameworks.

```sh
dune build
sh bench/run.sh
```

The program is the official Elm implementation, copied unchanged from the benchmark repository and compiled with the dartea from `_build`. This folder only adds the page that starts it and the `package.json` the runner reads.

The script clones the benchmark into `_bench`, builds every framework, runs the official runner in headless Chrome and builds the official result page:

```
_bench/webdriver-ts-results/dist/index.html
```

Pick the frameworks with `FRAMEWORKS`, for example `FRAMEWORKS="vanillajs dartea elm" sh bench/run.sh`.
