import { execFileSync } from "node:child_process";
import { existsSync, mkdirSync, readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { fileURLToPath } from "node:url";
import { brotliCompressSync, gzipSync } from "node:zlib";
import { chromium } from "playwright-core";
import * as kite from "./kite.js";

const here = dirname(fileURLToPath(import.meta.url));
const work = join(here, "out");
const kiteCommit = "21e9eab94de314b2c2f64e7452407030dbb9b542";
const tool = (name) => join(here, "node_modules", ".bin", name);
const run = (folder, command, ...given) =>
  execFileSync(command, given, { cwd: folder, env: { ...process.env, ELM_HOME: join(work, "elm-home") }, stdio: ["ignore", "ignore", "inherit"] });

const pureCalls = [2, 3, 4, 5, 6, 7, 8, 9].flatMap((arity) => [`"F${arity}"`, `"A${arity}"`]).join(",");
const compile = {
  Elm: (folder, main, output) => {
    run(folder, tool("elm"), "make", main, "--optimize", `--output=${output}`);
    run(folder, tool("uglifyjs"), output, "--compress", `pure_funcs=[${pureCalls}],pure_getters,keep_fargs=false,unsafe_comps,unsafe,passes=2`, "--mangle", "--output", output);
  },
  Dartea: (folder, main, output) => run(folder, tool("dartea"), "make", main, "--minify", `--output=${output}`),
};
const page = (script, style, start) =>
  `<!doctype html><meta charset="utf-8"><style>${style}</style><body><div id="app"></div><script src="${script}"></script><script>${start}</script>`;

const median = (values) => values.toSorted((one, other) => one - other)[values.length >> 1];
const show = (values) => `${median(values).toFixed(2)} (${Math.min(...values).toFixed(2)} to ${Math.max(...values).toFixed(2)})`;
const turn = (items, round) => (round % 2 === 0 ? items : items.toReversed());

const teas = join(work, "teas");
mkdirSync(join(teas, "src"), { recursive: true });
writeFileSync(join(teas, "elm.json"), readFileSync(join(here, "elm.json")));
const plain = readFileSync(join(here, "src", "Teas.elm"), "utf8");
writeFileSync(join(teas, "src", "Teas.elm"), plain);
writeFileSync(
  join(teas, "src", "TeasLazy.elm"),
  plain.replace("module Teas", "module TeasLazy").replace("List.map viewTea teas", "List.map (lazy viewTea) teas"),
);

const kiteFolder = join(work, "kite");
if (!existsSync(kiteFolder)) {
  run(work, "git", "clone", "--quiet", "https://github.com/erkal/kite.git", kiteFolder);
  run(kiteFolder, "git", "checkout", "--quiet", kiteCommit);
}
run(teas, tool("dartea"), "install");
run(kiteFolder, tool("dartea"), "install");

const teaPages = [
  ["Elm", "Elm", "Teas"],
  ["Elm with lazy", "Elm", "TeasLazy"],
  ["Dartea", "Dartea", "Teas"],
].map(([name, compiler, module]) => {
  const script = `${compiler}-${module}.js`;
  compile[compiler](teas, `src/${module}.elm`, join(teas, script));
  const file = join(teas, `${compiler}-${module}.html`);
  writeFileSync(file, page(script, "", `${compiler}.${module}.init({ node: document.getElementById("app") })`));
  return { name, file };
});
const kitePages = ["Elm", "Dartea"].map((compiler) => {
  const script = `${compiler}.js`;
  compile[compiler](kiteFolder, "src/Main.elm", join(kiteFolder, script));
  const file = join(kiteFolder, `${compiler}.html`);
  writeFileSync(file, page(script, "html,body{margin:0;overflow:hidden}", `${compiler}.Main.init({ flags: null })`));
  const code = readFileSync(join(kiteFolder, script));
  console.log(`Kite, ${compiler}: ${(gzipSync(code, { level: 9 }).length / 1000).toFixed(1)} KB gzip, ${(brotliCompressSync(code).length / 1000).toFixed(1)} KB brotli`);
  return { name: compiler, file };
});

const browser = await chromium.launch({ channel: "chrome" });
const open = async (file, prepare) => {
  const tab = await browser.newPage({ viewport: { width: 1400, height: 900 } });
  tab.on("pageerror", (error) => {
    throw error;
  });
  if (prepare) await tab.addInitScript(prepare);
  await tab.goto(`file://${file}`);
  await tab.waitForTimeout(300);
  return tab;
};

const clickTea = async (file) => {
  const tab = await open(file);
  const session = await tab.context().newCDPSession(tab);
  await session.send("Performance.enable");
  const read = async () =>
    Object.fromEntries((await session.send("Performance.getMetrics")).metrics.map(({ name, value }) => [name, value * 1000]));
  const clicks = (count, press) =>
    tab.evaluate(
      async ([count, press]) => {
        const button = document.querySelectorAll("button")[500];
        for (let at = 0; at < count; at += 1) {
          if (press) button.click();
          await new Promise((done) => requestAnimationFrame(() => requestAnimationFrame(done)));
        }
        return button.textContent;
      },
      [count, press],
    );
  await clicks(20, true);
  const start = await read();
  const price = await clicks(40, true);
  const middle = await read();
  await clicks(40, false);
  const end = await read();
  await tab.close();
  if (price !== "65") throw new Error(`the price is ${price}`);
  const each = (metric) => (middle[metric] - start[metric] - (end[metric] - middle[metric])) / 40;
  return { script: each("ScriptDuration"), all: each("TaskDuration") };
};

const rounds = Number(process.env.ROUNDS ?? 9);
console.log(`Chrome ${browser.version()}, ${rounds} rounds, median (lowest to highest), milliseconds`);

const teaTimes = Object.fromEntries(teaPages.map(({ name }) => [name, []]));
for (let round = 0; round < rounds; round += 1)
  for (const { name, file } of turn(teaPages, round)) teaTimes[name].push(await clickTea(file));
console.log("\nOne click on a price, 1,000 teas");
for (const [name, taken] of Object.entries(teaTimes))
  console.log(name.padEnd(15), "JavaScript", show(taken.map(({ script }) => script)), "  with layout and paint", show(taken.map(({ all }) => all)));

const kiteTimes = Object.fromEntries(kitePages.map(({ name }) => [name, []]));
for (let round = 0; round < rounds; round += 1)
  for (const { name, file } of turn(kitePages, round)) {
    const tab = await open(file, kite.fakeClock);
    kiteTimes[name].push(await tab.evaluate(kite.act));
    await tab.close();
  }
console.log("\nKite");
for (const action of Object.keys(kiteTimes.Elm[0].spent))
  for (const [name, taken] of Object.entries(kiteTimes)) console.log(action.padEnd(35), name.padEnd(7), show(taken.map(({ spent }) => spent[action])));
for (const [name, taken] of Object.entries(kiteTimes)) console.log(name, "circles on the page at the end:", taken[0].vertices);
await browser.close();
