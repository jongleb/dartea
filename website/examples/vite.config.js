import { execFile } from "node:child_process";
import { glob, mkdtemp, readFile, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join, relative, resolve } from "node:path";
import { promisify } from "node:util";
import { defineConfig } from "vite";

const run = promisify(execFile);

const dartea = () => ({
  name: "dartea",
  async load(id) {
    if (!id.endsWith(".elm")) return;
    for await (const file of glob("src/**/*.elm")) this.addWatchFile(resolve(file));
    const folder = await mkdtemp(join(tmpdir(), "dartea-"));
    const output = join(folder, "app.js");
    try {
      await run("npx", ["dartea", "make", relative("", id), "--output", output]);
      if (!this.meta.watchMode) {
        const source = await readFile(join(folder, "dartea.LICENSE.txt"));
        this.emitFile({ type: "asset", fileName: "dartea.LICENSE.txt", source });
      }
      return `${await readFile(output, "utf8")}\nexport default globalThis.Dartea;`;
    } catch (error) {
      this.error(error.stderr || error.message);
    } finally {
      await rm(folder, { recursive: true });
    }
  },
});

export default defineConfig({ plugins: [dartea()] });
