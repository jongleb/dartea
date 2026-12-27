import { resolve } from 'node:path';
import { pathToFileURL } from 'node:url';
import type { Verdict } from '../playground/protocol';

const bundle = pathToFileURL(resolve('../_build_playground/default/website/compiler/playground.bc.js')).href;
const { default: { dartea } } = await import(/* @vite-ignore */ bundle);

export const compile = (source: string): Verdict => dartea.compile(source);

export const build = (source: string) => {
	const verdict = compile(source);
	if (verdict.kind !== 'built') throw new Error(`An example of the site does not compile: ${JSON.stringify(verdict)}`);
	const contentOf = (files: { name: string; content: string }[], wanted: string) => {
		const found = files.find(({ name }) => name === wanted);
		if (!found) throw new Error(`The compiler wrote no ${wanted}.`);
		return found.content;
	};
	return {
		script: contentOf(verdict.program, 'app.js'),
		licence: contentOf(verdict.program, 'dartea.LICENSE.txt'),
		main: contentOf(verdict.modules, 'Main.mjs'),
	};
};
