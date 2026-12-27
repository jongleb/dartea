import compilerUrl from '../../../_build_playground/default/website/compiler/playground.bc.js?url';
import type { Answer, Verdict } from './protocol';

type Compiler = { compile: (source: string) => Verdict };

const compiler = import(/* @vite-ignore */ new URL(compilerUrl, self.location.href).href).then(
	() => (globalThis as unknown as { dartea: Compiler }).dartea,
);

const answer = async (source: string): Promise<Answer> => {
	try {
		const { compile } = await compiler;
		const start = performance.now();
		const verdict = compile(source);
		return { kind: 'verdict', verdict, millis: performance.now() - start };
	} catch (thrown) {
		return { kind: 'crash', reason: String(thrown) };
	}
};

addEventListener('message', async ({ data }: MessageEvent<string>) => {
	postMessage(await answer(data));
});
