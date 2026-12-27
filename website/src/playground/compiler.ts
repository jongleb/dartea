import type { Answer } from './protocol';

type State = { kind: 'idle' } | { kind: 'busy' } | { kind: 'stale'; source: string };

export const startCompiler = (receive: (answer: Answer) => void) => {
	const worker = new Worker(new URL('./compiler.worker.ts', import.meta.url), { type: 'module' });
	let state: State = { kind: 'idle' };

	const post = (source: string) => {
		state = { kind: 'busy' };
		worker.postMessage(source);
	};

	worker.addEventListener('message', ({ data }: MessageEvent<Answer>) => {
		if (state.kind === 'stale') {
			post(state.source);
		} else {
			state = { kind: 'idle' };
			receive(data);
		}
	});
	worker.addEventListener('error', ({ message }) => {
		state = { kind: 'idle' };
		receive({ kind: 'crash', reason: message || 'The compiler could not be loaded.' });
	});

	return {
		compile: (source: string) => {
			if (state.kind === 'idle') post(source);
			else state = { kind: 'stale', source };
		},
	};
};
