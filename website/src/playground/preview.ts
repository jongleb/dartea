import type { FrameMessage, SourceFile } from './protocol';

export const scriptName = 'app.js';

const themeOf = () => document.documentElement.dataset.theme ?? 'dark';

export const createPreview = (
	host: HTMLElement,
	{ url, print, restart }: { url: string; print: (level: 'log' | 'error', text: string) => void; restart: () => void },
) => {
	let next: { frame: HTMLIFrameElement; script: string; chunks: SourceFile[]; page: string } | undefined;
	let shown: HTMLIFrameElement | undefined;

	addEventListener('message', ({ source, data }: MessageEvent<FrameMessage>) => {
		if (next && data.kind === 'ready' && source === next.frame.contentWindow) {
			const { frame, script, chunks, page } = next;
			next = undefined;
			shown?.remove();
			shown = frame;
			frame.classList.remove('wait');
			restart();
			frame.contentWindow?.postMessage({ kind: 'run', theme: themeOf(), script, chunks, page }, '*');
		} else if (data.kind === 'line' && source !== null && source === shown?.contentWindow) {
			print(data.level, data.text);
		}
	});

	new MutationObserver(() => {
		shown?.contentWindow?.postMessage({ kind: 'theme', theme: themeOf() }, '*');
	}).observe(document.documentElement, { attributeFilter: ['data-theme'] });

	return {
		run: (program: SourceFile[], page: string) => {
			next?.frame.remove();
			const frame = document.createElement('iframe');
			frame.title = 'Preview of your program';
			frame.className = 'wait';
			frame.setAttribute('sandbox', 'allow-scripts allow-forms allow-popups allow-popups-to-escape-sandbox');
			frame.src = url;
			next = {
				frame,
				script: program.find(({ name }) => name === scriptName)?.content ?? '',
				chunks: program.filter(({ name }) => name !== scriptName && name.endsWith('.js')),
				page,
			};
			host.append(frame);
		},
	};
};
