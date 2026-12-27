import { startCompiler } from './compiler';
import { createEditor } from './editor';
import { counterExample, examples } from './examples';
import { createPreview } from './preview';
import type { Answer, Program, Report, SourceFile, Verdict } from './protocol';
import { parseReport } from './report';
import { ofFragment, toFragment } from './share';
import { wireTabs } from './tabs';

const pause = 250;
const longestConsole = 200;
const draftKey = 'dartea-playground';

const element = <T extends HTMLElement>(id: string) => document.getElementById(id) as T;

const renderReport = (text: string): HTMLElement => {
	const report = document.createElement('pre');
	report.className = 'report';
	report.tabIndex = 0;
	report.append(
		...parseReport(text).map((part) => {
			const span = document.createElement('span');
			if (part.colour) span.dataset.colour = part.colour;
			span.textContent = part.text;
			return span;
		}),
	);
	return report;
};

const start = async () => {
	const root = element('playground');
	const status = element('status');
	const reports = element('reports');
	const notice = element('notice');
	const example = element<HTMLSelectElement>('example');
	const module = element<HTMLSelectElement>('module');
	const share = element<HTMLButtonElement>('share');
	const output = element<HTMLDetailsElement>('console');
	const lines = element('lines');
	const warnings = element('warnings');

	let modules: SourceFile[] = [];
	let ran = '';
	let timer: ReturnType<typeof setTimeout> | undefined;

	const count = (amount: number, noun: string) => `${amount} ${noun}${amount === 1 ? '' : 's'}`;

	const measureConsole = () => {
		const amount = lines.childElementCount;
		output.hidden = amount === 0;
		element('console-count').textContent = count(amount, 'line');
	};

	const print = (level: 'log' | 'error', text: string) => {
		const line = document.createElement('div');
		line.dataset.level = level;
		line.textContent = text;
		lines.append(line);
		if (lines.childElementCount > longestConsole) lines.firstElementChild?.remove();
		if (level === 'error') output.open = true;
		measureConsole();
		lines.scrollTop = lines.scrollHeight;
	};

	const preview = createPreview(element('stage'), {
		url: root.dataset.frame ?? '',
		print,
		restart: () => {
			lines.replaceChildren();
			output.open = false;
			measureConsole();
		},
	});

	const change = () => {
		clearTimeout(timer);
		timer = setTimeout(submit, pause);
	};
	const mainEditor = createEditor(element('main-editor'), {
		language: 'elm',
		label: 'Elm source of Main.elm',
		role: { kind: 'source', change },
	});
	const pageEditor = createEditor(element('page-editor'), {
		language: 'html',
		label: 'HTML of the page',
		role: { kind: 'source', change },
	});
	const outputEditor = createEditor(element('output-editor'), {
		language: 'javascript',
		label: 'JavaScript written by dartea',
		role: { kind: 'output' },
	});

	const readProgram = (): Program => ({ main: mainEditor.read(), page: pageEditor.read() });

	const showModule = () => {
		outputEditor.write(modules.find(({ name }) => name === module.value)?.content ?? '');
	};

	const showReports = (found: Report[]) => {
		root.dataset.outcome = 'refused';
		reports.replaceChildren(...found.map(({ text }) => renderReport(text)));
		reports.scrollTop = 0;
		mainEditor.mark(found);
	};

	const showCrash = (summary: string, text: string) => {
		root.dataset.outcome = 'crash';
		status.textContent = summary;
		reports.replaceChildren(renderReport(text));
		mainEditor.mark([]);
		ran = '';
	};

	const showVerdict = (verdict: Verdict, millis: number) => {
		switch (verdict.kind) {
			case 'refused':
				status.textContent = count(verdict.reports.length, 'error');
				showReports(verdict.reports);
				ran = '';
				break;
			case 'exhausted':
				showCrash(
					'Too deep for the browser',
					'An expression here nests deeper than the stack of a browser allows.\nA list literal with hundreds of items does that.\n\nMake the literal shorter, or build this program with the command line,\nwhich has a larger stack.',
				);
				break;
			case 'built': {
				root.dataset.outcome = 'built';
				status.textContent = `Compiled in ${Math.round(millis)} ms`;
				mainEditor.mark([]);
				warnings.replaceChildren(...verdict.warnings.map(({ text }) => renderReport(text)));
				modules = verdict.modules.filter(({ name }) => name.endsWith('.mjs')).toReversed();
				const wanted = modules.some(({ name }) => name === module.value) ? module.value : 'Main.mjs';
				module.replaceChildren(...modules.map(({ name }) => new Option(name, name)));
				module.value = wanted;
				showModule();
				const page = pageEditor.read();
				const current = JSON.stringify([verdict.program, page]);
				if (current !== ran) preview.run(verdict.program, page);
				ran = current;
				break;
			}
		}
	};

	const receive = (answer: Answer) => {
		switch (answer.kind) {
			case 'verdict':
				showVerdict(answer.verdict, answer.millis);
				break;
			case 'crash':
				showCrash(
					'The compiler stopped',
					`The compiler stopped with this message:\n\n    ${answer.reason}\n\nReload the page to start it again.`,
				);
				break;
		}
	};
	const compiler = startCompiler(receive);

	const nameExample = ({ main, page }: Program) => {
		example.value = examples.find(({ program }) => program.main === main && program.page === page)?.id ?? '';
	};

	const submit = () => {
		clearTimeout(timer);
		const program = readProgram();
		nameExample(program);
		sessionStorage.setItem(draftKey, JSON.stringify({ fragment: location.hash, program }));
		compiler.compile(program.main);
	};

	const load = ({ main, page }: Program) => {
		mainEditor.write(main);
		pageEditor.write(page);
		submit();
	};

	const open = async () => {
		const opening = await ofFragment(location.hash);
		notice.hidden = true;
		switch (opening.kind) {
			case 'program':
				load(opening.program);
				break;
			case 'example': {
				const found = examples.find(({ id }) => id === opening.id);
				notice.hidden = found !== undefined;
				load((found ?? counterExample).program);
				break;
			}
			case 'damaged':
				notice.hidden = false;
				load(counterExample.program);
				break;
			case 'fresh':
				load(counterExample.program);
				break;
		}
	};

	root.querySelectorAll<HTMLElement>('[role="tablist"]').forEach(wireTabs);
	module.addEventListener('change', showModule);
	element('restart').addEventListener('click', () => {
		ran = '';
		submit();
	});
	example.addEventListener('change', () => {
		history.replaceState(null, '', `#example=${example.value}`);
		open();
	});
	addEventListener('hashchange', open);
	share.addEventListener('click', async () => {
		history.replaceState(null, '', await toFragment(readProgram()));
		submit();
		const copy = await navigator.clipboard.writeText(location.href).then(
			() => 'Link copied',
			() => 'Link is in the address bar',
		);
		share.textContent = copy;
		setTimeout(() => {
			share.textContent = 'Share';
		}, 2000);
	});

	const draft = JSON.parse(sessionStorage.getItem(draftKey) ?? 'null');
	if (draft?.fragment === location.hash) load(draft.program);
	else open();
};

start();
