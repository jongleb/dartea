import { indentWithTab } from '@codemirror/commands';
import { html } from '@codemirror/lang-html';
import { javascript } from '@codemirror/lang-javascript';
import { HighlightStyle, StreamLanguage, indentUnit, syntaxHighlighting } from '@codemirror/language';
import { elm } from '@codemirror/legacy-modes/mode/elm';
import { type Diagnostic, setDiagnostics } from '@codemirror/lint';
import { EditorState, type Extension } from '@codemirror/state';
import { EditorView, keymap } from '@codemirror/view';
import { tags } from '@lezer/highlight';
import { basicSetup } from 'codemirror';
import type { Position, Report } from './protocol';

const languages = { elm: StreamLanguage.define(elm), html: html(), javascript: javascript() };

const highlight = HighlightStyle.define([
	{ tag: [tags.keyword, tags.operatorKeyword, tags.tagName], color: 'var(--code-keyword)' },
	{ tag: [tags.typeName, tags.className, tags.definition(tags.typeName)], color: 'var(--code-type)' },
	{ tag: [tags.string, tags.character, tags.attributeValue], color: 'var(--code-string)' },
	{ tag: [tags.number, tags.bool, tags.null], color: 'var(--code-number)' },
	{ tag: tags.comment, color: 'var(--code-comment)', fontStyle: 'italic' },
	{ tag: [tags.definition(tags.variableName), tags.attributeName], color: 'var(--code-definition)' },
]);

const look = EditorView.theme({
	'&': { height: '100%', fontSize: '0.875rem', color: 'var(--sl-color-gray-1)', backgroundColor: 'transparent' },
	'&.cm-focused': { outline: 'none' },
	'.cm-scroller': { fontFamily: 'var(--sl-font-mono)', lineHeight: '1.6', fontVariantLigatures: 'none', overflow: 'auto' },
	'.cm-content': { caretColor: 'var(--sl-color-white)', paddingBlock: '0.75rem' },
	'.cm-cursor': { borderLeftColor: 'var(--sl-color-white)' },
	'.cm-gutters': { backgroundColor: 'transparent', color: 'var(--code-comment)', border: 'none' },
	'.cm-activeLine, .cm-activeLineGutter': { backgroundColor: 'var(--code-line)' },
	'&.cm-focused .cm-selectionBackground, .cm-selectionBackground': { backgroundColor: 'var(--code-selection) !important' },
	'.cm-matchingBracket, &.cm-focused .cm-matchingBracket': { backgroundColor: 'var(--code-selection)', color: 'inherit' },
	'.cm-panels, .cm-tooltip': {
		backgroundColor: 'var(--sl-color-gray-6)',
		color: 'var(--sl-color-white)',
		border: '1px solid var(--sl-color-gray-5)',
	},
	'.cm-tooltip-autocomplete > ul > li[aria-selected]': {
		backgroundColor: 'var(--sl-color-accent-low)',
		color: 'var(--sl-color-white)',
	},
	'.cm-diagnosticText': { fontFamily: 'var(--sl-font)' },
});

export type Editor = {
	read: () => string;
	write: (text: string) => void;
	mark: (reports: Report[]) => void;
};

type Role = { kind: 'source'; change: () => void } | { kind: 'output' };

export const createEditor = (
	parent: HTMLElement,
	{ language, label, role }: { language: keyof typeof languages; label: string; role: Role },
): Editor => {
	const roleExtension = (role: Role): Extension => {
		switch (role.kind) {
			case 'source':
				return [
					keymap.of([indentWithTab]),
					EditorView.updateListener.of(({ docChanged }) => {
						if (docChanged) role.change();
					}),
				];
			case 'output':
				return [EditorState.readOnly.of(true), EditorView.lineWrapping];
		}
	};

	const view = new EditorView({
		parent,
		extensions: [
			basicSetup,
			languages[language],
			indentUnit.of(language === 'elm' ? '    ' : '  '),
			syntaxHighlighting(highlight),
			look,
			EditorView.contentAttributes.of({ 'aria-label': label, spellcheck: 'false', autocapitalize: 'off' }),
			roleExtension(role),
		],
	});

	const offsetOf = ({ line, column }: Position) => {
		const { doc } = view.state;
		const { from, text } = doc.line(Math.min(Math.max(line, 1), doc.lines));
		const before = new TextEncoder().encode(text).slice(0, Math.max(column - 1, 0));
		return from + new TextDecoder().decode(before).length;
	};

	const diagnosticOf = ({ title, start, stop }: Report): Diagnostic => {
		const from = offsetOf(start);
		return { from, to: Math.max(from, offsetOf(stop)), severity: 'error', message: title };
	};

	return {
		read: () => view.state.doc.toString(),
		write: (text) => {
			view.dispatch({ changes: { from: 0, to: view.state.doc.length, insert: text }, selection: { anchor: 0 }, scrollIntoView: true });
		},
		mark: (reports) => {
			view.dispatch(setDiagnostics(view.state, reports.map(diagnosticOf)));
		},
	};
};
