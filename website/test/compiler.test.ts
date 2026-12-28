import { test } from 'node:test';
import assert from 'node:assert/strict';
import { createContext, runInContext } from 'node:vm';
import { globSync, readFileSync } from 'node:fs';
import * as fc from 'fast-check';
import type { Verdict } from '../src/playground/protocol.ts';

type Sum = { elm: string; value: number };

const { default: { dartea } } = await import('../../_build_playground/default/website/compiler/playground.bc.js' as string);

const compile = (source: string): Verdict => dartea.compile(source);

const joined = (one: Sum, sign: '+' | '-' | '*' | '/', other: Sum): Sum => ({
	elm: `(${one.elm} ${sign} ${other.elm})`,
	value: { '+': one.value + other.value, '-': one.value - other.value, '*': one.value * other.value, '/': one.value / other.value }[sign],
});

const literal = fc
	.tuple(fc.integer({ min: 0, max: 52 }), fc.integer({ min: -9, max: 9 }))
	.map(([exponent, offset]): Sum => {
		const value = Math.abs(2 ** exponent + offset);
		return { elm: String(value), value };
	});

const { sum } = fc.letrec<{ sum: Sum }>((tie) => ({
	sum: fc.oneof(
		{ depthSize: 'small', withCrossShrink: true },
		literal,
		fc.tuple(tie('sum'), fc.constantFrom('+', '-', '*', '/'), tie('sum')).map(([one, sign, other]) => joined(one, sign, other)),
	),
}));

const shown = (source: string): string => {
	const verdict = compile(source);
	assert.equal(verdict.kind, 'built', JSON.stringify(verdict));
	const texts: string[] = [];
	const scope = createContext({
		document: { createTextNode: (text: string) => ({ text }) },
		performance,
		queueMicrotask,
		setTimeout,
	});
	const script = verdict.kind === 'built' ? verdict.program.find(({ name }) => name === 'app.js')?.content : undefined;
	runInContext(script ?? '', scope);
	scope.node = { addEventListener: () => {}, replaceChildren: (...nodes: { text: string }[]) => texts.push(...nodes.map(({ text }) => text)) };
	runInContext('globalThis.Dartea.Main.init({ node })', scope);
	return texts.join('');
};

test('the browser compiler computes constants like JavaScript', () => {
	return fc.assert(
		fc.property(fc.array(sum, { minLength: 1, maxLength: 12 }), (sums) => {
			const source = `module Main exposing (main)

import Html


main =
    Html.text (String.join " " (List.map String.fromFloat [ ${sums.map(({ elm }) => elm).join(', ')} ]))
`;
			assert.equal(shown(source), sums.map(({ value }) => String(value)).join(' '));
		}),
		{ numRuns: 80 },
	);
});

test('the browser compiler answers any text with a verdict', () => {
	const words = fc.constantFrom('module', 'Main', 'exposing', '(main)', 'import', 'Html', 'main', '=', '\n', '    ', '(', ')', '[', ']', '"', '1', 'let', 'in', 'case', 'of', '->', '\\x', '+', '{', '}', '|', 'é😀');
	return fc.assert(
		fc.property(fc.oneof(fc.string({ unit: 'binary' }), fc.array(words, { maxLength: 30 }).map((found) => found.join(' '))), (source) => {
			assert.ok(['built', 'refused'].includes(compile(source).kind));
		}),
		{ numRuns: 300 },
	);
});

test('every example of the site compiles, except the one about an error', () => {
	const examples = globSync('examples/*.elm');
	assert.ok(examples.length > 0);
	for (const path of examples) {
		const { kind } = compile(readFileSync(path, 'utf8'));
		assert.equal(kind, path.endsWith('Mismatch.elm') ? 'refused' : 'built', path);
	}
});
