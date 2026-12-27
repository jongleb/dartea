import { test } from 'node:test';
import assert from 'node:assert/strict';
import * as fc from 'fast-check';
import { parseReport } from '../src/playground/report.ts';

const codes = { red: '31', green: '32', yellow: '33', cyan: '36' } as const;
const plain = fc.string({ unit: 'grapheme' }).filter((text) => !text.includes('\u001b'));

test('a report keeps every letter and every colour', () => {
	const span = fc.record({ text: plain, colour: fc.constantFrom('red', 'green', 'yellow', 'cyan', undefined) }, { noNullPrototype: true });
	return fc.assert(
		fc.property(plain, fc.array(span), (start, spans) => {
			const written = start + spans.map(({ text, colour }) => `\u001b[${colour === undefined ? '0' : codes[colour]}m${text}`).join('');
			assert.deepEqual(parseReport(written), [{ text: start, colour: undefined }, ...spans]);
		}),
	);
});
