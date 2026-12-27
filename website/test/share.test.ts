import { test } from 'node:test';
import assert from 'node:assert/strict';
import * as fc from 'fast-check';
import { ofFragment, toFragment } from '../src/playground/share.ts';

const text = fc.string({ unit: 'grapheme', maxLength: 400 });

test('a share link gives back the program it was made from', () =>
	fc.assert(
		fc.asyncProperty(text, text, async (main, page) => {
			const fragment = await toFragment({ main, page });
			assert.match(fragment, /^#code=[\w-]+$/);
			assert.deepEqual(await ofFragment(fragment), { kind: 'program', program: { main, page } });
		}),
	));

test('a cut or altered link never throws', () =>
	fc.assert(
		fc.asyncProperty(text, fc.nat(), fc.string({ maxLength: 8 }), async (main, at, noise) => {
			const fragment = await toFragment({ main, page: '' });
			const place = 6 + (at % (fragment.length - 6));
			const { kind } = await ofFragment(fragment.slice(0, place) + noise);
			assert.ok(['program', 'damaged'].includes(kind));
		}),
	));

test('any fragment opens as something', () =>
	fc.assert(
		fc.asyncProperty(fc.string({ unit: 'binary' }), fc.constantFrom('#', '#code=', '#example='), async (rest, start) => {
			assert.ok(['program', 'damaged', 'fresh', 'example'].includes((await ofFragment(start + rest)).kind));
		}),
	));
