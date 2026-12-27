import type { Program } from './protocol';

export type Opening = { kind: 'program'; program: Program } | { kind: 'example'; id: string } | { kind: 'damaged' } | { kind: 'fresh' };

const pipe = async (bytes: BlobPart, stream: CompressionStream | DecompressionStream) =>
	new Uint8Array(await new Response(new Blob([bytes]).stream().pipeThrough(stream)).arrayBuffer());

export const toFragment = async (program: Program): Promise<string> => {
	const packed = await pipe(JSON.stringify(program), new CompressionStream('deflate-raw'));
	const binary = Array.from(packed, (byte) => String.fromCharCode(byte)).join('');
	return `#code=${btoa(binary).replaceAll('+', '-').replaceAll('/', '_').replaceAll('=', '')}`;
};

export const ofFragment = async (fragment: string): Promise<Opening> => {
	const parse = (text: string): Opening => {
		const { main, page } = JSON.parse(text);
		return typeof main === 'string' && typeof page === 'string'
			? { kind: 'program', program: { main, page } }
			: { kind: 'damaged' };
	};
	const fields = new URLSearchParams(fragment.slice(1));
	const code = fields.get('code');
	const example = fields.get('example');
	if (code !== null) {
		try {
			const binary = atob(code.replaceAll('-', '+').replaceAll('_', '/'));
			const packed = Uint8Array.from(binary, (letter) => letter.charCodeAt(0));
			return parse(new TextDecoder().decode(await pipe(packed, new DecompressionStream('deflate-raw'))));
		} catch {
			return { kind: 'damaged' };
		}
	}
	return example === null ? { kind: 'fresh' } : { kind: 'example', id: example };
};
