const colours = { '31': 'red', '32': 'green', '33': 'yellow', '36': 'cyan' } as const;

type Span = { text: string; colour: (typeof colours)[keyof typeof colours] | undefined };

export const parseReport = (text: string): Span[] => {
	const [plain = '', ...rest] = text.split('\u001b[');
	return [
		{ text: plain, colour: undefined },
		...rest.map((part) => {
			const end = part.indexOf('m');
			return { text: part.slice(end + 1), colour: colours[part.slice(0, end) as keyof typeof colours] };
		}),
	];
};
