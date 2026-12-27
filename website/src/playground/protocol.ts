export type Position = { line: number; column: number };

export type Report = { title: string; text: string; start: Position; stop: Position };

export type SourceFile = { name: string; content: string };

export type Verdict =
	| { kind: 'built'; program: SourceFile[]; modules: SourceFile[]; warnings: Report[] }
	| { kind: 'refused'; reports: Report[] }
	| { kind: 'exhausted' };

export type Answer = { kind: 'verdict'; verdict: Verdict; millis: number } | { kind: 'crash'; reason: string };

export type Program = { main: string; page: string };

export type FrameMessage = { kind: 'ready' } | { kind: 'line'; level: 'log' | 'error'; text: string };
