import counter from '../../examples/Counter.elm?raw';
import dice from '../../examples/Dice.elm?raw';
import http from '../../examples/Http.elm?raw';
import mismatch from '../../examples/Mismatch.elm?raw';
import plainPage from '../../examples/Page.html?raw';
import ports from '../../examples/Ports.elm?raw';
import portsPage from '../../examples/Ports.html?raw';
import routes from '../../examples/Routes.elm?raw';
import stopwatch from '../../examples/Stopwatch.elm?raw';
import teas from '../../examples/Teas.elm?raw';
import teasPage from '../../examples/Teas.html?raw';
import todoPage from '../../examples/Todo.html?raw';
import todomvc from '../../../playgrounds/todomvc/Main.elm?raw';
import todoStyle from '../../../playgrounds/todomvc/style.css?raw';
import webgl from '../../../playgrounds/webgl/Main.elm?raw';
import type { Program } from './protocol';

export type Example = { id: string; label: string; program: Program };

export const counterExample: Example = { id: 'counter', label: 'Counter', program: { main: counter, page: plainPage } };

export const examples: Example[] = [
	counterExample,
	{ id: 'todomvc', label: 'TodoMVC', program: { main: todomvc, page: `<style>\n${todoStyle}</style>\n${todoPage}` } },
	{ id: 'teas', label: '1,000 teas', program: { main: teas, page: teasPage } },
	{ id: 'stopwatch', label: 'Stopwatch in SVG', program: { main: stopwatch, page: plainPage } },
	{ id: 'dice', label: 'Random dice', program: { main: dice, page: plainPage } },
	{ id: 'http', label: 'HTTP and JSON', program: { main: http, page: plainPage } },
	{ id: 'routes', label: 'Routes', program: { main: routes, page: plainPage } },
	{ id: 'ports', label: 'Ports to JavaScript', program: { main: ports, page: portsPage } },
	{ id: 'webgl', label: 'WebGL triangle', program: { main: webgl, page: plainPage } },
	{ id: 'mismatch', label: 'A type error', program: { main: mismatch, page: plainPage } },
];
