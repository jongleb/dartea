import type { APIRoute } from 'astro';
import counter from '../../examples/Counter.elm?raw';
import { build } from '../landing/compiler';

export const GET: APIRoute = () => new Response(build(counter).licence);
