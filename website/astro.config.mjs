// @ts-check
import { defineConfig } from 'astro/config';
import starlight from '@astrojs/starlight';

export default defineConfig({
	site: 'https://jongleb.github.io',
	base: '/dartea',
	server: { headers: { 'Access-Control-Allow-Origin': '*' } },
	vite: { server: { fs: { allow: ['..'] } } },
	integrations: [
		starlight({
			title: 'dartea',
			description: 'An Elm compiler. Modern JavaScript output. No virtual DOM.',
			logo: {
				light: './src/assets/lockup-light.svg',
				dark: './src/assets/lockup-dark.svg',
				replacesTitle: true,
			},
			head: [
				{ tag: 'meta', attrs: { property: 'og:image', content: 'https://jongleb.github.io/dartea/brand/dartea-card.png' } },
				{ tag: 'meta', attrs: { name: 'twitter:card', content: 'summary_large_image' } },
				{ tag: 'meta', attrs: { name: 'twitter:image', content: 'https://jongleb.github.io/dartea/brand/dartea-card.png' } },
				{ tag: 'link', attrs: { rel: 'apple-touch-icon', href: '/dartea/brand/apple-touch-icon.png' } },
			],
			components: {
				Header: './src/components/Header.astro',
				Hero: './src/components/Blank.astro',
			},
			favicon: '/favicon.svg',
			customCss: ['@fontsource-variable/inter', '@fontsource-variable/jetbrains-mono', './src/styles/theme.css'],
			social: [
				{ icon: 'github', label: 'GitHub', href: 'https://github.com/jongleb/dartea' },
				{ icon: 'npm', label: 'npm', href: 'https://www.npmjs.com/package/@dartea/cli' },
			],
			editLink: { baseUrl: 'https://github.com/jongleb/dartea/edit/main/website/' },
			lastUpdated: false,
			expressiveCode: {
				themes: ['github-dark-dimmed', 'github-light'],
				styleOverrides: { borderRadius: '0.6rem' },
			},
			sidebar: [
				{
					label: 'Start here',
					items: [
						{ label: 'Getting started', slug: 'guides/getting-started' },
						{ label: 'Examples', slug: 'guides/examples' },
						{ label: 'Coming from Elm', slug: 'guides/coming-from-elm' },
					],
				},
				{
					label: 'Guides',
					items: [
						{ label: 'Use with Vite', slug: 'guides/vite' },
						{ label: 'Talk to JavaScript', slug: 'guides/javascript' },
						{ label: 'Packages', slug: 'guides/packages' },
					],
				},
				{
					label: 'Reference',
					items: [
						{ label: 'Command line', slug: 'reference/cli' },
						{ label: 'dartea.json', slug: 'reference/dartea-json' },
					],
				},
				{
					label: 'About dartea',
					items: [
						{ label: 'How it works', slug: 'guides/how-it-works' },
						{ label: 'Benchmarks', slug: 'guides/benchmarks' },
					],
				},
			],
		}),
	],
});
