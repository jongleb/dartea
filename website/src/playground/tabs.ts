export const wireTabs = (list: HTMLElement) => {
	const tabs = [...list.querySelectorAll<HTMLButtonElement>('[role="tab"]')];
	const select = (chosen: HTMLButtonElement) => {
		for (const tab of tabs) {
			const current = tab === chosen;
			tab.setAttribute('aria-selected', String(current));
			tab.tabIndex = current ? 0 : -1;
			document.getElementById(tab.getAttribute('aria-controls') ?? '')?.toggleAttribute('hidden', !current);
		}
	};
	for (const [index, tab] of tabs.entries()) {
		tab.addEventListener('click', () => select(tab));
		tab.addEventListener('keydown', ({ key }) => {
			const step = { ArrowRight: 1, ArrowLeft: -1 }[key];
			const target = step && tabs.at((index + step) % tabs.length);
			if (target) {
				select(target);
				target.focus();
			}
		});
	}
};
