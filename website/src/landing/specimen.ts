const app = document.getElementById('specimen-app');
const summary = document.getElementById('specimen-summary');

if (app && summary) {
	const count = { text: 0, element: 0 };

	new MutationObserver((records) => {
		for (const { type, addedNodes } of records) {
			if (type === 'characterData') count.text += 1;
			if (type === 'childList') count.element += addedNodes.length;
		}
		summary.textContent = `Text writes: ${count.text}. Nodes created: ${count.element}.`;
	}).observe(app, { subtree: true, childList: true, characterData: true });
}
