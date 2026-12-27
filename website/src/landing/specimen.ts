const longest = 5;

const app = document.getElementById('specimen-app');
const writes = document.getElementById('specimen-writes');
const summary = document.getElementById('specimen-summary');

if (app && writes && summary) {
	const count = { text: 0, element: 0 };

	const note = (line: string) => {
		const item = document.createElement('li');
		item.textContent = line;
		writes.prepend(item);
		while (writes.childElementCount > longest) writes.lastElementChild?.remove();
	};

	new MutationObserver((records) => {
		for (const { type, oldValue, target, addedNodes } of records) {
			if (type === 'characterData') {
				count.text += 1;
				note(`text ${oldValue} becomes ${target.textContent}`);
			}
			if (type === 'childList') count.element += addedNodes.length;
		}
		summary.textContent = `Text writes: ${count.text}. Nodes created: ${count.element}.`;
	}).observe(app, { subtree: true, childList: true, characterData: true, characterDataOldValue: true });
}
