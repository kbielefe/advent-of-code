export function renderSnow(doc, matchMedia) {
	const media = matchMedia ?? globalThis.window?.matchMedia?.bind(globalThis.window);
	const snow = doc.getElementById("snow");
	const existing = snow?.childElementCount ?? snow?.children?.length ?? 0;
	if (!snow || !media || media("(prefers-reduced-motion: reduce)").matches || existing > 0) return;
	const rng = seededRandom(42);
	const flakes = [];
	for (let index = 0; index < 30; index += 1) {
		const flake = doc.createElement("i");
		const variant = randomInt(rng, 1, 3);
		flake.className = `snowflake bi bi-snow${variant === 1 ? "" : String(variant)}`;
		flake.style.cssText = [
			`left: ${randomInt(rng, 1, 100)}vw`,
			`animation-delay: ${randomInt(rng, -20, 0)}s`,
			`animation-duration: ${randomInt(rng, 10, 20)}s`,
			`font-size: ${randomInt(rng, 10, 20)}px`,
			`--snowflake-rotation: ${randomFloat(rng, -0.5, 0.5)}turn`,
			`--snowflake-translation: ${randomInt(rng, -20, 20)}vh`,
		].join("; ");
		flakes.push(flake);
	}
	snow.replaceChildren(...flakes);
}

function seededRandom(seed) {
	let value = seed;
	return () => {
		value = (value * 9301 + 49297) % 233280;
		return value / 233280;
	};
}

function randomInt(rng, min, max) {
	return Math.floor(rng() * (max - min + 1)) + min;
}

function randomFloat(rng, min, max) {
	return rng() * (max - min) + min;
}
