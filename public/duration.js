/**
 * A non-negative duration in milliseconds, in a unit that keeps the number readable.
 * 1 is "1 ms". 1200 is "1.2 seconds".
 */
export function formatDuration(ms) {
	if (typeof ms !== "number" || !Number.isFinite(ms) || ms < 0) return "";
	if (ms === 0) return "0 ms";
	const steps = [
		{ size: 1e-6, one: "ns", many: "ns" },
		{ size: 1e-3, one: "µs", many: "µs" },
		{ size: 1, one: "ms", many: "ms" },
		{ size: 1e3, one: "second", many: "seconds" },
		{ size: 6e4, one: "minute", many: "minutes" },
		{ size: 3.6e6, one: "hour", many: "hours" },
	];
	let index = 0;
	for (let i = 1; i < steps.length; i++) {
		if (ms >= steps[i].size) index = i;
	}
	for (let guard = 0; guard < steps.length; guard++) {
		const step = steps[index];
		const next = steps[index + 1];
		const rounded = roundMagnitude(ms / step.size);
		const boundary = next ? next.size / step.size : Infinity;
		if (!next || rounded < boundary) {
			const unit = rounded === 1 ? step.one : step.many;
			return `${magnitudeText(rounded)} ${unit}`;
		}
		index += 1;
	}
	return "";
}

function roundMagnitude(value) {
	if (value >= 100) return Math.round(value);
	return Math.round(value * 10) / 10;
}

function magnitudeText(rounded) {
	if (Number.isInteger(rounded)) return String(rounded);
	return rounded.toFixed(1);
}
