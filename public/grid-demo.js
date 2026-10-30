import { mountGrid, prefersReducedMotion } from "./grid.js";
import { renderSnow } from "./snow.js";

const courtyard = [
	[".", ".", ".", ".", "."],
	[".", "#", "#", "#", "."],
	[".", ".", ".", ".", "."],
	[".", "#", ".", "#", "."],
	[".", ".", ".", ".", "."],
];

const path = [
	[0, 0],
	[0, 1],
	[0, 2],
	[0, 3],
	[0, 4],
	[1, 4],
	[2, 4],
	[2, 3],
	[2, 2],
	[2, 1],
	[2, 0],
	[3, 0],
	[4, 0],
	[4, 1],
	[4, 2],
	[4, 3],
	[4, 4],
];

/** A courtyard walk, not a puzzle. The page plays this sequence. */
export const SAMPLE_FRAMES = path.map(([row, col]) => ({
	cells: courtyard,
	marker: { row, col },
}));

export function boot(doc, options = {}) {
	const matchMedia = options.matchMedia ?? doc.defaultView?.matchMedia?.bind(doc.defaultView);
	renderSnow(doc, matchMedia);
	const root = doc.getElementById("grid");
	if (!root) return null;
	const reduced = options.reducedMotion ?? prefersReducedMotion(matchMedia);
	const timing = {};
	if (options.schedule) timing.schedule = options.schedule;
	if (options.cancel) timing.cancel = options.cancel;
	if (options.intervalMs != null) timing.intervalMs = options.intervalMs;
	return mountGrid(root, {
		document: doc,
		frames: SAMPLE_FRAMES,
		reducedMotion: reduced,
		...timing,
	});
}

if (typeof document !== "undefined") boot(document);
