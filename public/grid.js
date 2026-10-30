/**
 * Shared grid scene for a day's animation.
 * A generated day file imports it with `import { mountGrid } from "/grid.js"`.
 *
 * @typedef {{ row: number, col: number }} GridMarker
 * @typedef {{ cells: string[][], marker?: GridMarker | null }} GridFrame
 */

export function prefersReducedMotion(matchMedia) {
	if (typeof matchMedia !== "function") return false;
	return matchMedia("(prefers-reduced-motion: reduce)").matches === true;
}

/**
 * @param {HTMLElement} root
 * @param {{ frames: GridFrame[], reducedMotion?: boolean, intervalMs?: number, document?: Document, schedule?: (fn: () => void, ms: number) => number, cancel?: (id: number) => void }} options
 */
export function mountGrid(root, options = {}) {
	const doc = options.document ?? root.ownerDocument ?? globalThis.document;
	if (!doc?.createElement) throw new Error("mountGrid needs a document.");
	const frames = normalize(options.frames);
	const reduced =
		options.reducedMotion ??
		prefersReducedMotion(doc.defaultView?.matchMedia?.bind(doc.defaultView));
	const intervalMs = options.intervalMs ?? 700;
	const schedule = options.schedule ?? ((fn, ms) => setTimeout(fn, ms));
	const cancel = options.cancel ?? ((id) => clearTimeout(id));

	const board = doc.createElement("div");
	board.className = "grid-board";
	board.setAttribute("role", "grid");
	board.setAttribute("aria-label", "Grid");
	board.style.gridTemplateColumns = `repeat(${frames[0].cells[0].length}, 2.4rem)`;

	const previous = button(doc, "grid-prev", "Previous frame");
	const play = button(doc, "grid-play", "Play");
	const next = button(doc, "grid-next", "Next frame");
	const controls = doc.createElement("div");
	controls.className = "grid-controls";
	controls.append(previous, play, next);

	const status = doc.createElement("p");
	status.id = "grid-status";
	status.className = "grid-status";
	status.setAttribute("role", "status");

	const scene = doc.createElement("div");
	scene.className = "grid-scene";
	scene.append(board, controls, status);
	root.replaceChildren(scene);

	let index = 0;
	let playing = false;
	let timer = null;

	previous.addEventListener("click", () => step(-1));
	next.addEventListener("click", () => step(1));
	play.addEventListener("click", () => {
		if (playing) pause();
		else start();
	});

	paint();
	if (!reduced && frames.length > 1) start();

	return {
		get index() {
			return index;
		},
		get playing() {
			return playing;
		},
		show,
		step,
		play: start,
		pause,
	};

	function paint() {
		const frame = frames[index];
		board.replaceChildren();
		frame.cells.forEach((row, rowIndex) => {
			row.forEach((label, colIndex) => {
				const cell = doc.createElement("div");
				cell.className = "grid-cell";
				cell.setAttribute("role", "gridcell");
				cell.setAttribute("aria-rowindex", String(rowIndex + 1));
				cell.setAttribute("aria-colindex", String(colIndex + 1));
				cell.textContent = label;
				if (frame.marker && frame.marker.row === rowIndex && frame.marker.col === colIndex) {
					cell.className = "grid-cell is-marked";
					cell.setAttribute("aria-current", "true");
				}
				board.append(cell);
			});
		});
		previous.disabled = index === 0 || playing;
		next.disabled = index === frames.length - 1 || playing;
		play.disabled = frames.length < 2;
		play.textContent = playing ? "Pause" : "Play";
		status.textContent = `Frame ${index + 1} of ${frames.length}`;
	}

	function show(nextIndex) {
		pause();
		index = clamp(nextIndex, 0, frames.length - 1);
		paint();
	}

	function step(delta) {
		show(index + delta);
	}

	function start() {
		if (playing || frames.length < 2) return;
		if (index >= frames.length - 1) index = 0;
		playing = true;
		paint();
		arm();
	}

	function pause() {
		playing = false;
		if (timer != null) cancel(timer);
		timer = null;
		paint();
	}

	function arm() {
		timer = schedule(() => {
			timer = null;
			if (!playing) return;
			if (index >= frames.length - 1) {
				playing = false;
				paint();
				return;
			}
			index += 1;
			paint();
			if (index >= frames.length - 1) {
				playing = false;
				paint();
				return;
			}
			arm();
		}, intervalMs);
	}
}

function button(doc, id, label) {
	const node = doc.createElement("button");
	node.id = id;
	node.type = "button";
	node.className = "action";
	node.textContent = label;
	return node;
}

function clamp(value, min, max) {
	return Math.min(max, Math.max(min, value));
}

function normalize(frames) {
	if (!Array.isArray(frames) || frames.length === 0) {
		throw new Error("A grid sequence needs at least one frame.");
	}
	let rows = 0;
	let cols = 0;
	return frames.map((frame, frameIndex) => {
		const cells = rectangular(frame?.cells, frameIndex);
		if (frameIndex === 0) {
			rows = cells.length;
			cols = cells[0].length;
		} else if (cells.length !== rows || cells[0].length !== cols) {
			throw new Error("Every frame in a sequence has the same shape.");
		}
		return { cells, marker: markerOn(frame?.marker, rows, cols, frameIndex) };
	});
}

function rectangular(cells, frameIndex) {
	if (!Array.isArray(cells) || cells.length === 0 || !Array.isArray(cells[0]) || cells[0].length === 0) {
		throw new Error(`Frame ${frameIndex + 1} needs a rectangular cells array.`);
	}
	const width = cells[0].length;
	return cells.map((row) => {
		if (!Array.isArray(row) || row.length !== width) {
			throw new Error(`Frame ${frameIndex + 1} needs a rectangular cells array.`);
		}
		return row.map((cell) => {
			if (typeof cell !== "string") throw new Error(`Frame ${frameIndex + 1} has a cell that is not text.`);
			return cell;
		});
	});
}

function markerOn(marker, rows, cols, frameIndex) {
	if (marker == null) return null;
	const { row, col } = marker;
	if (!Number.isInteger(row) || !Number.isInteger(col) || row < 0 || col < 0 || row >= rows || col >= cols) {
		throw new Error(`Frame ${frameIndex + 1} has a marker that is not on a cell.`);
	}
	return { row, col };
}
