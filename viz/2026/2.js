/**
 * Hand-written visualization for 2026 day 2.
 * The workshop and the published page call `mount` when this file exists.
 *
 * @param {ParentNode} root
 * @param {{ input?: string, parts?: number[] }} sample
 * @returns {() => void}
 */

const COLORS = ["r", "o", "y", "g", "b", "v"];
const SORT = ["r", "v", "b", "g", "y", "o"];
const LABEL = { r: "Red", o: "Orange", y: "Yellow", g: "Green", b: "Blue", v: "Violet" };
const PAINT = { r: "#a93226", o: "#e67e22", y: "#d4a017", g: "#2c7744", b: "#1f6f8b", v: "#6c3483" };
const INK = { r: "#fffdf8", o: "#2c2416", y: "#2c2416", g: "#fffdf8", b: "#fffdf8", v: "#fffdf8" };

/** One step forward along the six-color cycle, for part 1 in order or part 2 sorted. */
export function walk(input, part) {
	const raw = [...String(input ?? "").toLowerCase()].filter((color) => COLORS.includes(color));
	const program = part === 2 ? [...raw].sort((left, right) => SORT.indexOf(left) - SORT.indexOf(right)) : raw;
	let at = 0;
	let total = 0;
	const frames = [{ at, total }];
	for (const color of program) {
		let steps = 1;
		let next = (at + 1) % COLORS.length;
		while (COLORS[next] !== color) {
			steps += 1;
			next = (next + 1) % COLORS.length;
		}
		at = next;
		total += steps;
		frames.push({ at, total, steps, color });
	}
	return { program, total, frames };
}

export function mount(root, sample = {}) {
	const reduce = typeof matchMedia === "function" && matchMedia("(prefers-reduced-motion: reduce)").matches;
	const parts = chosenParts(sample.parts);
	let part = parts[0];
	let cursor = 0;
	let timer = 0;

	root.replaceChildren();
	const style = document.createElement("style");
	style.textContent = CSS;
	const stage = document.createElement("div");
	stage.className = "walk";
	root.append(style, stage);
	render();

	return halt;

	function halt() {
		window.clearInterval(timer);
		timer = 0;
	}

	function render() {
		const trip = walk(sample.input, part);
		if (cursor > trip.program.length) cursor = trip.program.length;
		stage.replaceChildren();
		if (trip.program.length === 0) {
			const empty = document.createElement("p");
			empty.className = "walk-empty";
			empty.textContent = "There is nothing to walk yet. Browse or paste input below.";
			stage.append(empty);
			return;
		}
		if (parts.length > 1) stage.append(partSwitch());
		stage.append(wheel(trip), status(trip), queue(trip), controls(trip));
	}

	function partSwitch() {
		const group = document.createElement("div");
		group.className = "walk-parts";
		group.setAttribute("role", "group");
		group.setAttribute("aria-label", "Part");
		for (const choice of parts) {
			const button = document.createElement("button");
			button.type = "button";
			button.className = "walk-part";
			button.textContent = `Part ${choice}`;
			button.setAttribute("aria-pressed", choice === part ? "true" : "false");
			button.addEventListener("click", () => {
				if (choice === part) return;
				part = choice;
				cursor = 0;
				halt();
				render();
			});
			group.append(button);
		}
		return group;
	}

	function wheel(trip) {
		const frame = trip.frames[cursor];
		const svg = document.createElementNS("http://www.w3.org/2000/svg", "svg");
		svg.setAttribute("viewBox", "0 0 360 360");
		svg.setAttribute("class", "walk-wheel");
		svg.setAttribute("aria-hidden", "true");
		const track = document.createElementNS("http://www.w3.org/2000/svg", "circle");
		track.setAttribute("cx", "180");
		track.setAttribute("cy", "180");
		track.setAttribute("r", "112");
		track.setAttribute("class", "walk-track");
		svg.append(track);
		COLORS.forEach((color, index) => {
			const { x, y } = spot(index, 112);
			const bead = document.createElementNS("http://www.w3.org/2000/svg", "circle");
			bead.setAttribute("cx", String(x));
			bead.setAttribute("cy", String(y));
			bead.setAttribute("r", index === frame.at ? "28" : "24");
			bead.setAttribute("fill", PAINT[color]);
			if (index === frame.at) bead.setAttribute("stroke", "#f1c40f");
			if (index === frame.at) bead.setAttribute("stroke-width", "4");
			svg.append(bead);
			const letter = document.createElementNS("http://www.w3.org/2000/svg", "text");
			letter.setAttribute("x", String(x));
			letter.setAttribute("y", String(y + 6));
			letter.setAttribute("text-anchor", "middle");
			letter.setAttribute("fill", INK[color]);
			letter.setAttribute("class", "walk-letter");
			letter.textContent = color.toUpperCase();
			svg.append(letter);
		});
		const tokenAt = spot(frame.at, 154);
		const token = document.createElementNS("http://www.w3.org/2000/svg", "circle");
		token.setAttribute("cx", String(tokenAt.x));
		token.setAttribute("cy", String(tokenAt.y));
		token.setAttribute("r", "8");
		token.setAttribute("fill", "#f1c40f");
		token.setAttribute("stroke", "#a93226");
		token.setAttribute("stroke-width", "3");
		svg.append(token);
		return svg;
	}

	function status(trip) {
		const frame = trip.frames[cursor];
		const line = document.createElement("p");
		line.className = "walk-status";
		const count = document.createElement("span");
		count.className = "walk-count";
		count.textContent = String(frame.total);
		const unit = document.createElement("span");
		unit.textContent = frame.total === 1 ? " step" : " steps";
		const where = document.createElement("span");
		where.className = "walk-where";
		const landed = COLORS[frame.at];
		where.textContent = `Part ${part} · on ${LABEL[landed]}`;
		line.append(count, unit, where);
		return line;
	}

	function queue(trip) {
		const list = document.createElement("ol");
		list.className = "walk-queue";
		list.setAttribute("aria-label", "Colors in this walk");
		const start = Math.max(0, Math.min(cursor, trip.program.length - 12));
		const end = Math.min(trip.program.length, start + 12);
		for (let index = start; index < end; index += 1) {
			const color = trip.program[index];
			const item = document.createElement("li");
			item.style.background = PAINT[color];
			item.style.color = INK[color];
			if (index < cursor) item.className = "is-done";
			if (index === cursor) item.className = "is-next";
			item.textContent = color.toUpperCase();
			list.append(item);
		}
		return list;
	}

	function controls(trip) {
		const bar = document.createElement("div");
		bar.className = "walk-controls";
		const buttons = document.createElement("div");
		buttons.className = "walk-buttons";
		buttons.append(stepButton("Previous", -1, trip), playButton(trip), stepButton("Next", 1, trip));
		bar.append(buttons);
		const range = document.createElement("input");
		range.type = "range";
		range.min = "0";
		range.max = String(trip.program.length);
		range.value = String(cursor);
		range.setAttribute("aria-label", "Instruction");
		range.addEventListener("input", () => {
			halt();
			cursor = Number(range.value);
			render();
		});
		bar.append(range);
		return bar;
	}

	function stepButton(label, delta, trip) {
		const button = document.createElement("button");
		button.type = "button";
		button.className = "walk-step";
		button.textContent = label;
		const next = cursor + delta;
		button.disabled = next < 0 || next > trip.program.length;
		button.addEventListener("click", () => {
			halt();
			cursor = next;
			render();
		});
		return button;
	}

	function playButton(trip) {
		const button = document.createElement("button");
		button.type = "button";
		button.className = "walk-play";
		const playing = timer !== 0;
		button.textContent = playing ? "Pause" : "Play";
		button.disabled = cursor >= trip.program.length && !playing;
		button.addEventListener("click", () => {
			if (timer !== 0) {
				halt();
				render();
				return;
			}
			if (reduce) {
				cursor = Math.min(trip.program.length, cursor + 1);
				render();
				return;
			}
			timer = window.setInterval(() => {
				if (cursor >= trip.program.length) {
					halt();
					render();
					return;
				}
				cursor += 1;
				render();
			}, 45);
			render();
		});
		return button;
	}
}

function chosenParts(parts) {
	const list = [];
	for (const part of Array.isArray(parts) ? parts : []) {
		if ((part === 1 || part === 2) && !list.includes(part)) list.push(part);
	}
	return list.length > 0 ? list : [1];
}

function spot(index, radius) {
	const angle = (-Math.PI / 2) + (index * Math.PI) / 3;
	return { x: 180 + Math.cos(angle) * radius, y: 180 + Math.sin(angle) * radius };
}

const CSS = `
.walk { display: flex; flex-direction: column; align-items: center; gap: 0.85rem; }
.walk-empty { margin: 0; color: var(--color-muted, #6b5e4e); font-family: var(--font-reading, Inter, sans-serif); font-size: 1rem; font-weight: 600; }
.walk-parts, .walk-buttons { display: flex; flex-wrap: wrap; align-items: center; justify-content: center; gap: 0.5rem; }
.walk-controls { display: flex; flex-direction: column; align-items: stretch; gap: 0.75rem; width: min(100%, 28rem); }
.walk-part, .walk-step, .walk-play {
  appearance: none; min-height: 2.75rem; margin: 0; padding: 0.4rem 0.9rem;
  border: 2px solid var(--color-christmas-green, #2c7744); border-radius: 999px;
  background: #fff; color: var(--color-christmas-green, #2c7744);
  font-family: var(--font-reading, Inter, sans-serif); font-size: 0.875rem; font-weight: 600; line-height: 1.2; cursor: pointer;
}
.walk-part[aria-pressed="true"], .walk-play { background: var(--color-christmas-green, #2c7744); color: #fff; }
.walk-part:focus-visible, .walk-step:focus-visible, .walk-play:focus-visible, .walk-controls input:focus-visible {
  outline: 2px solid var(--color-christmas-gold, #f1c40f); outline-offset: 3px;
}
.walk-step:disabled, .walk-play:disabled { opacity: 0.45; cursor: not-allowed; }
.walk-wheel { width: min(100%, 22rem); height: auto; }
.walk-track { fill: none; stroke: var(--color-line, #eadcc0); stroke-width: 8; }
.walk-letter { font-family: var(--font-reading, Inter, sans-serif); font-size: 16px; font-weight: 600; }
.walk-status { display: flex; flex-wrap: wrap; align-items: baseline; justify-content: center; gap: 0.35rem 0.75rem; margin: 0; color: var(--color-ink, #2c2416); font-family: var(--font-reading, Inter, sans-serif); }
.walk-count { font-size: 1.5rem; font-weight: 600; font-variant-numeric: tabular-nums; letter-spacing: -0.03em; }
.walk-where { color: var(--color-muted, #6b5e4e); font-size: 0.875rem; font-weight: 600; }
.walk-queue { display: flex; flex-wrap: wrap; justify-content: center; gap: 0.35rem; margin: 0; padding: 0; list-style: none; }
.walk-queue li { display: grid; place-items: center; width: 1.75rem; height: 1.75rem; border-radius: 0.45rem; font-family: var(--font-reading, Inter, sans-serif); font-size: 0.75rem; font-weight: 600; }
.walk-queue li.is-done { opacity: 0.38; }
.walk-queue li.is-next { outline: 2px solid var(--color-christmas-gold, #f1c40f); outline-offset: 2px; }
.walk-controls input[type="range"] { width: 100%; min-width: 0; margin: 0; accent-color: var(--color-christmas-green, #2c7744); }
@media (prefers-reduced-motion: reduce) {
  .walk-wheel { scroll-behavior: auto; }
}
`;
