import { formatDuration } from "../public/duration.js";
import { highlightHaskell } from "../public/highlight.js";
import { renderSnow } from "../public/snow.js";
import { runStdin } from "../public/wasm-run.js";

/** A pasted or chosen input longer than this is refused. */
export const INPUT_LIMIT = 1_000_000;

export function utf8ByteLength(text) {
	return new TextEncoder().encode(text).length;
}

/** Read a local file. Nothing is uploaded. Over the limit, the text is not returned. */
export async function textFromFile(file) {
	const bytes = new Uint8Array(await file.arrayBuffer());
	if (bytes.length > INPUT_LIMIT) return { ok: false, message: "That file is too large." };
	return { ok: true, text: new TextDecoder().decode(bytes) };
}

export function puzzleHref(year, day) {
	return `https://adventofcode.com/${year}/day/${day}`;
}

export function selectedParts(root) {
	const parts = [];
	for (const node of walk(root)) {
		const part = Number(node.dataset?.part);
		if ((part === 1 || part === 2) && node.checked) parts.push(part);
	}
	return parts.sort((left, right) => left - right);
}

/**
 * Fill the shell for one published day.
 * `view.picked` defaults each compiled part to checked. `view.answers` holds run results.
 */
export function render(doc, catalog, view = {}) {
	const days = Array.isArray(catalog?.days) ? catalog.days : [];
	const index = currentIndex(days, view);
	const day = index < 0 ? null : days[index];
	const title = doc.getElementById("title");
	const yearLabel = doc.getElementById("year-label");
	const prev = doc.getElementById("prev");
	const next = doc.getElementById("next");
	const panel = doc.getElementById("panel");
	const notice = doc.getElementById("notice");
	if (title) title.textContent = day ? `December ${day.day}` : "December";
	if (yearLabel) yearLabel.textContent = day ? String(day.year) : "";
	if (prev) prev.disabled = index <= 0;
	if (next) next.disabled = index < 0 || index >= days.length - 1;
	if (notice) notice.textContent = typeof view.notice === "string" ? view.notice : "";
	if (!panel) return;
	panel.replaceChildren();
	if (!day) {
		const empty = doc.createElement("p");
		empty.textContent = "No day is published yet.";
		panel.append(empty);
		return;
	}
	const columns = doc.createElement("div");
	columns.className = "day-columns";
	columns.append(rail(doc, day, view), work(doc, day, view));
	panel.append(columns);
}

/** Open the still in the shadowbox. A missing picture leaves it closed. */
export function openPictureBox(doc) {
	const source = doc.getElementById("scenario-picture");
	const box = doc.getElementById("picture-box");
	if (!source?.src || !box) return;
	const image = pictureBoxImage(doc, box);
	image.src = source.src;
	image.alt = source.alt || "Picture";
	if (!box.open) box.showModal?.();
}

export async function boot(doc, location = globalThis.location, history = globalThis.history) {
	const response = await fetch("./catalog.json");
	if (!response.ok) throw new Error("The catalog is missing.");
	const catalog = await response.json();
	const view = viewFromLocation(catalog, location);
	let paintGen = 0;
	let stopViz = () => {};
	const paint = async () => {
		const generation = ++paintGen;
		const day = currentDay(catalog, view);
		if (day && (typeof day.solve !== "string" || typeof day.parser !== "string")) {
			try {
				const [solve, parser] = await Promise.all([
					fetch(`./${day.year}/${day.day}/Solve.hs`),
					fetch(`./${day.year}/${day.day}/Parse.hs`),
				]);
				if (!solve.ok || !parser.ok) throw new Error("That day's source is missing.");
				if (generation !== paintGen) return;
				day.solve = await solve.text();
				day.parser = await parser.text();
			} catch (error) {
				if (generation !== paintGen) return;
				view.notice = error instanceof Error ? error.message : "That day's source is missing.";
			}
		}
		if (generation !== paintGen) return;
		stopViz();
		render(doc, catalog, view);
		stopViz = mountVisualization(doc, currentDay(catalog, view), view);
		const params = new URLSearchParams(location.search);
		const shown = currentDay(catalog, view);
		if (shown && history?.replaceState) {
			params.set("year", String(shown.year));
			params.set("day", String(shown.day));
			history.replaceState(null, "", `?${params}`);
		}
	};
	void paint();
	renderSnow(doc);
	doc.getElementById("prev")?.addEventListener("click", () => {
		const days = catalog.days ?? [];
		const index = currentIndex(days, view);
		const next = days[index - 1];
		if (!next) return;
		closePicture(doc);
		view.year = next.year;
		view.day = next.day;
		view.answers = {};
		view.notice = "";
		void paint();
	});
	doc.getElementById("next")?.addEventListener("click", () => {
		const days = catalog.days ?? [];
		const index = currentIndex(days, view);
		const next = days[index + 1];
		if (!next) return;
		closePicture(doc);
		view.year = next.year;
		view.day = next.day;
		view.answers = {};
		view.notice = "";
		void paint();
	});
	doc.getElementById("panel")?.addEventListener("click", (event) => {
		const target = event.target;
		if (target?.closest?.("#picture-magnify")) openPictureBox(doc);
		if (target?.closest?.("#paste-input")) {
			view.pasteOpen = view.pasteOpen !== true;
			void paint().then(() => {
				if (view.pasteOpen) doc.getElementById("input-text")?.focus?.();
			});
			return;
		}
		if (target?.closest?.("#run")) void runSelected(doc, catalog, view, paint);
	});
	doc.getElementById("panel")?.addEventListener("toggle", (event) => {
		if (event.target?.id !== "viz") return;
		view.vizOpen = event.target.open === true;
	});
	doc.getElementById("panel")?.addEventListener("change", async (event) => {
		const target = event.target;
		if (target?.id === "input-file") {
			const file = target.files?.[0];
			if (!file) return;
			const read = await textFromFile(file);
			if (!read.ok) {
				view.notice = read.message;
				void paint();
				return;
			}
			view.input = read.text;
			view.notice = "";
			void paint();
			return;
		}
		if (target?.dataset?.part) {
			const part = Number(target.dataset.part);
			view.picked = { ...view.picked, [part]: target.checked };
			view.notice = "";
			void paint();
		}
	});
	doc.getElementById("panel")?.addEventListener("input", (event) => {
		if (event.target?.id === "input-text") view.input = event.target.value;
	});
	const box = doc.getElementById("picture-box");
	box?.addEventListener("click", (event) => {
		if (event.target === box || event.target?.closest?.("#picture-close")) box.close?.();
	});
	return { catalog, view };
}

async function runSelected(doc, catalog, view, paint) {
	if (view.running) return;
	const day = currentDay(catalog, view);
	const input = doc.getElementById("input-text")?.value ?? view.input ?? "";
	view.input = input;
	const parts = selectedParts(doc.getElementById("panel"));
	if (!day || parts.length === 0) return;
	if (utf8ByteLength(input) > INPUT_LIMIT) {
		view.notice = "That input is too large.";
		await paint();
		return;
	}
	view.running = true;
	view.notice = "Running.";
	view.answers = {};
	await paint();
	const answers = {};
	try {
		for (const part of parts) {
			const response = await fetch(`./${day.year}/${day.day}/part${part}.wasm`);
			if (!response.ok) throw new Error("That part is not published.");
			answers[part] = await runStdin(await response.arrayBuffer(), input);
		}
		view.answers = answers;
		view.notice = parts.some((part) => answers[part]?.ok !== true) ? "The run failed." : "";
	} catch (error) {
		view.answers = answers;
		view.notice = error instanceof Error ? error.message : "The run failed.";
	} finally {
		view.running = false;
		await paint();
	}
}

function rail(doc, day, view) {
	const column = doc.createElement("div");
	column.className = "day-rail";
	if (typeof day.picture === "string" && day.picture.length > 0) column.append(picture(doc, day));
	const choice = doc.createElement("fieldset");
	choice.className = "part-choice";
	const legend = doc.createElement("legend");
	legend.className = "site-input-label";
	legend.textContent = "Parts";
	choice.append(legend);
	const picked = view.picked ?? {};
	for (const part of day.parts ?? []) {
		const label = doc.createElement("label");
		const box = doc.createElement("input");
		box.type = "checkbox";
		box.id = `part-${part}`;
		box.dataset.part = String(part);
		box.checked = picked[part] !== false;
		box.disabled = view.running === true;
		const word = doc.createElement("span");
		word.textContent = `Part ${part}`;
		label.append(box, word);
		choice.append(label);
	}
	column.append(choice);
	return column;
}

function work(doc, day, view) {
	const column = doc.createElement("div");
	column.className = "day-work";
	if (typeof day.title === "string" && day.title.length > 0) {
		const heading = doc.createElement("a");
		heading.id = "puzzle-title";
		heading.className = "puzzle-title";
		heading.href = puzzleHref(day.year, day.day);
		heading.target = "_blank";
		heading.rel = "noreferrer";
		heading.textContent = day.title;
		column.append(heading);
	}
	if (typeof day.viz === "string" && day.viz.length > 0) column.append(vizFold(doc, day, view));
	const source = doc.createElement("div");
	source.className = "source-stack";
	source.append(solveListing(doc, day), parserListing(doc, day), runButton(doc, day, view));
	column.append(source, resultBand(doc, day, view));
	return column;
}

function vizFold(doc, day, view) {
	const fold = doc.createElement("details");
	fold.id = "viz";
	fold.className = "viz-fold";
	fold.open = view.vizOpen === true;
	const summary = doc.createElement("summary");
	summary.textContent = "Visualization";
	const root = doc.createElement("div");
	root.id = "viz-root";
	root.dataset.src = day.viz;
	fold.append(summary, root);
	return fold;
}

function runButton(doc, day, view) {
	const run = doc.createElement("button");
	run.id = "run";
	run.type = "button";
	run.className = view.running ? "action is-working" : "action";
	run.textContent = view.running ? "Running" : "Run";
	run.disabled = view.running === true || selectedFromView(day, view).length === 0;
	return run;
}

function resultBand(doc, day, view) {
	const band = doc.createElement("div");
	band.className = "run-result";
	band.append(inputControls(doc, view), outputWindow(doc, view));
	const answers = answerList(doc, day, view);
	if (answers) band.append(answers);
	return band;
}

function inputControls(doc, view) {
	const block = doc.createElement("div");
	block.className = "input-block";
	const bar = doc.createElement("div");
	bar.className = "input-bar";
	const name = doc.createElement("span");
	name.className = "site-input-label";
	name.textContent = "Input";
	const actions = doc.createElement("div");
	actions.className = "input-actions";
	const browse = doc.createElement("label");
	browse.className = "file-button";
	const browseText = doc.createElement("span");
	browseText.textContent = "Browse";
	const file = doc.createElement("input");
	file.id = "input-file";
	file.className = "file-input";
	file.type = "file";
	file.disabled = view.running === true;
	file.setAttribute("aria-label", "Choose a file");
	browse.append(browseText, file);
	const paste = doc.createElement("button");
	paste.id = "paste-input";
	paste.type = "button";
	paste.className = "paste-toggle";
	paste.textContent = "Paste";
	paste.disabled = view.running === true;
	paste.setAttribute("aria-expanded", view.pasteOpen === true ? "true" : "false");
	actions.append(browse, paste);
	bar.append(name, actions);
	const input = doc.createElement("textarea");
	input.id = "input-text";
	input.className = "site-input";
	input.value = typeof view.input === "string" ? view.input : "";
	input.spellcheck = false;
	input.disabled = view.running === true;
	input.hidden = view.pasteOpen !== true;
	input.setAttribute("aria-label", "Input");
	block.append(bar, input);
	return block;
}

function picture(doc, day) {
	const block = doc.createElement("figure");
	block.className = "scenario";
	const image = doc.createElement("img");
	image.id = "scenario-picture";
	image.alt = `Picture for December ${day.day}`;
	image.src = day.picture;
	const magnify = doc.createElement("button");
	magnify.id = "picture-magnify";
	magnify.type = "button";
	magnify.className = "picture-magnify";
	magnify.setAttribute("aria-label", "Enlarge the picture");
	const mark = doc.createElement("span");
	mark.className = "picture-magnify-mark";
	mark.setAttribute("aria-hidden", "true");
	const icon = doc.createElement("i");
	icon.className = "bi bi-search";
	mark.append(icon);
	magnify.append(image, mark);
	block.append(magnify);
	return block;
}

function answerList(doc, day, view) {
	const list = doc.createElement("div");
	list.id = "answers";
	list.className = "answers";
	const stored = view.answers ?? {};
	for (const part of day.parts ?? []) {
		const result = stored[part];
		if (!result) continue;
		const answer = result.ok === true && typeof result.stdout === "string" ? result.stdout : null;
		const ran = formatDuration(result.ms);
		if (answer === null && ran === "") continue;
		const block = doc.createElement("section");
		block.className = "answer-block";
		const heading = doc.createElement("h2");
		heading.textContent = `Part ${part}`;
		block.append(heading);
		if (answer !== null) {
			const value = doc.createElement("p");
			value.id = `answer-${part}`;
			value.className = "answer-value";
			value.textContent = answer;
			block.append(value);
		}
		if (ran !== "") {
			const time = doc.createElement("p");
			time.id = `answer-time-${part}`;
			time.className = "answer-time";
			time.textContent = ran;
			time.setAttribute("aria-label", `Part ${part} ran in ${ran}`);
			block.append(time);
		}
		list.append(block);
	}
	return list.children.length > 0 ? list : null;
}

function solveListing(doc, day) {
	const card = doc.createElement("section");
	card.className = "stub-card";
	const heading = doc.createElement("h2");
	heading.textContent = "Solve.hs";
	const source = doc.createElement("pre");
	source.id = "solve";
	source.className = "stub-highlight solve-source";
	source.innerHTML = highlightHaskell(day.solve ?? "");
	card.append(heading, source);
	return card;
}

function parserListing(doc, day) {
	const strip = doc.createElement("details");
	strip.className = "parser-strip";
	const summary = doc.createElement("summary");
	summary.textContent = "Parser and types · read only";
	const source = doc.createElement("pre");
	source.id = "parser";
	source.innerHTML = highlightHaskell(day.parser ?? "");
	strip.append(summary, source);
	return strip;
}

function outputWindow(doc, view) {
	const details = doc.createElement("details");
	details.id = "run-output";
	const summary = doc.createElement("summary");
	summary.textContent = "Output";
	const stdout = doc.createElement("pre");
	stdout.id = "run-stdout";
	const stderr = doc.createElement("pre");
	stderr.id = "run-stderr";
	const chunks = Object.values(view.answers ?? {});
	stdout.textContent = chunks.map((result) => (typeof result.stdout === "string" ? result.stdout : "")).filter(Boolean).join("\n");
	stderr.textContent = chunks.map((result) => (typeof result.stderr === "string" ? result.stderr : "")).filter(Boolean).join("\n");
	details.append(summary, stdout, stderr);
	return details;
}

function selectedFromView(day, view) {
	const picked = view.picked ?? {};
	return (day.parts ?? []).filter((part) => picked[part] !== false);
}

function currentDay(catalog, view) {
	const days = catalog?.days ?? [];
	const index = currentIndex(days, view);
	return index < 0 ? null : days[index];
}

/** The catalog is oldest first. A visit with no matching day opens the newest one. */
function currentIndex(days, view) {
	if (days.length === 0) return -1;
	const found = days.findIndex((day) => day.year === Number(view.year) && day.day === Number(view.day));
	return found >= 0 ? found : days.length - 1;
}

function viewFromLocation(catalog, location) {
	const params = new URLSearchParams(location?.search ?? "");
	const year = Number(params.get("year"));
	const day = Number(params.get("day"));
	const known = (catalog.days ?? []).some((entry) => entry.year === year && entry.day === day);
	return {
		year: known ? year : undefined,
		day: known ? day : undefined,
		input: "",
		picked: {},
		answers: {},
		notice: "",
		running: false,
		pasteOpen: false,
		vizOpen: false,
	};
}

/** Load a published visualization into `#viz-root`. Returns a function that stops it. */
export function mountVisualization(doc, day, view) {
	const root = doc.getElementById("viz-root");
	if (!root || typeof day?.viz !== "string" || day.viz.length === 0) return () => {};
	const token = {};
	root.token = token;
	let stop = () => {};
	const input = typeof view?.input === "string" ? view.input : "";
	const parts = selectedFromView(day, view ?? {});
	void import(/* @vite-ignore */ `./${day.viz}`)
		.then((mod) => {
			if (root.token !== token) return;
			const result = mod.mount?.(root, { input, parts });
			if (typeof result === "function") stop = result;
		})
		.catch(() => {
			if (root.token !== token) return;
			root.textContent = "The visualization did not start.";
		});
	return () => {
		root.token = null;
		stop();
	};
}

function pictureBoxImage(doc, box) {
	const found = doc.getElementById("picture-box-image");
	if (found) return found;
	const image = doc.createElement("img");
	image.id = "picture-box-image";
	box.append(image);
	return image;
}

function closePicture(doc) {
	doc.getElementById("picture-box")?.close?.();
}

function walk(node) {
	if (!node || typeof node !== "object") return [];
	// In the browser, children is an HTMLCollection, not an array.
	const children = node.children == null ? [] : Array.from(node.children);
	return [node, ...children.flatMap((child) => walk(child))];
}

if (typeof document !== "undefined" && document.getElementById("panel")) void boot(document);
