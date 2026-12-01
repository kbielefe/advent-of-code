import { executeBench } from "./bench.js";
import { guessPanel } from "./guesses.js";
import { highlightHaskell } from "./highlight.js";
import { scratchPane, withScratchExamples } from "./scratch.js";
import { renderSnow } from "./snow.js";
import { runStdin } from "./wasm-run.js";

export function needsSession(result) {
	return result?.ok === false && result.reason === "no-session";
}

export function needsKey(result) {
	return result?.ok === false && result.reason === "no-key";
}

export async function runDownload(io, prompt, target) {
	const first = await io.download(target);
	if (!needsSession(first)) return first;

	prompt.open();
	try {
		while (true) {
			const entered = await prompt.entry();
			if (entered === null) return { ok: false, reason: "cancelled" };
			const saved = await io.saveSession(entered);
			if (!saved.ok) {
				prompt.showError(saved.message ?? "That session cookie was refused.");
				continue;
			}
			return await io.download(target);
		}
	} finally {
		prompt.close();
	}
}

export function formatClock(ms) {
	const total = Math.max(0, Math.floor(ms / 1000));
	const minutes = Math.floor(total / 60);
	const seconds = total % 60;
	return `${minutes}:${String(seconds).padStart(2, "0")}`;
}

/** How much thinking stays on the page. Older text scrolls off the top of the box. */
export const THINKING_LIMIT = 12_000;

/** The status line for one scaffold update. The clock stays on the notice beside it. */
export function scaffoldLabel(update, previous = "Asking the model") {
	const stage = stageLabel(update?.stage);
	if (update?.phase === "connected") return stage ? `Waiting for ${stage}` : "Waiting for the model";
	if (update?.phase === "thinking") return stage ? `Thinking about ${stage}` : "Thinking";
	if (update?.phase === "writing") return stage ? `Writing ${stage}` : "Writing the scaffold";
	return previous;
}

function stageLabel(stage) {
	if (stage === "stubs") return "the stubs";
	if (stage === "tests") return "the tests";
	if (stage === "drawing") return "the visualization";
	if (stage === "picture") return "the picture";
	return "";
}

/** Characters written so far, for the notice. Empty unless the model is writing. */
export function scaffoldCount(update) {
	if (update?.phase !== "writing") return "";
	const written = Number(update.written) || 0;
	return written > 0 ? `${written.toLocaleString("en-US")} characters` : "";
}

export const THINKING_STAGES = ["stubs", "tests", "drawing", "picture"];

export function emptyThinking() {
	return { stubs: "", tests: "", drawing: "", picture: "" };
}

/** Add one thinking chunk to that stage's own trace. Other stages stay as they are. */
export function noteThinking(traces, update) {
	const stage = update?.stage;
	if (!THINKING_STAGES.includes(stage)) return traces ?? emptyThinking();
	if (typeof update?.thinking !== "string" || update.thinking === "") return traces ?? emptyThinking();
	const current = traces ?? emptyThinking();
	const full = `${current[stage] ?? ""}${update.thinking}`;
	return {
		...current,
		[stage]: full.length > THINKING_LIMIT ? full.slice(-THINKING_LIMIT) : full,
	};
}

const COLLAPSIBLE_THINKING = new Set(["stubs", "tests"]);

/** Paint the four traces. A running stage stays visible, with its stop control, before any thinking arrives. */
export function paintStageThinking(doc, traces, active, running = []) {
	const current = traces ?? emptyThinking();
	const live = Array.isArray(running) ? running : [];
	for (const stage of THINKING_STAGES) {
		const text = typeof current[stage] === "string" ? current[stage] : "";
		const section = doc.getElementById?.(`scaffold-stage-${stage}`);
		const going = live.includes(stage);
		const shown = text !== "" || going;
		if (section) {
			section.hidden = !shown;
			section.classList?.toggle?.("is-active", stage === active && shown);
			const stop = section.querySelector?.("[data-stop]");
			if (stop) stop.hidden = !going;
			if (COLLAPSIBLE_THINKING.has(stage)) syncThinkingOpen(section, shown, stage === active && shown);
		}
		paintThinking(doc.getElementById?.(`scaffold-thinking-${stage}`), text);
	}
}

/**
 * Stubs and tests open when that stage starts thinking.
 * A region the user closed, or one that already finished, stays closed until the trace is cleared.
 */
function syncThinkingOpen(section, hasText, live) {
	if (!hasText) {
		section.open = false;
		if (section.dataset) section.dataset.thinkingLive = "";
		return;
	}
	if (!live || section.dataset?.thinkingLive === "live") return;
	if (section.dataset) section.dataset.thinkingLive = "live";
	section.open = true;
}

/** Close stubs or tests once that stage has finished. Later tokens do not open it again. */
export function collapseThinkingStage(doc, stage) {
	if (!COLLAPSIBLE_THINKING.has(stage)) return;
	const section = doc.getElementById?.(`scaffold-stage-${stage}`);
	if (!section) return;
	section.open = false;
	if (section.dataset) section.dataset.thinkingLive = "live";
}

/** Show the model's thinking. A long trace keeps the newest part. */
export function paintThinking(box, text) {
	if (!box) return;
	const full = typeof text === "string" ? text : "";
	const shown = full.length > THINKING_LIMIT ? full.slice(-THINKING_LIMIT) : full;
	box.hidden = shown === "";
	box.textContent = shown;
	if (shown !== "" && typeof box.scrollTop === "number") box.scrollTop = box.scrollHeight || 0;
}

/** Read a scaffold response. JSON is a finished result. An event stream reports updates, then each stage, then the result. */
export async function readScaffoldResponse(response, onUpdate, onStage) {
	const type = response.headers.get("content-type") ?? "";
	if (!type.includes("text/event-stream")) {
		const payload = await response.json();
		if (!response.ok && payload?.ok !== false) {
			return { ok: false, message: payload?.message ?? "The request failed." };
		}
		return payload;
	}
	const reader = response.body?.getReader();
	if (!reader) return { ok: false, message: "The scaffold was not prepared." };
	const decoder = new TextDecoder();
	let buffer = "";
	let result = null;
	const take = (event, data) => {
		if (event === "update") onUpdate?.(data);
		else if (event === "stage") onStage?.(data);
		else if (event === "result") result = data;
	};
	while (true) {
		const next = await reader.read();
		if (next.done) break;
		buffer += decoder.decode(next.value, { stream: true });
		buffer = takeScaffoldSse(buffer, take);
	}
	buffer += decoder.decode();
	if (buffer.trim() !== "") takeScaffoldSse(`${buffer}\n\n`, take);
	return result ?? { ok: false, message: "The scaffold was not prepared." };
}

function takeScaffoldSse(buffer, onEvent) {
	let text = buffer;
	let held = "";
	if (text.endsWith("\r")) {
		held = "\r";
		text = text.slice(0, -1);
	}
	text = text.replace(/\r\n/g, "\n");
	const parts = text.split("\n\n");
	const rest = (parts.pop() ?? "") + held;
	for (const part of parts) {
		if (part.trim() === "" || part.startsWith(":")) continue;
		let event = "message";
		const dataLines = [];
		for (const line of part.split("\n")) {
			if (line.startsWith("event:")) event = line.slice(6).trim();
			else if (line.startsWith("data:")) dataLines.push(line.slice(5).replace(/^ /, ""));
		}
		if (dataLines.length === 0) continue;
		onEvent(event, JSON.parse(dataLines.join("\n")));
	}
	return rest;
}

/** Show the scaffold wait. Later calls with the same notice only move the clock. */
export function paintWait(doc, notice, label, elapsedMs, detail = "") {
	notice.dataset.hold = "scaffold";
	notice.classList.add("is-working");
	notice.classList.remove("quiet");
	notice.setAttribute("aria-live", "off");
	notice.setAttribute("aria-busy", "true");
	let copy = notice.querySelector(".notice-copy");
	let clock = notice.querySelector(".notice-clock");
	let count = notice.querySelector(".notice-count");
	if (!copy || !clock || !count || !notice.querySelector(".notice-rule")) {
		copy = doc.createElement("span");
		copy.className = "notice-copy";
		copy.setAttribute("role", "status");
		clock = doc.createElement("span");
		clock.className = "notice-clock";
		clock.setAttribute("aria-hidden", "true");
		count = doc.createElement("span");
		count.className = "notice-count";
		count.setAttribute("aria-hidden", "true");
		const rule = doc.createElement("span");
		rule.className = "notice-rule";
		rule.setAttribute("aria-hidden", "true");
		notice.replaceChildren(copy, clock, count, rule);
	}
	copy.textContent = label;
	clock.textContent = formatClock(elapsedMs);
	count.textContent = detail;
	count.hidden = detail === "";
}

export async function runScaffold(io, prompt) {
	const attempt = async () => {
		prompt.onAttempt?.();
		return io.scaffold(
			(update) => prompt.onUpdate?.(update),
			(stage) => prompt.onStage?.(stage),
		);
	};
	const first = await attempt();
	if (!needsKey(first)) return first;

	prompt.open();
	try {
		while (true) {
			const entered = await prompt.entry();
			if (entered === null) return { ok: false, reason: "cancelled" };
			const saved = await io.saveKey(entered);
			if (!saved.ok) {
				prompt.showError(saved.message ?? "The xAI key was refused.");
				continue;
			}
			return await attempt();
		}
	} finally {
		prompt.close();
	}
}

export function render(doc, state, session = {}) {
	doc.getElementById("title").textContent = `December ${state.day}`;
	doc.getElementById("year-label").textContent = String(state.year);
	const note = doc.getElementById("note");
	note.textContent = state.locked ? `Unlocks ${state.unlocksAt}` : "";
	note.hidden = note.textContent === "";

	const running = session.running === true;
	const prev = doc.getElementById("prev");
	const next = doc.getElementById("next");
	prev.disabled = running || state.prev === null;
	next.disabled = running || state.next === null;
	prev.dataset.year = state.prev ? String(state.prev.year) : "";
	prev.dataset.day = state.prev ? String(state.prev.day) : "";
	next.dataset.year = state.next ? String(state.next.year) : "";
	next.dataset.day = state.next ? String(state.next.day) : "";

	const scaffold = !state.locked && state.scaffold?.parts?.length ? state.scaffold : null;
	parkRun(doc);
	const run = doc.getElementById("run");
	if (run) {
		run.hidden = true;
		run.disabled = running;
		run.textContent = running ? "Compiling" : "Compile and run";
	}
	const main = doc.querySelector?.("main");
	if (main?.classList) {
		main.classList.toggle("bench-open", !state.locked);
		main.classList.toggle("is-scaffolding", session.scaffolding === true);
		main.classList.toggle("is-picturing", session.picturing === true);
	}

	const panel = doc.getElementById("panel");
	const keptParser = parserChrome(panel);
	const hoogle = readHoogle(doc);
	panel.className = state.locked ? "card" : "bench-panel";
	parkDrawing(doc);
	panel.replaceChildren();
	if (state.locked) {
		const countdown = doc.createElement("p");
		countdown.id = "countdown";
		const left = Date.parse(state.unlocksAt) - Date.parse(state.now);
		countdown.textContent = left > 0 ? `Unlocks in ${formatRemaining(left)}` : "Unlocks soon";
		panel.append(countdown);
	} else {
		panel.append(dayPage(doc, state, session, scaffold, running));
		restoreParserChrome(panel, keptParser);
		restoreHoogle(doc, hoogle);
	}

	if (session.keepNotice !== true) {
		const notice = doc.getElementById("notice");
		notice.textContent = state.throttle ? `${state.throttle.timeLeft} left before the next request.` : "";
	}
	if (typeof session.onDrawing === "function") {
		session.onDrawing(drawingSource(session.review, state.scaffold?.drawing));
	}
	syncPictureBox(doc);
}

export function createSessionPrompt(doc) {
	const dialog = doc.getElementById("session-dialog");
	const input = doc.getElementById("session-input");
	const form = doc.getElementById("session-form");
	const error = doc.getElementById("session-error");
	const cancel = doc.getElementById("session-cancel");

	cancel.addEventListener("click", () => {
		dialog.close();
	});

	return {
		open() {
			input.value = "";
			error.textContent = "";
			dialog.showModal();
			input.focus();
		},
		showError(message) {
			error.textContent = message;
			input.focus();
		},
		entry() {
			return new Promise((resolve) => {
				const onSubmit = (event) => {
					event.preventDefault();
					cleanup();
					resolve(input.value);
				};
				const onClose = () => {
					cleanup();
					resolve(null);
				};
				const cleanup = () => {
					form.removeEventListener("submit", onSubmit);
					dialog.removeEventListener("close", onClose);
				};
				form.addEventListener("submit", onSubmit);
				dialog.addEventListener("close", onClose);
			});
		},
		close() {
			if (dialog.open) dialog.close();
		},
	};
}

export function createKeyPrompt(doc) {
	const dialog = doc.getElementById("key-dialog");
	const input = doc.getElementById("key-input");
	const form = doc.getElementById("key-form");
	const error = doc.getElementById("key-error");
	const cancel = doc.getElementById("key-cancel");

	cancel.addEventListener("click", () => {
		dialog.close();
	});

	return {
		open() {
			input.value = "";
			error.textContent = "";
			dialog.showModal();
			input.focus();
		},
		showError(message) {
			error.textContent = message;
			input.focus();
		},
		entry() {
			return new Promise((resolve) => {
				const onSubmit = (event) => {
					event.preventDefault();
					cleanup();
					resolve(input.value);
				};
				const onClose = () => {
					cleanup();
					resolve(null);
				};
				const cleanup = () => {
					form.removeEventListener("submit", onSubmit);
					dialog.removeEventListener("close", onClose);
				};
				form.addEventListener("submit", onSubmit);
				dialog.addEventListener("close", onClose);
			});
		},
		close() {
			if (dialog.open) dialog.close();
		},
	};
}

export function describeResult(result) {
	if (result.ok) return "";
	if (result.reason === "cancelled") return "";
	if (result.reason === "throttled") return `${result.timeLeft} left before the next request.`;
	if (result.reason === "locked") return `This day unlocks at ${result.unlocksAt}.`;
	if (result.reason === "part-2-needs-part-1") return "Download part 1 first.";
	if (result.reason === "http") return `The download failed (${result.status}). Nothing was saved.`;
	if (result.reason === "network") return result.message;
	if (result.reason === "cached") return "";
	return result.message ?? "";
}

function pictureRedoDisabled(session) {
	return session.picturing === true || session.scaffolding === true || session.accepting === true || session.running === true;
}

function scenarioPicture(doc, picture) {
	const block = doc.createElement("div");
	block.className = "scenario";
	const hasPicture = typeof picture === "string" && picture.length > 0;
	const image = doc.createElement("img");
	if (hasPicture) {
		image.id = "scenario-picture";
		image.alt = "Scenario picture";
		image.src = pictureSrc(picture);
	} else {
		image.id = "scenario-placeholder";
		image.alt = "Elves preparing a puzzle";
		image.src = "/scenario-placeholder.jpg";
	}
	const magnify = doc.createElement("button");
	magnify.id = "picture-magnify";
	magnify.type = "button";
	magnify.className = "picture-magnify";
	magnify.setAttribute?.("aria-label", "Enlarge the picture");
	const mark = doc.createElement("span");
	mark.className = "picture-magnify-mark";
	mark.setAttribute?.("aria-hidden", "true");
	const icon = doc.createElement("i");
	icon.className = "bi bi-search";
	mark.append(icon);
	magnify.append(image, mark);
	block.append(magnify);
	return block;
}

/** Open the scenario still in the shadowbox. A missing picture leaves it closed. */
export function openPictureBox(doc) {
	const source = pictureSource(doc);
	const box = doc.getElementById("picture-box");
	if (!source || !box || !source.src) return;
	const image = pictureBoxImage(doc, box);
	image.src = source.src;
	image.alt = source.alt || "Scenario picture";
	if (!box.open) box.showModal?.();
}

function pictureBoxImage(doc, box) {
	const found = doc.getElementById("picture-box-image");
	if (found) return found;
	const image = doc.createElement("img");
	image.id = "picture-box-image";
	box.append(image);
	return image;
}

/** Keep an open shadowbox on the current still. Close it when the still is gone. */
export function syncPictureBox(doc) {
	const box = doc.getElementById("picture-box");
	if (!box?.open) return;
	const source = pictureSource(doc);
	const image = doc.getElementById("picture-box-image");
	if (!source || !image || !source.src) {
		box.close?.();
		return;
	}
	if (image.src !== source.src) image.src = source.src;
	image.alt = source.alt || "Scenario picture";
}

function pictureSource(doc) {
	return doc.getElementById("scenario-picture") ?? doc.getElementById("scenario-placeholder");
}

function pictureButton(doc, hasPicture, redo) {
	const button = doc.createElement("button");
	button.id = "picture-redo";
	button.type = "button";
	button.className = redo.rail ? "rail-item" : redo.busy ? "action is-working" : "action";
	button.dataset.picture = "redo";
	button.disabled = redo.disabled === true;
	button.textContent = pictureLabel(hasPicture, redo.busy === true);
	if (redo.busy) button.setAttribute?.("aria-busy", "true");
	return button;
}

function visualizationPane(doc, source) {
	const pane = doc.createElement("section");
	pane.id = "viz-pane";
	pane.className = "viz-pane";
	pane.append(drawingSlot(doc));
	if (source === "") {
		const empty = doc.createElement("p");
		empty.className = "viz-empty";
		empty.textContent = "This day has no visualization yet.";
		pane.append(empty);
	}
	return pane;
}

export function pictureSrc(picture) {
	const mime = typeof picture === "string" && picture.startsWith("/9j/") ? "image/jpeg" : "image/png";
	return `data:${mime};base64,${picture}`;
}

/** The name after "Day N:" in the part 1 article. Part 2's heading is not a day name. */
export function puzzleTitle(html) {
	if (typeof html !== "string") return "";
	const match = /<h2\b[^>]*>([\s\S]*?)<\/h2>/i.exec(html);
	if (!match) return "";
	const text = decodeTitle(match[1].replace(/<[^>]+>/g, " ")).replace(/\s+/g, " ").trim();
	const named = /Day\s+\d+\s*:\s*(.+)$/i.exec(text.replace(/^---\s*/, "").replace(/\s*---$/, "").trim());
	if (!named) return "";
	return named[1].replace(/\s*---$/, "").trim();
}

function decodeTitle(value) {
	return value
		.replace(/&nbsp;/gi, " ")
		.replace(/&quot;/gi, '"')
		.replace(/&#39;|&apos;/gi, "'")
		.replace(/&lt;/gi, "<")
		.replace(/&gt;/gi, ">")
		.replace(/&amp;/gi, "&");
}

function pictureLabel(hasPicture, busy) {
	if (busy) return hasPicture ? "Regenerating" : "Making the picture";
	return hasPicture ? "Regenerate picture" : "Make the picture";
}

function dayPage(doc, state, session, scaffold, running) {
	const columns = doc.createElement("div");
	columns.className = "day-columns";
	const rail = doc.createElement("aside");
	rail.className = "day-rail";
	const work = doc.createElement("div");
	work.className = "day-work";
	const hasPicture = typeof state.picture === "string" && state.picture.length > 0;
	const pictureRedo = {
		busy: session.picturing === true,
		disabled: pictureRedoDisabled(session),
	};
	const picture = state.part1 !== null ? scenarioPicture(doc, state.picture) : null;
	if (picture) rail.append(picture);
	const title = puzzleTitle(state.part1Html);
	if (title !== "") {
		const heading = doc.createElement("h2");
		heading.id = "puzzle-title";
		heading.className = "puzzle-title";
		heading.textContent = title;
		work.append(heading);
	}

	if (!scaffold) {
		const actions = railActions(doc);
		for (const button of downloadButtons(doc, state, running)) actions.append(button);
		if (state.part1 !== null) actions.append(scaffoldButton(doc, session.scaffolding === true, false));
		if (picture) actions.append(pictureButton(doc, hasPicture, pictureRedo));
		if (actions.children.length > 0) rail.append(actions);
		if (session.review) work.append(renderReview(doc, session.review, session.accepting === true, session.feedback ?? ""));
		if (session.scaffolding !== true) {
			const reading = puzzleReading(doc, state, null);
			if (reading) work.append(reading);
			if (state.input != null) work.append(inputReading(doc, state.input));
			const empty = doc.createElement("p");
			empty.id = "no-scaffold";
			empty.textContent = "This day has no scaffold yet, so there is nothing to edit.";
			work.append(empty);
		}
		columns.append(rail, work);
		return columns;
	}

	const part = selectedPart(scaffold, session);
	const view = session.view === "drawing" ? "drawing" : "part";
	rail.append(partTabs(doc, scaffold, part, running, view));
	rail.append(hoogleSearch(doc));
	const actions = railActions(doc);
	for (const button of downloadButtons(doc, state, running)) actions.append(button);
	actions.append(scaffoldButton(doc, session.scaffolding === true, true));
	if (picture) actions.append(pictureButton(doc, hasPicture, { ...pictureRedo, rail: true }));
	rail.append(actions);
	if (view === "drawing") {
		work.append(visualizationPane(doc, drawingSource(session.review, state.scaffold?.drawing)));
	} else {
		work.append(solveCard(doc, scaffold, session, part));
	}
	const reading = puzzleReading(doc, state, part, "description");
	if (reading) work.append(reading);
	work.append(parserStrip(doc, scaffold.parser));
	if (session.review) work.append(renderReview(doc, session.review, session.accepting === true, session.feedback ?? ""));
	const cases = doc.createElement("aside");
	cases.className = "day-cases";
	cases.append(casePane(doc, scaffold, session, part, state.input ?? null, state));
	columns.append(rail, work, cases);
	return columns;
}

function railActions(doc) {
	const actions = doc.createElement("div");
	actions.className = "rail-actions";
	return actions;
}

/** A Hoogle query under the day menu. The form opens the result in a new window. */
function hoogleSearch(doc) {
	const form = doc.createElement("form");
	form.className = "hoogle-search";
	form.action = "https://hoogle.haskell.org/";
	form.method = "get";
	form.target = "_blank";
	form.rel = "noopener noreferrer";
	const field = doc.createElement("input");
	field.id = "hoogle";
	field.name = "hoogle";
	field.type = "search";
	field.placeholder = "Hoogle";
	field.required = true;
	field.autocomplete = "off";
	field.spellcheck = false;
	field.setAttribute?.("aria-label", "Search Hoogle");
	const button = doc.createElement("button");
	button.type = "submit";
	button.setAttribute?.("aria-label", "Search Hoogle");
	const icon = doc.createElement("i");
	icon.className = "bi bi-search";
	icon.setAttribute?.("aria-hidden", "true");
	button.append(icon);
	form.append(field, button);
	return form;
}

function readHoogle(doc) {
	const field = doc.getElementById("hoogle");
	if (!field) return null;
	return {
		value: typeof field.value === "string" ? field.value : "",
		focused: doc.activeElement === field,
		start: field.selectionStart,
		end: field.selectionEnd,
	};
}

function restoreHoogle(doc, draft) {
	if (!draft) return;
	const field = doc.getElementById("hoogle");
	if (!field) return;
	if (draft.value !== "") field.value = draft.value;
	if (!draft.focused || typeof field.focus !== "function") return;
	field.focus();
	if (typeof draft.start !== "number" || typeof draft.end !== "number") return;
	field.selectionStart = draft.start;
	field.selectionEnd = draft.end;
}

function downloadButtons(doc, state, running) {
	const buttons = [];
	if (state.canDownloadPart1) buttons.push(action(doc, "Download part 1", "page", 1));
	if (state.canDownloadPart2) buttons.push(action(doc, "Download part 2", "page", 2));
	if (state.canDownloadInput) buttons.push(action(doc, "Download input", "input"));
	for (const button of buttons) button.disabled = running;
	return buttons;
}

function solveCard(doc, scaffold, session, part) {
	const running = session.running === true;
	const shared = typeof scaffold.solve === "string";
	const stub = shared
		? (typeof session.solve === "string" ? session.solve : scaffold.solve)
		: (session.stubs?.[part] ?? scaffold.parts.find((item) => item.part === part)?.stub ?? "");
	const stubCard = doc.createElement("section");
	stubCard.className = "stub-card is-focus";
	const head = doc.createElement("div");
	head.className = "stub-head";
	const stubHeading = doc.createElement("h2");
	stubHeading.textContent = shared ? "Solve.hs" : "Stub";
	head.append(stubHeading);
	const run = doc.getElementById("run");
	if (run) {
		run.hidden = false;
		run.disabled = running || session.scaffolding === true || session.accepting === true || session.picturing === true;
		run.textContent = running ? "Compiling" : "Compile and run";
		run.className = running ? "action is-working" : "action";
		if (running) run.setAttribute?.("aria-busy", "true");
		else run.removeAttribute?.("aria-busy");
		head.append(run);
	}
	const editor = doc.createElement("div");
	editor.className = "stub-editor";
	const highlight = doc.createElement("pre");
	highlight.id = "stub-highlight";
	highlight.className = "stub-highlight";
	highlight.setAttribute?.("aria-hidden", "true");
	highlight.innerHTML = `${highlightHaskell(stub)}\n`;
	const input = doc.createElement("textarea");
	input.id = "stub";
	input.className = "stub-input";
	input.value = stub;
	input.readOnly = running;
	input.spellcheck = false;
	input.setAttribute?.("aria-label", shared ? "Solve.hs" : "Answer stub");
	editor.append(highlight, input);
	stubCard.append(head, editor);
	return stubCard;
}

function casePane(doc, scaffold, session, part, officialInput, state) {
	const running = session.running === true;
	const result = session.results?.[part] ?? null;
	const fixtures = scaffold.fixtures.filter((fixture) => fixture.part === part);
	const picked = caseSelection(session.picked?.[part], fixtures, officialInput != null);
	if (result?.reason === "compile") {
		const error = doc.createElement("section");
		error.className = "compile-error";
		error.setAttribute?.("role", "alert");
		const heading = doc.createElement("h2");
		heading.textContent = "Compile error";
		const pre = doc.createElement("pre");
		pre.id = "compile-error";
		pre.textContent = result.output || "The compile failed.";
		error.append(heading, pre);
		return error;
	}
	return testCases(doc, fixtures, officialInput, result, picked, running, state, session, part);
}

function parserStrip(doc, source) {
	const strip = doc.createElement("details");
	strip.className = "parser-strip";
	const summary = doc.createElement("summary");
	summary.textContent = "Parser and types · read only";
	const parser = doc.createElement("pre");
	parser.id = "parser";
	const parserText = source.trim() === "" ? "The parser is not in the store yet." : source;
	parser.innerHTML = highlightHaskell(parserText);
	strip.append(summary, parser);
	return strip;
}

/** The dragged height and open state of Parser and types, read before a redraw replaces the panel. */
function parserChrome(root) {
	const found = findParser(root);
	const height = found?.node?.style?.height;
	return { height: typeof height === "string" ? height : "", open: found?.open === true };
}

function restoreParserChrome(root, kept) {
	if (!kept || (kept.height === "" && kept.open !== true)) return;
	const found = findParser(root);
	if (!found) return;
	if (kept.height !== "" && found.node.style) found.node.style.height = kept.height;
	if (kept.open === true && found.strip) found.strip.open = true;
}

function findParser(root) {
	function walk(node, strip) {
		if (!node) return null;
		const nextStrip = isParserStrip(node) ? node : strip;
		if (node.id === "parser") return { node, strip: nextStrip, open: nextStrip?.open === true };
		const children = node.children;
		if (!children) return null;
		for (const child of children) {
			const found = walk(child, nextStrip);
			if (found) return found;
		}
		return null;
	}
	return walk(root, null);
}

function isParserStrip(node) {
	return typeof node.className === "string" && node.className.split(/\s+/).includes("parser-strip");
}

function caseSelection(saved, fixtures, hasInput) {
	const chosen = {};
	for (const fixture of fixtures) chosen[fixture.name] = saved?.fixtures?.[fixture.name] !== false;
	return { fixtures: chosen, official: Boolean(hasInput) && saved?.official !== false };
}

function partTab(doc, part, selected, scaffolded, running) {
	const button = doc.createElement("button");
	button.type = "button";
	button.id = `tab-${part}`;
	button.dataset.partTab = String(part);
	button.textContent = `Part ${part}`;
	button.disabled = running || !scaffolded;
	button.setAttribute?.("role", "tab");
	button.setAttribute?.("aria-selected", selected ? "true" : "false");
	if (!scaffolded) button.setAttribute?.("aria-disabled", "true");
	return button;
}

function testCases(doc, fixtures, officialInput, result, picked, running, state, session, part) {
	const section = doc.createElement("section");
	section.className = "test-cases";
	const heading = doc.createElement("h2");
	heading.textContent = "test cases";
	section.append(heading);
	const hasInput = officialInput != null;
	const flags = fixtures.map((fixture) => picked.fixtures[fixture.name] === true);
	if (hasInput) flags.push(picked.official === true);
	const on = flags.filter(Boolean).length;
	const selectable = flags.length;
	const select = doc.createElement("label");
	select.className = "case-check select-all";
	const all = doc.createElement("input");
	all.type = "checkbox";
	all.dataset.selectAll = "cases";
	all.checked = selectable > 0 && on === selectable;
	all.indeterminate = on > 0 && on < selectable;
	all.disabled = running || selectable === 0;
	const selectText = doc.createElement("span");
	selectText.textContent = "Select all";
	select.append(all, selectText);
	section.append(select);
	if (fixtures.length === 0) {
		const empty = doc.createElement("p");
		empty.className = "example-empty";
		empty.textContent = "This part has no examples.";
		section.append(empty);
	}
	for (const fixture of fixtures) {
		const judged = result?.fixtures?.find((item) => item.name === fixture.name);
		const body = doc.createElement("div");
		body.className = "test-case-body";
		const compare = doc.createElement("div");
		compare.className = "example-compare";
		compare.append(
			field(doc, "Expected", fixture.expected, ""),
			field(doc, "Actual", judged?.actual ?? "Not run", judged ? (judged.ok ? "mark-pass" : "mark-fail") : ""),
		);
		body.append(field(doc, fixture.call ? "Call" : "Input", fixture.call || fixture.input, ""), compare);
		if (judged && !judged.ok && judged.why) {
			const why = doc.createElement("p");
			why.className = "fixture-why";
			why.textContent = judged.why;
			body.append(why);
		}
		section.append(
			caseDetails(doc, {
				name: fixture.name,
				title: fixture.name,
				checked: picked.fixtures[fixture.name] === true,
				disabled: running,
				mark: judged?.ok === true ? "pass" : judged?.ok === false ? "fail" : "",
				body,
			}),
		);
	}
	section.append(officialCase(doc, officialInput, result, picked.official === true, running, state, session, part));
	section.append(scratchPane(doc, scratchSpec(state, session, part, result, running)));
	return section;
}

function partGuesses(state, part) {
	return (state?.guesses ?? []).filter((guess) => guess.part === part);
}

function guessDraft(session, part, result, guesses) {
	const saved = session.guessDrafts?.[part];
	if (saved?.edited) return saved.draft ?? "";
	if (typeof result?.answer === "string") return result.answer;
	const accepted = guesses.find((guess) => guess.verdict === "correct");
	return typeof accepted?.answer === "string" ? accepted.answer : "";
}

function scratchSpec(state, session, part, result, running) {
	const selected = session.scratchSelected ?? null;
	const ran = result?.scratch?.name === selected ? result.scratch : null;
	return {
		scratches: Array.isArray(state?.scratches) ? state.scratches : [],
		selected,
		draft: session.scratchDraft ?? "",
		name: session.scratchName ?? "",
		running,
		answer: typeof ran?.answer === "string" ? ran.answer : null,
		error: typeof ran?.error === "string" ? ran.error : "",
	};
}

function officialCase(doc, officialInput, result, checked, running, state, session, part) {
	const hasInput = officialInput != null;
	const answer = result?.reason === "pass" && typeof result.answer === "string" ? result.answer : null;
	const body = doc.createElement("div");
	body.className = "test-case-body";
	if (hasInput) {
		const fold = doc.createElement("details");
		fold.className = "case-input";
		const summary = doc.createElement("summary");
		summary.textContent = "Input";
		const pre = doc.createElement("pre");
		pre.id = "official-input";
		pre.textContent = officialInput;
		fold.append(summary, pre);
		body.append(fold);
	}
	if (answer !== null) {
		const row = doc.createElement("div");
		row.className = "official-row";
		const shown = doc.createElement("p");
		shown.id = "official-answer";
		shown.className = "official-answer";
		shown.textContent = answer;
		const copy = doc.createElement("button");
		copy.id = "copy-answer";
		copy.type = "button";
		copy.textContent = "Copy";
		row.append(shown, copy);
		body.append(row);
	} else if (result?.reason === "official") {
		const message = doc.createElement("p");
		message.className = "fixture-why";
		message.textContent = result.output || "The official input did not run.";
		body.append(message);
	} else if (!hasInput) {
		const message = doc.createElement("p");
		message.textContent = "The official input is not downloaded yet.";
		body.append(message);
	} else {
		body.append(field(doc, "Actual", "Not run", ""));
	}
	const guesses = partGuesses(state, part);
	const draft = guessDraft(session, part, result, guesses);
	const showGuess = answer !== null || guesses.some((guess) => guess.verdict === "correct") || session?.guessDrafts?.[part]?.edited === true;
	if (showGuess) body.append(guessPanel(doc, { draft, guesses, disabled: running }));
	return caseDetails(doc, {
		name: "official",
		title: "Official input",
		checked: hasInput && checked,
		disabled: running || !hasInput,
		mark: answer !== null ? "pass" : result?.reason === "official" ? "fail" : "",
		body,
	});
}

function caseDetails(doc, spec) {
	const details = doc.createElement("details");
	details.className = "test-case";
	const summary = doc.createElement("summary");
	const label = doc.createElement("label");
	label.className = "case-check";
	const input = doc.createElement("input");
	input.type = "checkbox";
	input.checked = spec.checked === true;
	input.disabled = spec.disabled === true;
	input.dataset.case = spec.name;
	if (spec.name !== "official") input.dataset.fixture = spec.name;
	const stop = (event) => event.stopPropagation?.();
	input.addEventListener?.("click", stop);
	label.addEventListener?.("click", stop);
	const text = doc.createElement("span");
	text.textContent = spec.title;
	label.append(input, text);
	summary.append(label);
	if (spec.mark === "pass" || spec.mark === "fail") {
		const mark = doc.createElement("span");
		mark.className = spec.mark === "pass" ? "mark-pass" : "mark-fail";
		mark.textContent = spec.mark;
		summary.append(mark);
	}
	details.append(summary, spec.body);
	return details;
}

function field(doc, label, value, mark) {
	const wrap = doc.createElement("div");
	const k = doc.createElement("span");
	k.className = "k";
	k.textContent = label;
	const pre = doc.createElement("pre");
	pre.className = mark;
	pre.textContent = value;
	wrap.append(k, pre);
	return wrap;
}

function action(doc, label, target, part) {
	const button = doc.createElement("button");
	button.type = "button";
	button.className = "action";
	button.dataset.target = target;
	if (part !== undefined) button.dataset.part = String(part);
	button.textContent = label;
	return button;
}

function scaffoldButton(doc, scaffolding, again) {
	const button = doc.createElement("button");
	button.id = "scaffold-day";
	button.type = "button";
	button.className = again ? (scaffolding ? "rail-item is-working" : "rail-item") : scaffolding ? "action is-working" : "action";
	button.dataset.scaffold = "request";
	button.disabled = scaffolding;
	button.textContent = scaffolding ? "Scaffolding" : again ? "Scaffold again" : "Scaffold this day";
	if (scaffolding) button.setAttribute?.("aria-busy", "true");
	return button;
}

function renderReview(doc, review, acceptDisabled, feedback = "") {
	const section = doc.createElement("section");
	section.id = "scaffold-review";
	const heading = doc.createElement("h2");
	heading.textContent = "Scaffold";
	section.append(heading);

	const refused = doc.createElement("p");
	refused.id = "scaffold-refused";
	refused.setAttribute?.("role", "alert");
	refused.textContent = review.diff?.refusal ?? "";
	section.append(refused);

	let sawDrawing = false;
	for (const file of review.diff?.files ?? []) {
		const block = doc.createElement("article");
		const title = doc.createElement("h3");
		title.textContent = `${file.path} · ${fileLabel(file.action)}`;
		block.append(title);
		if (file.note) {
			const note = doc.createElement("p");
			note.textContent = file.note;
			block.append(note);
		}
		const pre = doc.createElement("pre");
		pre.id = `diff-${file.path}`;
		pre.className = "diff";
		for (const line of file.lines ?? []) {
			const row = doc.createElement("div");
			row.className = line.kind === "add" ? "diff-add" : line.kind === "del" ? "diff-del" : "diff-same";
			const prefix = line.kind === "add" ? "+ " : line.kind === "del" ? "- " : "  ";
			row.textContent = `${prefix}${line.text}`;
			pre.append(row);
		}
		block.append(pre);
		if (file.path === "Draw.js") {
			block.append(drawingSlot(doc));
			sawDrawing = true;
		}
		section.append(block);
	}

	const fixtures = doc.createElement("section");
	const fixtureHeading = doc.createElement("h3");
	fixtureHeading.textContent = "Fixtures";
	fixtures.append(fixtureHeading);
	const fixtureList = doc.createElement("ul");
	fixtureList.id = "scaffold-fixtures";
	for (const fixture of review.diff?.fixtures ?? []) {
		const item = doc.createElement("li");
		const via = fixture.call ? ` · ${fixture.call}` : "";
		item.textContent = `Part ${fixture.part} · ${fixture.name}${via} · expected ${fixture.expected}`;
		fixtureList.append(item);
	}
	if ((review.diff?.fixtures ?? []).length === 0) {
		const empty = doc.createElement("p");
		empty.textContent = "No fixtures.";
		fixtures.append(empty);
	}
	fixtures.append(fixtureList);
	section.append(fixtures);

	if (review.proposal?.picture) {
		const image = doc.createElement("img");
		image.id = "scaffold-picture";
		image.alt = "Scenario picture";
		image.src = pictureSrc(review.proposal.picture);
		section.append(image);
	}

	if (!sawDrawing && drawingSource(review, "") !== "") section.append(drawingSlot(doc));

	const accept = doc.createElement("button");
	accept.id = "scaffold-accept";
	accept.type = "button";
	accept.className = "action";
	accept.dataset.scaffold = "accept";
	accept.disabled = acceptDisabled === true;
	accept.textContent = "Accept";
	section.append(accept);

	const retry = doc.createElement("div");
	retry.className = "scaffold-retry";
	const help = doc.createElement("p");
	help.id = "scaffold-retry-help";
	help.textContent = "Files and fixtures stay unstored until you accept. You can say what should change, then try again.";
	const label = doc.createElement("label");
	label.htmlFor = "scaffold-feedback";
	label.textContent = "What should change?";
	const note = doc.createElement("textarea");
	note.id = "scaffold-feedback";
	note.value = typeof feedback === "string" ? feedback : "";
	note.maxLength = 4000;
	note.disabled = acceptDisabled === true;
	note.setAttribute?.("aria-describedby", "scaffold-retry-help");
	const again = doc.createElement("button");
	again.id = "scaffold-retry";
	again.type = "button";
	again.className = "action";
	again.dataset.scaffold = "retry";
	again.disabled = acceptDisabled === true;
	again.textContent = "Try again";
	retry.append(help, label, note, again);
	section.append(retry);
	return section;
}

function fileLabel(action) {
	if (action === "add") return "new";
	if (action === "replace") return "replace";
	if (action === "keep") return "left as it is";
	if (action === "append") return "appended";
	if (action === "blocked") return "edited";
	return "unchanged";
}

function drawingSlot(doc) {
	const slot = doc.createElement("div");
	slot.id = "draw-preview-slot";
	return slot;
}

const EXAMPLE_GLYPHS = [".", "#", "o", "+"];
const EXAMPLE_FRAMES = 6;
const EXAMPLE_ROWS = 4;
const EXAMPLE_COLS = 5;

/** Made-up frames for a drawing that still reads sample.frames. Not a puzzle and not a solution. */
export function exampleSample(random = Math.random) {
	const frames = [];
	for (let index = 0; index < EXAMPLE_FRAMES; index += 1) {
		const cells = [];
		for (let row = 0; row < EXAMPLE_ROWS; row += 1) {
			const line = [];
			for (let col = 0; col < EXAMPLE_COLS; col += 1) {
				line.push(EXAMPLE_GLYPHS[Math.floor(random() * EXAMPLE_GLYPHS.length) % EXAMPLE_GLYPHS.length]);
			}
			cells.push(line);
		}
		frames.push({
			cells,
			marker: {
				row: Math.floor(random() * EXAMPLE_ROWS) % EXAMPLE_ROWS,
				col: Math.floor(random() * EXAMPLE_COLS) % EXAMPLE_COLS,
			},
		});
	}
	const values = Array.from({ length: 4 }, () => Math.floor(random() * 10) % 10);
	return { frames, values };
}

function examplesFrom(fixtures) {
	if (!Array.isArray(fixtures)) return [];
	const examples = [];
	const seen = new Set();
	for (const fixture of fixtures) {
		if (typeof fixture?.input !== "string" || fixture.input === "") continue;
		if (typeof fixture.call === "string" && fixture.call !== "") continue;
		const part = fixture.part === 1 || fixture.part === 2 ? fixture.part : null;
		const name = typeof fixture.name === "string" && fixture.name.trim() !== "" ? fixture.name.trim() : "Example";
		const label = part === null ? name : `Part ${part} · ${name}`;
		const key = `${label}\n${fixture.input}`;
		if (seen.has(key)) continue;
		seen.add(key);
		examples.push({ name: label, input: fixture.input });
	}
	return examples;
}

/** Examples and the official input for the player. Frames stay for an older drawing. */
export function drawingSample(state, review, random = Math.random) {
	const proposed = examplesFrom(review?.proposal?.fixtures);
	const stored = examplesFrom(state?.scaffold?.fixtures);
	const official = typeof state?.input === "string" && state.input !== "" ? state.input : null;
	return withScratchExamples(
		{
			...exampleSample(random),
			examples: proposed.length > 0 ? proposed : stored,
			official,
		},
		Array.isArray(state?.scratches) ? state.scratches : [],
	);
}

/** Identity of the inputs a drawing plays. Frames are left out, so a new random grid does not restart the player. */
export function drawingInputsKey(sample) {
	const examples = Array.isArray(sample?.examples) ? sample.examples : [];
	const lines = examples.map((item) => `${item?.name ?? ""}\n${item?.input ?? ""}`);
	const scratches = Array.isArray(sample?.scratches) ? sample.scratches : [];
	const extra = scratches.map((item) => `${item?.name ?? ""}\n${item?.input ?? ""}`);
	return `${lines.join("\n---\n")}\n====\n${typeof sample?.official === "string" ? sample.official : ""}\n####\n${extra.join("\n---\n")}`;
}

/** The proposal's Draw.js wins. A stored file is the example after that proposal is gone. */
export function drawingSource(review, stored) {
	const files = review?.proposal?.files;
	if (Array.isArray(files)) {
		const found = files.find((file) => file?.path === "Draw.js");
		if (typeof found?.source === "string" && found.source.trim() !== "") return found.source;
	}
	if (typeof stored === "string" && stored.trim() !== "") return stored;
	return "";
}

/** What to say when Draw.js fails to start. A bare ReferenceError is not enough. */
export function drawingFailureCopy(message) {
	const title = "The visualization did not start.";
	if (message === "root is not defined") {
		return {
			title,
			detail: "The drawing uses root before mount gives it a place to draw.",
		};
	}
	return { title, detail: message || "This drawing did not start." };
}

/** Blob modules do not resolve a root-relative import, so /grid.js becomes an absolute URL. */
export function drawingModuleSource(source, gridUrl) {
	return source.replaceAll(/from\s+["']\/grid\.js["']/g, `from ${JSON.stringify(gridUrl)}`);
}

export function mountDrawing(root, mount, sample, doc = root.ownerDocument) {
	if (!doc?.createElement) throw new Error("The drawing needs a document.");
	const note = doc.createElement("p");
	note.id = "draw-note";
	note.className = "draw-note";
	note.textContent = "Plays the input you pick. Not the Haskell solution.";
	const stage = doc.createElement("div");
	stage.id = "draw-stage";
	stage.className = "draw-stage";
	root.replaceChildren(note, stage);
	return mount(stage, { sample });
}

/** Keep the live example outside the panel so a re-render does not restart it. */
function parkDrawing(doc) {
	const preview = doc.getElementById("draw-preview");
	const hold = doc.getElementById("draw-hold");
	if (preview && hold && preview.parentElement !== hold) hold.append(preview);
}

export async function openDrawing(source, gridUrl) {
	const rewritten = drawingModuleSource(source, gridUrl);
	const blob = new Blob([rewritten], { type: "text/javascript" });
	const url = URL.createObjectURL(blob);
	try {
		return await import(/* @vite-ignore */ url);
	} finally {
		URL.revokeObjectURL(url);
	}
}

function stored(doc, label, text, html, open) {
	const block = doc.createElement("details");
	block.className = "stored";
	if (open) block.open = true;
	const heading = doc.createElement("summary");
	heading.textContent = label;
	if (typeof html === "string" && html !== "") {
		const view = doc.createElement("div");
		view.className = "part-html";
		view.innerHTML = html;
		block.append(heading, view);
		return block;
	}
	const pre = doc.createElement("pre");
	pre.textContent = text;
	block.append(heading, pre);
	return block;
}

function puzzleReading(doc, state, part, mode) {
	const parts = [];
	if (state.part1 !== null) parts.push({ n: 1, text: state.part1, html: state.part1Html });
	if (state.part2 !== null) parts.push({ n: 2, text: state.part2, html: state.part2Html });
	const shown = part === 1 || part === 2 ? parts.filter((item) => item.n === part) : parts;
	if (shown.length === 0) return null;
	const block = doc.createElement("div");
	block.className = "puzzle-reading";
	const named = mode === "description";
	for (const item of shown) block.append(stored(doc, named ? "description" : `Part ${item.n}`, item.text, item.html, !named));
	return block;
}

function inputReading(doc, input) {
	const block = doc.createElement("div");
	block.className = "input-reading";
	block.append(stored(doc, inputLabel(input), input, null, true));
	return block;
}

function inputLabel(input) {
	const lines = input.endsWith("\n") ? input.split("\n").length - 1 : input.split("\n").length;
	const count = Math.max(lines, input === "" ? 0 : 1);
	return `Your input · ${count} ${count === 1 ? "line" : "lines"}`;
}

function selectedPart(scaffold, session) {
	const parts = new Set(scaffold.parts.map((part) => part.part));
	return parts.has(session.part) ? session.part : (scaffold.parts[0]?.part ?? 1);
}

function partTabs(doc, scaffold, part, running, view = "part") {
	const parts = new Set(scaffold.parts.map((item) => item.part));
	const tabs = doc.createElement("div");
	tabs.className = "part-tabs";
	tabs.setAttribute?.("role", "tablist");
	tabs.setAttribute?.("aria-label", "Day");
	tabs.append(
		partTab(doc, 1, view === "part" && part === 1, parts.has(1), running),
		partTab(doc, 2, view === "part" && part === 2, parts.has(2), running),
		drawingTab(doc, view === "drawing", running),
	);
	return tabs;
}

function drawingTab(doc, selected, running) {
	const button = doc.createElement("button");
	button.type = "button";
	button.id = "tab-drawing";
	button.dataset.partTab = "drawing";
	button.textContent = "Visualization";
	button.disabled = running;
	button.setAttribute?.("role", "tab");
	button.setAttribute?.("aria-selected", selected ? "true" : "false");
	return button;
}

function parkRun(doc) {
	const run = doc.getElementById("run");
	const hold = doc.getElementById("run-hold");
	if (run && hold && run.parentElement !== hold) hold.append(run);
}

function boot(doc) {
	const prompt = createSessionPrompt(doc);
	const keyPrompt = createKeyPrompt(doc);
	let state = null;
	let busy = false;
	let ticking = 0;
	let saveTimer = 0;
	const bench = {
		part: 1,
		stubs: {},
		solve: null,
		open: {},
		results: {},
		running: false,
		picked: {},
		view: "part",
		guessDrafts: {},
		scratchSelected: null,
		scratchDraft: "",
		scratchName: "",
	};
	let review = null;
	let scaffolding = false;
	let accepting = false;
	let acceptedThisRun = false;
	let pendingStages = null;
	let waitTimer = 0;
	let waitLabel = "Asking the model";
	let waitDetail = "";
	let waitStarted = 0;
	let thinkingTraces = emptyThinking();
	let thinkingActive = "";
	let thinkingGen = 0;
	let thinkingQueued = false;
	let feedbackNote = "";
	let retryPayload = null;
	let scaffoldGen = 0;
	let scaffoldAbort = null;
	let drawingToken = 0;
	let drawingShown = "";
	let drawingInputsShown = "";
	let drawingLoading = false;
	let drawingPlay = null;
	let picturing = false;
	let pictureOffer = false;
	let pictureGen = 0;
	let pictureAbort = null;
	let runningStages = [];

	doc.getElementById("scaffold-thinking")?.addEventListener(
		"click",
		(event) => {
			const button = event.target.closest?.("[data-stop]");
			if (!button || button.hidden) return;
			event.preventDefault();
			event.stopPropagation();
			void stopStage(button.dataset.stop);
		},
		true,
	);

	const pictureBox = doc.getElementById("picture-box");
	pictureBox?.addEventListener("click", (event) => {
		if (event.target === pictureBox || event.target?.id === "picture-box-image") pictureBox.close();
	});
	doc.getElementById("picture-box-close")?.addEventListener("click", () => {
		pictureBox?.close();
	});

	doc.getElementById("panel").addEventListener("click", (event) => {
		if (event.target.closest?.("#picture-magnify")) {
			openPictureBox(doc);
			return;
		}
		const redo = event.target.closest?.("[data-picture='redo']");
		if (redo) {
			if (redo.disabled || picturing || scaffolding || accepting || bench.running) return;
			void beginPicture();
			return;
		}
		const scaffoldAction = event.target.closest?.("[data-scaffold]");
		if (scaffoldAction) {
			if (scaffoldAction.dataset.scaffold === "accept") {
				if (scaffoldAction.disabled || accepting || bench.running) return;
				void beginAccept();
				return;
			}
			if (scaffoldAction.dataset.scaffold === "retry") {
				if (scaffoldAction.disabled || accepting || bench.running) return;
				beginRetry();
				return;
			}
			if (scaffoldAction.disabled || busy || bench.running || accepting) return;
			void beginScaffold();
			return;
		}
		const copy = event.target.closest?.("#copy-answer");
		if (copy) {
			void copyAnswer(doc, bench.results[bench.part]?.answer);
			return;
		}
		const verdict = event.target.closest?.("[data-verdict]");
		if (verdict) {
			if (verdict.disabled || bench.running) return;
			void recordVerdict(verdict.dataset.verdict);
			return;
		}
		const pick = event.target.closest?.("[data-scratch-pick]");
		if (pick) {
			if (bench.running || !state) return;
			const name = pick.getAttribute?.("data-scratch-pick") ?? pick.dataset?.scratchPick ?? "";
			const row = (state.scratches ?? []).find((item) => item.name === name);
			if (!row || bench.scratchSelected === row.name) return;
			bench.scratchSelected = row.name;
			bench.scratchDraft = row.body;
			render(doc, state, session());
			return;
		}
		if (event.target.closest?.("#scratch-add")) {
			if (bench.running) return;
			void saveScratch(false);
			return;
		}
		if (event.target.closest?.("#scratch-save")) {
			if (bench.running) return;
			void saveScratch(true);
			return;
		}
		if (event.target.closest?.("#scratch-remove")) {
			if (bench.running) return;
			void removeScratchInput();
			return;
		}
		const tab = event.target.closest?.("[data-part-tab]");
		if (tab) {
			if (tab.disabled || bench.running) return;
			if (tab.dataset.partTab === "drawing") bench.view = "drawing";
			else {
				bench.view = "part";
				bench.part = Number(tab.dataset.partTab);
			}
			render(doc, state, session());
			return;
		}
		const button = event.target.closest?.("[data-target]");
		if (!button || busy || bench.running) return;
		const target = {
			target: button.dataset.target,
			part: button.dataset.part ? Number(button.dataset.part) : undefined,
		};
		void beginDownload(target);
	});

	doc.getElementById("panel").addEventListener("change", (event) => {
		const input = event.target;
		if (!input?.dataset || bench.running || !state?.scaffold) return;
		const part = bench.part;
		const fixtures = state.scaffold.fixtures.filter((item) => item.part === part);
		const hasInput = state.input != null;
		if (!bench.picked[part]) bench.picked[part] = { fixtures: {} };
		const saved = bench.picked[part];
		if (!saved.fixtures) saved.fixtures = {};
		if (input.dataset.selectAll) {
			const on = input.checked === true;
			for (const fixture of fixtures) saved.fixtures[fixture.name] = on;
			if (hasInput) saved.official = on;
			paintSession();
			return;
		}
		if (!input.dataset.case) return;
		if (input.dataset.case === "official") {
			if (!hasInput) return;
			saved.official = input.checked === true;
		} else saved.fixtures[input.dataset.case] = input.checked === true;
		paintSession();
	});

	doc.getElementById("panel").addEventListener("input", (event) => {
		if (event.target?.id === "scaffold-feedback") {
			feedbackNote = event.target.value;
			return;
		}
		if (event.target?.id === "guess-answer") {
			const part = bench.part;
			const draft = event.target.value;
			bench.guessDrafts[part] = { draft, edited: true };
			const box = event.target.closest?.(".guess-box");
			if (!box?.replaceWith || !state) return;
			const start = event.target.selectionStart;
			const next = guessPanel(doc, { draft, guesses: partGuesses(state, part), disabled: bench.running });
			box.replaceWith(next);
			const field = doc.getElementById("guess-answer");
			field?.focus?.();
			if (typeof start === "number") field?.setSelectionRange?.(start, start);
			return;
		}
		if (event.target?.id === "scratch-body") {
			bench.scratchDraft = event.target.value;
			return;
		}
		if (event.target?.id === "scratch-name") {
			bench.scratchName = event.target.value;
			return;
		}
		if (event.target?.id !== "stub" || bench.running) return;
		if (typeof state?.scaffold?.solve === "string") bench.solve = event.target.value;
		else bench.stubs[bench.part] = event.target.value;
		const highlight = doc.getElementById("stub-highlight");
		if (highlight) highlight.innerHTML = `${highlightHaskell(event.target.value)}\n`;
		if (typeof state?.scaffold?.solve === "string") scheduleSolveSave(event.target.value);
		else scheduleSave(bench.part, event.target.value);
	});

	doc.getElementById("panel").addEventListener(
		"scroll",
		(event) => {
			if (event.target?.id !== "stub") return;
			const highlight = doc.getElementById("stub-highlight");
			if (!highlight) return;
			highlight.scrollTop = event.target.scrollTop;
			highlight.scrollLeft = event.target.scrollLeft;
		},
		true,
	);

	doc.getElementById("run").addEventListener("click", () => {
		void startRun();
	});

	for (const id of ["prev", "next"]) {
		doc.getElementById(id).addEventListener("click", () => {
			const button = doc.getElementById(id);
			if (button.disabled || !button.dataset.year) return;
			const params = new URLSearchParams({ year: button.dataset.year, day: button.dataset.day });
			location.assign(`/?${params}`);
		});
	}

	void refresh();

	async function beginDownload(target) {
		busy = true;
		doc.getElementById("notice").dataset.hold = "";
		try {
			const result = await runDownload(io, prompt, target);
			doc.getElementById("notice").textContent = describeResult(result);
			if (result.ok || result.reason === "cached") await refresh();
		} finally {
			busy = false;
		}
	}

	const io = {
		download(target) {
			return postJson("/api/download", { year: state.year, day: state.day, ...target });
		},
		saveSession(sessionId) {
			return postJson("/api/session", { sessionId });
		},
		scaffold(onUpdate, onStage) {
			return postScaffold(
				"/api/scaffold",
				{ year: state.year, day: state.day, ...(retryPayload ?? {}) },
				onUpdate,
				onStage,
				scaffoldAbort?.signal,
			);
		},
		saveKey(apiKey) {
			return postJson("/api/xai-key", { apiKey });
		},
	};

	function session() {
		return {
			running: bench.running,
			part: bench.part,
			stubs: bench.stubs,
			solve: bench.solve,
			open: bench.open,
			results: bench.results,
			picked: bench.picked,
			view: bench.view,
			guessDrafts: bench.guessDrafts,
			scratchSelected: bench.scratchSelected,
			scratchDraft: bench.scratchDraft,
			scratchName: bench.scratchName,
			review,
			feedback: feedbackNote,
			scaffolding,
			accepting,
			keepNotice: true,
			picturing,
			offerPictureRedo: pictureOffer,
			onDrawing: syncDrawing,
		};
	}

	function sampleState() {
		if (!state || !bench.scratchSelected) return state;
		const scratches = (state.scratches ?? []).map((row) =>
			row.name === bench.scratchSelected ? { name: row.name, body: bench.scratchDraft ?? row.body } : row,
		);
		return { ...state, scratches };
	}

	function scratchToRun() {
		if (!bench.scratchSelected || !state) return null;
		const row = (state.scratches ?? []).find((item) => item.name === bench.scratchSelected);
		if (!row) return null;
		return { name: row.name, body: bench.scratchDraft ?? row.body };
	}

	async function recordVerdict(verdict) {
		if (!state || !verdict) return;
		const part = bench.part;
		const answer = doc.getElementById("guess-answer")?.value ?? bench.guessDrafts[part]?.draft ?? "";
		const notice = doc.getElementById("notice");
		const result = await postJson("/api/guess", { year: state.year, day: state.day, part, answer, verdict });
		if (!result.ok) {
			notice.classList.remove("quiet");
			notice.textContent = result.warning ?? result.message ?? "That guess was not recorded.";
			return;
		}
		const others = (state.guesses ?? []).filter((guess) => guess.part !== part);
		state.guesses = [...others, ...(result.guesses ?? [])];
		notice.classList.add("quiet");
		notice.textContent = "Verdict recorded.";
		render(doc, state, session());
	}

	async function saveScratch(existing) {
		if (!state) return;
		const name = existing ? bench.scratchSelected : (doc.getElementById("scratch-name")?.value ?? bench.scratchName);
		const body = doc.getElementById("scratch-body")?.value ?? bench.scratchDraft ?? "";
		const notice = doc.getElementById("notice");
		const result = await postJson("/api/scratch", { year: state.year, day: state.day, name, body });
		if (!result.ok) {
			notice.classList.remove("quiet");
			notice.textContent = result.message ?? "That scratch input was refused.";
			return;
		}
		state.scratches = result.scratches ?? [];
		const saved = String(name ?? "").trim();
		bench.scratchSelected = saved;
		bench.scratchDraft = body;
		bench.scratchName = "";
		notice.classList.add("quiet");
		notice.textContent = "Scratch input saved.";
		render(doc, state, session());
	}

	async function removeScratchInput() {
		if (!state || !bench.scratchSelected) return;
		const notice = doc.getElementById("notice");
		const result = await postJson("/api/scratch/remove", {
			year: state.year,
			day: state.day,
			name: bench.scratchSelected,
		});
		if (!result.ok) {
			notice.classList.remove("quiet");
			notice.textContent = result.message ?? "That scratch input was not removed.";
			return;
		}
		state.scratches = result.scratches ?? [];
		bench.scratchSelected = null;
		bench.scratchDraft = "";
		notice.classList.add("quiet");
		notice.textContent = "Scratch input removed.";
		render(doc, state, session());
	}

	function releaseDrawing() {
		const play = drawingPlay;
		drawingPlay = null;
		if (typeof play?.pause !== "function") return;
		try {
			play.pause();
		} catch {
			// A drawing can fail while it stops. The next example still mounts.
		}
	}

	function syncDrawing(source) {
		const preview = doc.getElementById("draw-preview");
		const hold = doc.getElementById("draw-hold");
		const slot = doc.getElementById("draw-preview-slot");
		if (!preview || !hold) return;
		const parent = slot ?? hold;
		if (preview.parentElement !== parent) parent.append(preview);
		hold.hidden = true;
		if (source === "") {
			drawingToken += 1;
			drawingShown = "";
			drawingInputsShown = "";
			drawingLoading = false;
			releaseDrawing();
			preview.hidden = true;
			preview.replaceChildren();
			return;
		}
		preview.hidden = !slot;
		const sample = drawingSample(sampleState(), review);
		const inputsKey = drawingInputsKey(sample);
		if (
			source === drawingShown &&
			inputsKey === drawingInputsShown &&
			(preview.childElementCount > 0 || drawingLoading)
		) {
			return;
		}
		const token = ++drawingToken;
		drawingShown = source;
		drawingInputsShown = inputsKey;
		drawingLoading = true;
		releaseDrawing();
		preview.replaceChildren();
		const gridUrl = `${location.origin}/grid.js`;
		void openDrawing(source, gridUrl)
			.then((mod) => {
				if (token !== drawingToken) return;
				drawingLoading = false;
				if (typeof mod.mount !== "function") throw new Error("Draw.js does not export mount.");
				drawingPlay = mountDrawing(preview, mod.mount, sample) ?? null;
			})
			.catch((error) => {
				if (token !== drawingToken) return;
				drawingLoading = false;
				drawingPlay = null;
				const copy = drawingFailureCopy(error instanceof Error ? error.message : "");
				const note = doc.createElement("p");
				note.id = "draw-note";
				note.className = "draw-note";
				note.setAttribute?.("role", "alert");
				note.textContent = copy.title;
				const detail = doc.createElement("p");
				detail.id = "draw-detail";
				detail.className = "draw-detail";
				detail.textContent = copy.detail;
				preview.replaceChildren(note, detail);
			});
	}

	function startWait(label) {
		window.clearInterval(waitTimer);
		waitLabel = label;
		waitDetail = "";
		waitStarted = Date.now();
		const notice = doc.getElementById("notice");
		const tick = () => paintWait(doc, notice, waitLabel, Date.now() - waitStarted, waitDetail);
		tick();
		waitTimer = window.setInterval(tick, 1000);
	}

	function showUpdate(update) {
		if (THINKING_STAGES.includes(update?.stage)) {
			if (!runningStages.includes(update.stage)) runningStages.push(update.stage);
			thinkingActive = update.stage;
			queueThinking();
		}
		if (typeof update?.thinking === "string" && update.thinking !== "") {
			thinkingTraces = noteThinking(thinkingTraces, update);
			queueThinking();
		}
		waitLabel = scaffoldLabel(update, waitLabel);
		waitDetail = update?.phase === "writing" ? scaffoldCount(update) : "";
		paintWait(doc, doc.getElementById("notice"), waitLabel, Math.max(0, Date.now() - waitStarted), waitDetail);
	}

	function queueThinking() {
		const gen = thinkingGen;
		if (thinkingQueued) return;
		thinkingQueued = true;
		const paint = () => {
			thinkingQueued = false;
			if (gen !== thinkingGen) return;
			paintStageThinking(doc, thinkingTraces, thinkingActive, runningStages);
		};
		if (typeof requestAnimationFrame === "function") requestAnimationFrame(paint);
		else paint();
	}

	function clearThinking() {
		thinkingTraces = emptyThinking();
		thinkingActive = "";
		runningStages = [];
		thinkingGen += 1;
		thinkingQueued = false;
		paintStageThinking(doc, thinkingTraces, "", runningStages);
	}

	function finishStage(stage) {
		if (!THINKING_STAGES.includes(stage)) return;
		runningStages = runningStages.filter((item) => item !== stage);
		paintStageThinking(doc, thinkingTraces, thinkingActive, runningStages);
		collapseThinkingStage(doc, stage);
	}

	async function stopStage(stage) {
		if (!stage || !state) return;
		if (picturing && stage === "picture") {
			pictureAbort?.abort();
			return;
		}
		if (!scaffolding || !runningStages.includes(stage)) return;
		try {
			const result = await postJson("/api/scaffold/stop", { year: state.year, day: state.day, stage });
			if (!result.ok) stopWait(result.message ?? "The stage was not stopped.");
		} catch (error) {
			stopWait(error instanceof Error ? error.message : "The stage was not stopped.");
		}
	}

	function pauseWait() {
		window.clearInterval(waitTimer);
		waitTimer = 0;
		clearThinking();
		const notice = doc.getElementById("notice");
		notice.classList.remove("is-working");
		notice.removeAttribute("aria-live");
		notice.removeAttribute("aria-busy");
		notice.textContent = "";
		notice.dataset.hold = "scaffold";
	}

	function stopWait(text) {
		window.clearInterval(waitTimer);
		waitTimer = 0;
		const notice = doc.getElementById("notice");
		notice.classList.remove("is-working", "quiet");
		notice.removeAttribute("aria-live");
		notice.removeAttribute("aria-busy");
		notice.textContent = text;
	}

	function paintSession() {
		const stub = doc.getElementById("stub");
		const feedback = doc.getElementById("scaffold-feedback");
		const stubFocused = doc.activeElement === stub;
		const feedbackFocused = doc.activeElement === feedback;
		const start = stub?.selectionStart;
		const end = stub?.selectionEnd;
		const scrollTop = stub?.scrollTop;
		const feedbackStart = feedback?.selectionStart;
		const feedbackEnd = feedback?.selectionEnd;
		if (feedback && typeof feedback.value === "string") feedbackNote = feedback.value;
		render(doc, state, session());
		const again = doc.getElementById("stub");
		if (again) {
			if (typeof scrollTop === "number") {
				again.scrollTop = scrollTop;
				const highlight = doc.getElementById("stub-highlight");
				if (highlight) highlight.scrollTop = scrollTop;
			}
			if (stubFocused) {
				again.focus();
				if (typeof start === "number" && typeof end === "number") {
					again.selectionStart = start;
					again.selectionEnd = end;
				}
			}
		}
		const note = doc.getElementById("scaffold-feedback");
		if (!note || !feedbackFocused) return;
		note.focus();
		if (typeof feedbackStart === "number" && typeof feedbackEnd === "number") {
			note.selectionStart = feedbackStart;
			note.selectionEnd = feedbackEnd;
		}
	}

	function beginRetry() {
		if (accepting || bench.running || !state) return;
		const proposal = review?.proposal;
		const files = (proposal?.files ?? [])
			.filter((file) => typeof file?.source === "string" && file.source !== "")
			.map((file) => ({ path: file.path, source: file.source }));
		const fixtures = (proposal?.fixtures ?? [])
			.filter((fixture) => typeof fixture?.name === "string")
			.map((fixture) => ({
				part: fixture.part,
				name: fixture.name,
				input: fixture.input,
				expected: fixture.expected,
				...(fixture.call ? { call: fixture.call } : {}),
			}));
		const payload = {};
		const note = feedbackNote.trim();
		if (note !== "") payload.feedback = note;
		if (files.length > 0 || fixtures.length > 0) payload.previous = { files, fixtures };
		void beginScaffold({ replace: true, payload });
	}

	async function beginPicture() {
		if (picturing || scaffolding || accepting || bench.running || !state || state.locked || state.part1 === null) return;
		const generation = ++pictureGen;
		pictureAbort?.abort();
		const controller = new AbortController();
		pictureAbort = controller;
		picturing = true;
		pictureOffer = true;
		clearThinking();
		const notice = doc.getElementById("notice");
		notice.dataset.hold = "scaffold";
		render(doc, state, session());
		try {
			const result = await runScaffold(
				{
					scaffold(onUpdate, onStage) {
						return postScaffold(
							"/api/scaffold/picture",
							{ year: state.year, day: state.day },
							onUpdate,
							onStage,
							pictureAbort?.signal,
						);
					},
					saveKey(apiKey) {
						return postJson("/api/xai-key", { apiKey });
					},
				},
				{
					onAttempt() {
						if (generation !== pictureGen) return;
						startWait("Asking the model");
					},
					onUpdate(update) {
						if (generation !== pictureGen) return;
						showUpdate(update);
					},
					open() {
						pauseWait();
						keyPrompt.open();
					},
					showError(message) {
						keyPrompt.showError(message);
					},
					entry() {
						return keyPrompt.entry();
					},
					close() {
						keyPrompt.close();
					},
				},
			);
			if (generation !== pictureGen) return;
			if (!result.ok) {
				stopWait(result.reason === "cancelled" ? describeResult(result) : (result.message ?? "The picture was not stored."));
				return;
			}
			if (typeof result.picture === "string" && result.picture !== "") state = { ...state, picture: result.picture };
			clearThinking();
			stopWait("");
		} catch (error) {
			if (generation !== pictureGen) return;
			if (isAbortError(error)) {
				stopWait("Stopped.");
				return;
			}
			stopWait(error instanceof Error ? error.message : "The picture was not stored.");
		} finally {
			if (generation !== pictureGen) return;
			picturing = false;
			if (pictureAbort === controller) pictureAbort = null;
			runningStages = [];
			paintStageThinking(doc, thinkingTraces, thinkingActive, runningStages);
			if (!scaffolding) notice.dataset.hold = "";
			paintSession();
		}
	}

	async function beginScaffold(options) {
		const replace = options?.replace === true;
		if ((!replace && busy) || bench.running || accepting || !state) return;
		if (replace) retryPayload = options.payload ?? {};
		else {
			feedbackNote = "";
			retryPayload = null;
		}
		pictureGen += 1;
		pictureAbort?.abort();
		picturing = false;
		const generation = ++scaffoldGen;
		scaffoldAbort?.abort();
		const controller = new AbortController();
		scaffoldAbort = controller;
		const heldReview = replace ? review : null;
		busy = true;
		scaffolding = true;
		acceptedThisRun = false;
		pendingStages = null;
		review = null;
		let stoppedPicture = false;
		clearThinking();
		const notice = doc.getElementById("notice");
		notice.dataset.hold = "scaffold";
		render(doc, state, session());
		try {
			const result = await runScaffold(io, {
				onAttempt() {
					if (generation !== scaffoldGen) return;
					startWait("Asking the model");
				},
				onUpdate(update) {
					if (generation !== scaffoldGen) return;
					showUpdate(update);
				},
				onStage(stage) {
					if (generation !== scaffoldGen) return;
					finishStage(stage?.stage);
					if (stage?.stage === "picture") {
						pictureOffer = true;
						if (stage.ok && typeof stage.proposal?.picture === "string" && stage.proposal.picture !== "") {
							state = { ...state, picture: stage.proposal.picture };
						} else if (!stage.ok && typeof stage.message === "string" && stage.message !== "") {
							if (stage.message === "Stopped.") stoppedPicture = true;
							waitLabel = stage.message;
							paintWait(doc, notice, waitLabel, Math.max(0, Date.now() - waitStarted), "");
						}
						paintSession();
						return;
					}
					if (!stage?.ok) {
						if (typeof stage?.message === "string" && stage.message !== "") {
							waitLabel = stage.message;
							paintWait(doc, notice, waitLabel, Math.max(0, Date.now() - waitStarted), "");
						}
						return;
					}
					if (accepting) {
						pendingStages = mergeReview(pendingStages, stage);
						return;
					}
					review = mergeReview(review, stage);
					paintSession();
				},
				open() {
					pauseWait();
					keyPrompt.open();
				},
				showError(message) {
					keyPrompt.showError(message);
				},
				entry() {
					return keyPrompt.entry();
				},
				close() {
					keyPrompt.close();
				},
			});
			if (generation !== scaffoldGen) return;
			if (!result.ok) {
				if (!review) review = heldReview;
				stopWait(result.reason === "cancelled" ? describeResult(result) : (result.message ?? "The scaffold was not prepared."));
				return;
			}
			if (!acceptedThisRun && !accepting) {
				review = { proposal: { ...result.proposal, picture: null }, diff: result.diff };
			}
			clearThinking();
			stopWait(stoppedPicture ? "Stopped." : "");
		} catch (error) {
			if (generation !== scaffoldGen || isAbortError(error)) return;
			if (!review) review = heldReview;
			stopWait(error instanceof Error ? error.message : "The scaffold was not prepared.");
		} finally {
			if (generation !== scaffoldGen) return;
			busy = false;
			scaffolding = false;
			if (scaffoldAbort === controller) scaffoldAbort = null;
			runningStages = [];
			paintStageThinking(doc, thinkingTraces, thinkingActive, runningStages);
			if (!review) notice.dataset.hold = "";
			paintSession();
		}
	}

	async function beginAccept() {
		if (accepting || bench.running || !state || !review?.proposal) return;
		accepting = true;
		const proposal = snapshotProposal(review.proposal);
		const during = scaffolding;
		const notice = doc.getElementById("notice");
		if (!during) {
			notice.dataset.hold = "scaffold";
			notice.classList.add("quiet");
			notice.textContent = "Storing the scaffold.";
		}
		paintSession();
		try {
			const result = await postJson("/api/scaffold/accept", {
				year: state.year,
				day: state.day,
				proposal,
			});
			if (!result.ok) {
				if (pendingStages) {
					review = mergeReview(review, pendingStages);
					pendingStages = null;
				}
				if (review) {
					review = {
						...review,
						diff: { ...review.diff, refusal: result.message ?? "This scaffold was not written." },
					};
				}
				if (!scaffolding) {
					notice.classList.remove("quiet");
					notice.dataset.hold = "";
					notice.textContent = "";
				}
				return;
			}
			const arrived = pendingStages;
			pendingStages = null;
			review = null;
			if (scaffolding) acceptedThisRun = true;
			if (!scaffolding) {
				notice.classList.add("quiet");
				notice.textContent = "Scaffold stored.";
			}
			await refresh();
			review = pendingStages ? mergeReview(arrived, pendingStages) : arrived;
			pendingStages = null;
		} catch (error) {
			if (!scaffolding) {
				notice.classList.remove("quiet");
				notice.textContent = error instanceof Error ? error.message : "This scaffold was not written.";
			}
		} finally {
			accepting = false;
			paintSession();
		}
	}

	function scheduleSolveSave(source) {
		window.clearTimeout(saveTimer);
		saveTimer = window.setTimeout(() => {
			void postJson("/api/scaffold/solve", { year: state.year, day: state.day, source }).then((result) => {
				if (scaffolding) return;
				const notice = doc.getElementById("notice");
				if (!result.ok && !bench.running) {
					notice.dataset.hold = "save";
					notice.classList.remove("quiet");
					notice.textContent = result.message ?? "Solve.hs was not saved.";
					return;
				}
				if (result.ok && notice.dataset.hold === "save") {
					notice.dataset.hold = "";
					notice.textContent = "";
				}
			});
		}, 400);
	}

	function scheduleSave(part, source) {
		window.clearTimeout(saveTimer);
		saveTimer = window.setTimeout(() => {
			void postJson("/api/stub", { year: state.year, day: state.day, part, source }).then((result) => {
				const notice = doc.getElementById("notice");
				if (!result.ok && !bench.running) {
					notice.dataset.hold = "save";
					notice.classList.remove("quiet");
					notice.textContent = result.message ?? "The stub was not saved.";
					return;
				}
				if (result.ok && notice.dataset.hold === "save") {
					notice.dataset.hold = "";
					notice.textContent = "";
				}
			});
		}, 400);
	}

	async function startRun() {
		if (bench.running || !state?.scaffold) return;
		window.clearTimeout(saveTimer);
		const part = bench.part;
		const shared = typeof state.scaffold.solve === "string";
		const source = shared
			? (typeof bench.solve === "string" ? bench.solve : state.scaffold.solve)
			: (bench.stubs[part] ?? "");
		const fixtures = state.scaffold.fixtures.filter((fixture) => fixture.part === part);
		const picked = caseSelection(bench.picked[part], fixtures, state.input != null);
		const selected = fixtures.filter((fixture) => picked.fixtures[fixture.name]);
		bench.running = true;
		const notice = doc.getElementById("notice");
		notice.dataset.hold = "run";
		notice.classList.add("quiet");
		notice.textContent = "Compiling.";
		render(doc, state, session());
		try {
			const scratch = scratchToRun();
			const outcome = await executeBench(
				{
					fixtures: selected,
					official: state.input ?? null,
					runOfficial: picked.official,
					open: bench.open[part] ?? null,
					...(scratch ? { scratch } : {}),
				},
				{
					compile: () =>
						postJson("/api/run", {
							year: state.year,
							day: state.day,
							part,
							...(shared ? { source } : { stub: source }),
						}),
					execute: async (wasm, input) => runStdin(wasmBytes(wasm), input),
				},
			);
			if (outcome.reason === "busy") {
				notice.classList.remove("quiet");
				notice.textContent = "A run is already going.";
				return;
			}
			bench.results[part] = outcome;
			if (outcome.open) bench.open[part] = outcome.open;
			notice.textContent = "";
			notice.classList.remove("quiet");
		} catch (error) {
			notice.classList.remove("quiet");
			notice.textContent = error instanceof Error ? error.message : "The run failed.";
		} finally {
			bench.running = false;
			notice.dataset.hold = "";
			render(doc, state, session());
		}
	}

	async function refresh() {
		const params = new URLSearchParams(location.search);
		const query = new URLSearchParams();
		if (params.get("year")) query.set("year", params.get("year"));
		if (params.get("day")) query.set("day", params.get("day"));
		const response = await fetch(`/api/day?${query}`);
		const next = await response.json();
		if (!response.ok) {
			doc.getElementById("notice").textContent = next.message ?? "That day is not available.";
			return;
		}
		const changed = !state || state.year !== next.year || state.day !== next.day;
		state = next;
		if (changed) {
			review = null;
			feedbackNote = "";
			retryPayload = null;
			pictureOffer = false;
			pictureGen += 1;
			pictureAbort?.abort();
			picturing = false;
			runningStages = [];
			paintStageThinking(doc, thinkingTraces, thinkingActive, runningStages);
			const parts = state.scaffold?.parts ?? [];
			bench.part = parts.some((part) => part.part === 1) ? 1 : (parts[0]?.part ?? 1);
			bench.stubs = Object.fromEntries(parts.map((part) => [part.part, part.stub]));
			bench.solve = null;
			bench.open = {};
			bench.results = {};
			bench.picked = {};
			bench.view = "part";
			bench.running = false;
			bench.guessDrafts = {};
			bench.scratchSelected = null;
			bench.scratchDraft = "";
			bench.scratchName = "";
		}
		render(doc, state, session());
		const notice = doc.getElementById("notice");
		if (!bench.running && !notice.dataset.hold) {
			notice.classList.remove("quiet");
			notice.textContent = state.throttle ? `${state.throttle.timeLeft} left before the next request.` : "";
		}
		startCountdown(state);
		renderSnow(doc);
	}

	function startCountdown(next) {
		window.clearInterval(ticking);
		if (!next.locked) return;
		const skew = Date.parse(next.now) - Date.now();
		const tick = () => {
			const left = Date.parse(next.unlocksAt) - (Date.now() + skew);
			const node = doc.getElementById("countdown");
			if (!node) return;
			if (left <= 0) {
				window.clearInterval(ticking);
				void refresh();
				return;
			}
			node.textContent = `Unlocks in ${formatRemaining(left)}`;
		};
		tick();
		ticking = window.setInterval(tick, 1000);
	}
}

function formatRemaining(ms) {
	const total = Math.ceil(ms / 1000);
	const days = Math.floor(total / 86400);
	const hours = Math.floor((total % 86400) / 3600);
	const minutes = Math.floor((total % 3600) / 60);
	const seconds = total % 60;
	const parts = [];
	if (days > 0) parts.push(unit(days, "day"));
	if (hours > 0) parts.push(unit(hours, "hour"));
	if (minutes > 0) parts.push(unit(minutes, "minute"));
	if (seconds > 0 || parts.length === 0) parts.push(unit(seconds, "second"));
	return parts.join(" ");
}

function unit(count, word) {
	return `${count} ${word}${count === 1 ? "" : "s"}`;
}

async function copyAnswer(doc, answer) {
	const notice = doc.getElementById("notice");
	if (typeof answer !== "string") return;
	try {
		await navigator.clipboard.writeText(answer);
		notice.classList.add("quiet");
		notice.textContent = "Copied.";
	} catch {
		const node = doc.getElementById("official-answer");
		const selection = doc.getSelection?.();
		if (node && selection && doc.createRange) {
			const range = doc.createRange();
			range.selectNodeContents(node);
			selection.removeAllRanges();
			selection.addRange(range);
		}
		notice.classList.remove("quiet");
		notice.textContent = "Select the answer and copy it.";
	}
}

function wasmBytes(base64) {
	const binary = atob(base64);
	const bytes = new Uint8Array(binary.length);
	for (let index = 0; index < binary.length; index += 1) bytes[index] = binary.charCodeAt(index);
	return bytes;
}

async function postScaffold(url, body, onUpdate, onStage, signal) {
	const response = await fetch(url, {
		method: "POST",
		headers: { "content-type": "application/json" },
		body: JSON.stringify(body),
		signal,
	});
	return readScaffoldResponse(response, onUpdate, onStage);
}

function isAbortError(error) {
	return error instanceof Error && error.name === "AbortError";
}

/** Fold a later stage into the review on screen. Files merge by path. Empty fixtures leave the ones already shown. */
export function mergeReview(current, stage) {
	const incoming = {
		proposal: {
			files: stage?.proposal?.files ?? [],
			fixtures: stage?.proposal?.fixtures ?? [],
			picture: stage?.proposal?.picture ?? null,
		},
		diff: {
			files: stage?.diff?.files ?? [],
			fixtures: stage?.diff?.fixtures ?? [],
			refusal: stage?.diff?.refusal ?? null,
		},
	};
	if (!current) return incoming;
	return {
		proposal: {
			files: mergeByPath(current.proposal?.files, incoming.proposal.files),
			fixtures: incoming.proposal.fixtures.length > 0 ? incoming.proposal.fixtures : (current.proposal?.fixtures ?? []),
			picture: incoming.proposal.picture ?? current.proposal?.picture ?? null,
		},
		diff: {
			files: mergeByPath(current.diff?.files, incoming.diff.files),
			fixtures: incoming.diff.fixtures.length > 0 ? incoming.diff.fixtures : (current.diff?.fixtures ?? []),
			refusal: incoming.diff.refusal ?? current.diff?.refusal ?? null,
		},
	};
}

function mergeByPath(current, incoming) {
	const files = [...(current ?? [])];
	for (const file of incoming ?? []) {
		const index = files.findIndex((item) => item.path === file.path);
		if (index >= 0) files[index] = file;
		else files.push(file);
	}
	return files;
}

function snapshotProposal(proposal) {
	return {
		files: (proposal.files ?? []).map((file) => ({ path: file.path, source: file.source })),
		fixtures: (proposal.fixtures ?? []).map((fixture) => ({
			part: fixture.part,
			name: fixture.name,
			input: fixture.input,
			expected: fixture.expected,
			...(fixture.call ? { call: fixture.call } : {}),
		})),
		picture: proposal.picture ?? null,
	};
}

async function postJson(url, body) {
	const response = await fetch(url, {
		method: "POST",
		headers: { "content-type": "application/json" },
		body: JSON.stringify(body),
	});
	const payload = await response.json();
	if (!response.ok && payload?.ok !== false) {
		return { ok: false, message: payload?.message ?? "The request failed." };
	}
	return payload;
}

if (typeof document !== "undefined") boot(document);
