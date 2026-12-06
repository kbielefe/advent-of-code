import { executeBench } from "./bench.js";
import { formatDuration } from "./duration.js";
import { guessPanel } from "./guesses.js";
import { highlightHaskell } from "./highlight.js";
import { officialFailure, officialLabel, officialStatus, testTally } from "./tally.js";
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

/** Download every target at once. A missing session opens the prompt once, then retries those targets together. */
export async function runDownloads(io, prompt, targets) {
	const list = Array.isArray(targets) ? [...targets] : [];
	if (list.length === 0) return [];
	const first = await Promise.all(list.map((target) => io.download(target)));
	const pending = list.filter((_, index) => needsSession(first[index]));
	if (pending.length === 0) return first;

	prompt.open();
	try {
		while (true) {
			const entered = await prompt.entry();
			if (entered === null) {
				return first.map((result) => (needsSession(result) ? { ok: false, reason: "cancelled" } : result));
			}
			const saved = await io.saveSession(entered);
			if (!saved.ok) {
				prompt.showError(saved.message ?? "That session cookie was refused.");
				continue;
			}
			const again = await Promise.all(pending.map((target) => io.download(target)));
			let retry = 0;
			return first.map((result) => (needsSession(result) ? again[retry++] : result));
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
	if (stage === "solve") return "Solve.hs";
	if (stage === "parser") return "the parser";
	if (stage === "tests") return "the tests";
	if (stage === "picture") return "the picture";
	return "";
}

/** Characters written so far, for the notice. Empty unless the model is writing. */
export function scaffoldCount(update) {
	if (update?.phase !== "writing") return "";
	const written = Number(update.written) || 0;
	return written > 0 ? `${written.toLocaleString("en-US")} characters` : "";
}

export const THINKING_STAGES = ["solve", "parser", "tests", "picture"];

export function emptyThinking() {
	return { solve: "", parser: "", tests: "", picture: "" };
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

const COLLAPSIBLE_THINKING = new Set(THINKING_STAGES);

const THINKING_TITLES = {
	solve: "Solve.hs",
	parser: "Parser",
	tests: "Tests",
	picture: "Picture",
};

/** Paint the four traces. A running stage stays visible, with its stop control, before any thinking arrives. */
export function paintStageThinking(doc, traces, active, running = []) {
	ensureThinkingStages(doc);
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
			if (COLLAPSIBLE_THINKING.has(stage)) syncThinkingOpen(section, shown, going);
		}
		paintThinking(doc.getElementById?.(`scaffold-thinking-${stage}`), text);
	}
}

/** Open a stage while it is running. A region the user closed stays closed until the trace is cleared. */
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

/** Close a stage once it has finished. Later tokens do not open it again. */
export function collapseThinkingStage(doc, stage) {
	if (!COLLAPSIBLE_THINKING.has(stage)) return;
	const section = doc.getElementById?.(`scaffold-stage-${stage}`);
	if (!section) return;
	section.open = false;
	if (section.dataset) section.dataset.thinkingLive = "live";
}

function ensureThinkingStages(doc) {
	const root = doc.getElementById?.("scaffold-thinking");
	if (!root || typeof doc.createElement !== "function") return;
	if (THINKING_STAGES.every((stage) => doc.getElementById(`scaffold-stage-${stage}`))) return;
	root.replaceChildren?.();
	for (const stage of THINKING_STAGES) {
		const section = doc.createElement("details");
		section.id = `scaffold-stage-${stage}`;
		section.className = "thinking-stage";
		section.hidden = true;
		const summary = doc.createElement("summary");
		summary.className = "thinking-label";
		const title = doc.createElement("span");
		title.className = "thinking-title";
		const name = doc.createElement("span");
		name.textContent = THINKING_TITLES[stage];
		const stop = doc.createElement("button");
		stop.type = "button";
		stop.className = "thinking-stop";
		stop.dataset.stop = stage;
		stop.hidden = true;
		stop.setAttribute?.("aria-label", `Stop ${stageLabel(stage)}`);
		stop.textContent = "Stop";
		title.append(name, stop);
		summary.append(title);
		const pre = doc.createElement("pre");
		pre.id = `scaffold-thinking-${stage}`;
		pre.className = "thinking";
		pre.hidden = true;
		pre.setAttribute?.("aria-label", `Thinking about ${stageLabel(stage)}`);
		section.append(summary, pre);
		root.append(section);
	}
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

	const scaffold = !state.locked && state.scaffold ? state.scaffold : null;
	doc.getElementById("viz-root")?.stop?.();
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
	const outputWasOpen = detailsOpen(panel, "run-output");
	const helpersWereOpen = detailsOpen(panel, "helper-tests");
	session = {
		...session,
		outputOpen: outputWasOpen === null ? session.outputOpen === true : outputWasOpen,
		helpersOpen: helpersWereOpen === null ? session.helpersOpen === true : helpersWereOpen,
	};
	const keptParser = parserChrome(panel);
	const hoogle = readHoogle(doc);
	const pointfree = readPointfree(doc);
	const packagesOpen = readHackageOpen(doc);
	panel.className = state.locked ? "card" : "bench-panel";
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
		restorePointfree(doc, pointfree);
		restoreHackageOpen(doc, packagesOpen);
		if (typeof window !== "undefined") void startVisualization(doc, state, session);
	}

	if (session.keepNotice !== true) {
		const notice = doc.getElementById("notice");
		notice.textContent = state.throttle ? `${state.throttle.timeLeft} left before the next request.` : "";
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
	return session.picturing === true || session.scaffolding === true || session.running === true;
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

function storedSolve(scaffold) {
	const solve = scaffold?.solve;
	return typeof solve === "string" ? solve : "";
}

function hasSolve(scaffold) {
	return storedSolve(scaffold) !== "";
}

function dayPage(doc, state, session, scaffold, running) {
	const columns = doc.createElement("div");
	columns.className = "day-columns";
	const rail = doc.createElement("aside");
	rail.className = "day-rail";
	const work = doc.createElement("div");
	work.className = "day-work";
	const ready = hasSolve(scaffold);
	const hasPicture = typeof state.picture === "string" && state.picture.length > 0;
	const pictureRedo = {
		busy: session.picturing === true,
		disabled: pictureRedoDisabled(session),
	};
	const picture = state.part1 !== null ? scenarioPicture(doc, state.picture) : null;
	if (picture) rail.append(picture);
	const title = puzzleTitle(state.part1Html);
	const heading = title === "" ? null : puzzleHeading(doc, title, state.year, state.day);

	if (!ready) {
		const actions = railActions(doc);
		for (const button of downloadButtons(doc, state, running)) actions.append(button);
		if (state.part1 !== null) actions.append(scaffoldButton(doc, session.scaffolding === true, false));
		if (picture) actions.append(pictureButton(doc, hasPicture, pictureRedo));
		if (actions.children.length > 0) rail.append(actions);
		rail.append(megathreadLink(doc, state.year, state.day));
		if (heading) work.append(heading);
		const empty = doc.createElement("p");
		empty.id = "no-scaffold";
		empty.textContent = "This day has no scaffold yet, so there is nothing to edit.";
		work.append(empty);
		columns.append(rail, work);
		return columns;
	}

	const part = selectedPart(scaffold, session);
	const hasViz = typeof state.visualization === "string" && state.visualization.length > 0;
	const view = editorView(session, hasViz);
	rail.append(railMenu(doc, scaffold, part, view, running, hasViz));
	rail.append(hoogleSearch(doc));
	rail.append(pointfreeBox(doc, session));
	rail.append(megathreadLink(doc, state.year, state.day));
	rail.append(hackagePackages(doc));
	const actions = railActions(doc);
	for (const button of downloadButtons(doc, state, running)) actions.append(button);
	if (state.canAddPart2) actions.append(part2Button(doc, session.scaffolding === true));
	actions.append(scaffoldButton(doc, session.scaffolding === true, true));
	if (picture) actions.append(pictureButton(doc, hasPicture, { ...pictureRedo, rail: true }));
	rail.append(actions);
	if (view === "viz") {
		if (heading) work.append(heading);
		work.append(vizPane(doc, state, part));
	} else {
		work.append(cycleBar(doc, scaffold, session, part, state, heading));
		work.append(casePane(doc, scaffold, session, part, state.input ?? null, state));
	}
	columns.append(rail, work);
	return columns;
}

function puzzleHeading(doc, title, year, day) {
	const heading = doc.createElement("a");
	heading.id = "puzzle-title";
	heading.className = "puzzle-title";
	heading.href = `https://adventofcode.com/${year}/day/${day}`;
	heading.target = "_blank";
	heading.rel = "noreferrer";
	heading.textContent = title;
	return heading;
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

/** Pointfree under Hoogle. The result stays on this page. */
function pointfreeBox(doc, session) {
	const box = doc.createElement("div");
	box.className = "pointfree-box";
	const field = doc.createElement("div");
	field.className = "pointfree-field";
	const input = doc.createElement("textarea");
	input.id = "pointfree-input";
	input.rows = 2;
	input.placeholder = "f x = …";
	input.autocomplete = "off";
	input.spellcheck = false;
	input.setAttribute?.("aria-label", "Expression to make pointfree");
	const button = doc.createElement("button");
	button.id = "pointfree-run";
	button.type = "button";
	button.textContent = "Pointfree";
	button.disabled = session.pointfreeBusy === true;
	if (session.pointfreeBusy === true) button.setAttribute?.("aria-busy", "true");
	const result = doc.createElement("pre");
	result.id = "pointfree-result";
	result.className = "pointfree-result";
	result.hidden = true;
	field.append(input, button);
	box.append(field, result);
	return box;
}

/** Search for that day's solution megathread. The post id is not known ahead of time. */
export function megathreadHref(year, day) {
	const query = `title:"${year} Day ${day} Solutions"`;
	return `https://www.reddit.com/r/adventofcode/search/?q=${encodeURIComponent(query)}&restrict_sr=1&sort=new`;
}

function megathreadLink(doc, year, day) {
	const link = doc.createElement("a");
	link.id = "megathread";
	link.className = "rail-item";
	link.href = megathreadHref(year, day);
	link.target = "_blank";
	link.rel = "noreferrer";
	link.textContent = "Solution megathread";
	return link;
}

/**
 * Packages wasm32-wasi-ghc exposes, from `ghc-pkg list`. The hidden `ghc`
 * package is left out. Versions match the image built from haskell/toolchain.
 */
const HACKAGE_PACKAGES = [
	["array", "0.5.8.0"],
	["base", "4.22.1.0"],
	["binary", "0.8.9.3"],
	["bytestring", "0.12.2.0"],
	["Cabal", "3.16.1.0"],
	["Cabal-syntax", "3.16.1.0"],
	["case-insensitive", "1.2.2.0"],
	["clock", "0.8.4"],
	["containers", "0.8"],
	["deepseq", "1.5.2.0"],
	["directory", "1.3.10.1"],
	["exceptions", "0.10.12"],
	["extra", "1.8.1"],
	["file-io", "0.1.5"],
	["filepath", "1.5.5.0"],
	["ghc-bignum", "1.4"],
	["ghc-boot", "9.14.1.20260731"],
	["ghc-boot-th", "9.14.1.20260731"],
	["ghc-compact", "0.1.0.0"],
	["ghc-experimental", "9.1401.0"],
	["ghc-heap", "9.14.1.20260731"],
	["ghc-internal", "9.1401.0"],
	["ghc-platform", "0.1.0.0"],
	["ghc-prim", "0.13.1"],
	["ghc-toolchain", "0.1.0.0"],
	["ghci", "9.14.1.20260731"],
	["haddock-api", "2.33.0"],
	["haddock-library", "1.11.0"],
	["hashable", "1.5.1.0"],
	["haskeline", "0.8.4.1"],
	["hpc", "0.7.0.2"],
	["integer-gmp", "1.1"],
	["integer-logarithms", "1.0.5"],
	["megaparsec", "9.8.3"],
	["mtl", "2.3.1"],
	["os-string", "2.0.8"],
	["parsec", "3.1.18.0"],
	["parser-combinators", "1.3.1"],
	["pretty", "1.1.3.6"],
	["primitive", "0.9.1.0"],
	["process", "1.6.30.0"],
	["rts", "1.0.3"],
	["scientific", "0.3.10.0"],
	["semaphore-compat", "2.0.1"],
	["split", "0.2.5.1"],
	["stm", "2.5.3.1"],
	["system-cxx-std-lib", "1.0"],
	["template-haskell", "2.24.0.0"],
	["template-haskell-lift", "0.1.0.0"],
	["template-haskell-quasiquoter", "0.1.0.0"],
	["text", "2.1.4"],
	["time", "1.15"],
	["transformers", "0.6.3.0"],
	["unix", "2.8.8.0"],
	["unordered-containers", "0.2.21.1"],
	["vector", "0.13.2.0"],
	["vector-stream", "0.1.0.1"],
	["xhtml", "3000.2.2.1"],
];

/** Installed packages, collapsed, under the Hoogle search. */
function hackagePackages(doc) {
	const details = doc.createElement("details");
	details.id = "hackage-packages";
	details.className = "hackage-packages";
	const summary = doc.createElement("summary");
	summary.textContent = "Packages";
	const list = doc.createElement("ul");
	for (const [name, version] of HACKAGE_PACKAGES) {
		const item = doc.createElement("li");
		const link = doc.createElement("a");
		const id = `${name}-${version}`;
		link.href = `https://hackage.haskell.org/package/${id}`;
		link.target = "_blank";
		link.rel = "noopener noreferrer";
		link.textContent = id;
		item.append(link);
		list.append(item);
	}
	details.append(summary, list);
	return details;
}

function readHackageOpen(doc) {
	const list = doc.getElementById("hackage-packages");
	return list?.open === true;
}

function restoreHackageOpen(doc, open) {
	if (open !== true) return;
	const list = doc.getElementById("hackage-packages");
	if (list) list.open = true;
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

function readPointfree(doc) {
	const panel = doc.getElementById("panel");
	const field = findById(panel, "pointfree-input");
	const result = findById(panel, "pointfree-result");
	if (!field && !result) return null;
	const className = typeof result?.className === "string" ? result.className : "";
	const shown = result != null && result.hidden !== true;
	return {
		value: typeof field?.value === "string" ? field.value : "",
		focused: doc.activeElement === field,
		start: field?.selectionStart,
		end: field?.selectionEnd,
		result: shown ? (result.textContent ?? "") : "",
		failed: shown && className.split(/\s+/).includes("is-error"),
	};
}

function restorePointfree(doc, draft) {
	if (!draft) return;
	const panel = doc.getElementById("panel");
	const field = findById(panel, "pointfree-input");
	if (field) {
		if (draft.value !== "") field.value = draft.value;
		if (draft.focused && typeof field.focus === "function") {
			field.focus();
			if (typeof draft.start === "number" && typeof draft.end === "number") {
				field.selectionStart = draft.start;
				field.selectionEnd = draft.end;
			}
		}
	}
	const result = findById(panel, "pointfree-result");
	if (!result || draft.result === "") return;
	result.hidden = false;
	result.textContent = draft.result;
	result.className = draft.failed ? "pointfree-result is-error" : "pointfree-result";
}

function findById(root, id) {
	function walk(node) {
		if (!node || typeof node !== "object") return null;
		if (node.id === id) return node;
		const children = node.children;
		if (!children) return null;
		for (const child of children) {
			const found = walk(child);
			if (found) return found;
		}
		return null;
	}
	return walk(root);
}

function downloadButtons(doc, state, running) {
	const buttons = [];
	if (state.canDownloadPart1 || state.canDownloadInput) buttons.push(action(doc, "Download part 1", "part1"));
	if (state.canDownloadPart2) buttons.push(action(doc, "Download part 2", "page", 2));
	for (const button of buttons) button.disabled = running;
	return buttons;
}

function solveText(scaffold, session) {
	if (typeof session.solve === "string") return session.solve;
	return storedSolve(scaffold);
}

function showRun(doc, scaffold, session) {
	const running = session.running === true;
	const source = solveText(scaffold, session);
	const run = doc.getElementById("run");
	if (!run) return null;
	run.hidden = false;
	run.disabled = running || parserText(scaffold, session) === "" || source === "";
	run.textContent = running ? "Compiling" : "Compile and run";
	run.className = running ? "action is-working" : "action";
	if (running) run.setAttribute?.("aria-busy", "true");
	else run.removeAttribute?.("aria-busy");
	return run;
}

function solveCard(doc, scaffold, session, part) {
	const running = session.running === true;
	const source = solveText(scaffold, session);
	const result = session.results?.[part] ?? null;
	const stubCard = doc.createElement("section");
	stubCard.className = "stub-card is-focus";
	const head = doc.createElement("div");
	head.className = "stub-head";
	const stubHeading = doc.createElement("h2");
	stubHeading.textContent = "Solve.hs";
	head.append(stubHeading);
	const run = showRun(doc, scaffold, session);
	if (run) head.append(run);
	if (result?.reason === "compile") {
		const note = doc.createElement("p");
		note.id = "compile-notice";
		note.className = "compile-notice";
		note.textContent = "The compile failed.";
		head.append(note);
	}
	const editor = doc.createElement("div");
	editor.className = "stub-editor";
	const highlight = doc.createElement("pre");
	highlight.id = "stub-highlight";
	highlight.className = "stub-highlight";
	highlight.setAttribute?.("aria-hidden", "true");
	highlight.innerHTML = `${highlightHaskell(source)}\n`;
	const input = doc.createElement("textarea");
	input.id = "stub";
	input.className = "stub-input";
	input.value = source;
	input.readOnly = running;
	input.spellcheck = false;
	input.setAttribute?.("aria-label", "Solve.hs");
	editor.append(highlight, input);
	stubCard.append(head, editor, outputWindow(doc, result));
	return stubCard;
}

function cycleBar(doc, scaffold, session, part, state, heading) {
	const bar = doc.createElement("div");
	bar.className = "cycle";
	if (heading) bar.append(heading);
	const path = doc.createElement("p");
	path.id = "source-path";
	path.className = "source-path";
	const code = doc.createElement("code");
	code.textContent = `haskell/days/${state.year}/${state.day}`;
	path.append("Editing ", code);
	bar.append(path);
	const result = session.results?.[part] ?? null;
	const guesses = partGuesses(state, part);
	const status = officialStatus(result, guesses);
	const statusRow = doc.createElement("div");
	statusRow.className = "official-status-row";
	const statusText = doc.createElement("p");
	statusText.id = "official-status";
	statusText.className = `official-status is-${status}`;
	statusText.setAttribute?.("role", "status");
	statusText.setAttribute?.("aria-label", `Official input ${officialLabel(status).toLowerCase()}`);
	statusText.textContent = officialLabel(status);
	statusRow.append(statusText);
	const answer = result?.reason === "pass" && typeof result.answer === "string" ? result.answer : null;
	if (answer !== null) statusRow.append(officialAnswer(doc, answer));
	const time = officialTime(doc, result);
	if (time) statusRow.append(time);
	bar.append(statusRow);
	const why = officialFailure(result, guesses);
	if (why !== "") {
		const note = doc.createElement("p");
		note.id = "official-why";
		note.className = "official-why";
		note.textContent = why;
		bar.append(note);
	}
	const fixtures = (scaffold.fixtures ?? []).filter((fixture) => fixture.part === part);
	const picked = caseSelection(session.picked?.[part], fixtures, state.input != null);
	const tally = testTally(fixtures, picked, result, status, state.input != null);
	bar.append(tallyBar(doc, tally));
	const tools = doc.createElement("div");
	tools.className = "cycle-tools";
	const run = showRun(doc, scaffold, session);
	if (run) tools.append(run);
	if (result?.reason === "compile") {
		const note = doc.createElement("p");
		note.id = "compile-notice";
		note.className = "compile-notice";
		note.textContent = "The compile failed.";
		tools.append(note);
	}
	bar.append(tools);
	bar.append(outputWindow(doc, result, session.outputOpen === true));
	return bar;
}

function officialTime(doc, result) {
	const label = formatDuration(result?.officialMs);
	if (label === "") return null;
	const node = doc.createElement("p");
	node.id = "official-time";
	node.className = "official-time";
	node.textContent = label;
	node.setAttribute("aria-label", `Official input ran in ${label}`);
	return node;
}

function officialAnswer(doc, answer) {
	const row = doc.createElement("div");
	row.className = "official-row";
	const shown = doc.createElement("p");
	shown.id = "official-answer";
	shown.className = "official-answer";
	shown.textContent = answer;
	const copy = doc.createElement("button");
	copy.id = "copy-answer";
	copy.type = "button";
	const mark = doc.createElement("i");
	mark.className = "bi bi-check-lg copy-mark";
	mark.setAttribute("aria-hidden", "true");
	const labels = doc.createElement("span");
	labels.className = "copy-labels";
	const idle = doc.createElement("span");
	idle.className = "copy-word copy-word-idle";
	idle.textContent = "Copy";
	const done = doc.createElement("span");
	done.className = "copy-word copy-word-done";
	done.textContent = "Copied";
	done.setAttribute("aria-hidden", "true");
	labels.append(idle, done);
	const rule = doc.createElement("span");
	rule.className = "copy-rule";
	rule.setAttribute("aria-hidden", "true");
	copy.append(mark, labels, rule);
	row.append(shown, copy);
	return row;
}

function tallyBar(doc, tally) {
	const block = doc.createElement("div");
	block.className = "tally";
	block.id = "test-tally";
	const total = tally.passed + tally.failed + tally.skipped;
	const label = `${tally.passed} passed, ${tally.failed} failed, ${tally.skipped} skipped`;
	if (total > 0) {
		const bar = doc.createElement("div");
		bar.className = "tally-bar";
		bar.setAttribute?.("role", "img");
		bar.setAttribute?.("aria-label", label);
		bar.style.gridTemplateColumns = `${tally.passed}fr ${tally.failed}fr ${tally.skipped}fr`;
		for (const kind of ["passed", "failed", "skipped"]) {
			const segment = doc.createElement("span");
			segment.className = `tally-${kind}`;
			bar.append(segment);
		}
		block.append(bar);
	}
	const counts = doc.createElement("p");
	counts.className = "tally-counts";
	for (const [kind, text] of [
		["passed", `${tally.passed} passed`],
		["failed", `${tally.failed} failed`],
		["skipped", `${tally.skipped} skipped`],
	]) {
		const item = doc.createElement("span");
		item.className = `tally-count tally-${kind}`;
		item.textContent = text;
		counts.append(item);
	}
	block.append(counts);
	return block;
}

function outputWindow(doc, result, open) {
	const details = doc.createElement("details");
	details.id = "run-output";
	if (open) details.open = true;
	const summary = doc.createElement("summary");
	summary.textContent = "Output";
	const stdout = doc.createElement("pre");
	stdout.id = "run-stdout";
	const stderr = doc.createElement("pre");
	stderr.id = "run-stderr";
	if (result?.reason === "compile") {
		stdout.textContent = "";
		stderr.textContent = typeof result.output === "string" ? result.output : "";
	} else {
		stdout.textContent = typeof result?.stdout === "string" ? result.stdout : "";
		stderr.textContent = typeof result?.stderr === "string" ? result.stderr : "";
	}
	details.append(summary, stdout, stderr);
	return details;
}

function casePane(doc, scaffold, session, part, officialInput, state) {
	const running = session.running === true;
	const result = session.results?.[part] ?? null;
	const fixtures = (scaffold.fixtures ?? []).filter((fixture) => fixture.part === part);
	const picked = caseSelection(session.picked?.[part], fixtures, officialInput != null);
	return testCases(doc, fixtures, officialInput, result, picked, running, state, session, part);
}

function parserSource(scaffold) {
	return typeof scaffold?.parser === "string" ? scaffold.parser : "";
}

function parserText(scaffold, session) {
	if (typeof session.parser === "string") return session.parser;
	return parserSource(scaffold);
}

function parserStrip(doc, source, running) {
	const strip = doc.createElement("details");
	strip.className = "parser-strip";
	const summary = doc.createElement("summary");
	summary.textContent = "Parser and types";
	const editor = doc.createElement("div");
	editor.className = "parser-editor";
	const highlight = doc.createElement("pre");
	highlight.id = "parser-highlight";
	highlight.className = "parser-highlight";
	highlight.setAttribute?.("aria-hidden", "true");
	highlight.innerHTML = `${highlightHaskell(source)}\n`;
	const input = doc.createElement("textarea");
	input.id = "parser";
	input.className = "parser-input";
	input.value = source;
	input.readOnly = running === true;
	input.spellcheck = false;
	input.setAttribute?.("aria-label", "Parser and types");
	editor.append(highlight, input);
	strip.append(summary, editor);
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

/** Whether a details element in the current panel is open. Null when it is absent. */
function detailsOpen(root, id) {
	function walk(node) {
		if (!node || typeof node !== "object") return null;
		if (node.id === id) return node.open === true;
		const children = node.children;
		if (!children) return null;
		for (const child of children) {
			const found = walk(child);
			if (found !== null) return found;
		}
		return null;
	}
	return walk(root);
}

function isCallFixture(fixture) {
	return typeof fixture?.call === "string" && fixture.call !== "";
}

function caseSelection(saved, fixtures, hasInput) {
	const chosen = {};
	for (const fixture of fixtures) {
		chosen[fixture.name] = saved?.fixtures?.[fixture.name] !== false;
	}
	return { fixtures: chosen, official: Boolean(hasInput) && saved?.official !== false };
}

/** Fixtures Compile and run sends, including helper calls. */
export function casesToRun(fixtures, saved, hasInput) {
	const list = Array.isArray(fixtures) ? fixtures : [];
	const picked = caseSelection(saved, list, hasInput);
	return list.filter((fixture) => picked.fixtures[fixture.name] === true);
}

function testCases(doc, fixtures, officialInput, result, picked, running, state, session, part) {
	const section = doc.createElement("section");
	section.className = "test-cases";
	const head = doc.createElement("div");
	head.className = "cases-head";
	const heading = doc.createElement("h2");
	heading.textContent = `Part ${part} test cases`;
	head.append(heading);
	section.append(head);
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
	const examples = fixtures.filter((fixture) => !isCallFixture(fixture));
	const helpers = fixtures.filter((fixture) => isCallFixture(fixture));
	if (examples.length === 0) {
		const empty = doc.createElement("p");
		empty.className = "example-empty";
		empty.textContent = "This part has no examples.";
		section.append(empty);
	}
	for (const fixture of examples) section.append(fixtureCase(doc, fixture, result, picked, running));
	section.append(officialCase(doc, officialInput, result, picked.official === true, running, state, session, part));
	section.append(helperFold(doc, helpers, result, picked, running, session.helpersOpen === true));
	return section;
}

function fixtureCase(doc, fixture, result, picked, running) {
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
	return caseDetails(doc, {
		name: fixture.name,
		title: fixture.name,
		checked: picked.fixtures[fixture.name] === true,
		disabled: running,
		mark: judged?.ok === true ? "pass" : judged?.ok === false ? "fail" : "",
		body,
	});
}

function helperFold(doc, helpers, result, picked, running, open) {
	const details = doc.createElement("details");
	details.id = "helper-tests";
	details.className = "helper-tests";
	if (open) details.open = true;
	const summary = doc.createElement("summary");
	summary.textContent = helpers.length === 0 ? "Helper tests" : `Helper tests, ${helpers.length}`;
	const add = doc.createElement("button");
	add.id = "helper-tests-add";
	add.type = "button";
	add.className = "action";
	add.disabled = running;
	add.textContent = "Add helper tests";
	details.append(summary, add);
	if (helpers.length === 0) {
		const empty = doc.createElement("p");
		empty.className = "example-empty";
		empty.textContent = "No helper tests yet. Add them after you write a function in Solve.hs.";
		details.append(empty);
	}
	for (const fixture of helpers) details.append(fixtureCase(doc, fixture, result, picked, running));
	return details;
}

function callFixture(doc, fixture) {
	const block = doc.createElement("article");
	block.className = "test-case call-only";
	const title = doc.createElement("h3");
	title.textContent = fixture.name;
	const note = doc.createElement("p");
	note.className = "call-note";
	note.textContent = "Shown only. Not run.";
	block.append(title, field(doc, "Call", fixture.call, ""), field(doc, "Expected", fixture.expected, ""), note);
	return block;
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
	if (!hasInput) {
		const message = doc.createElement("p");
		message.textContent = "The official input is not downloaded yet.";
		body.append(message);
	}
	const guesses = partGuesses(state, part);
	const draft = guessDraft(session, part, result, guesses);
	const showGuess = answer !== null || guesses.some((guess) => guess.verdict === "correct") || session?.guessDrafts?.[part]?.edited === true;
	if (showGuess) body.append(guessPanel(doc, { draft, guesses, disabled: running }));
	const status = officialStatus(result, guesses);
	return caseDetails(doc, {
		name: "official",
		title: "Official input",
		checked: hasInput && checked,
		disabled: running || !hasInput,
		mark: status === "passed" ? "pass" : status === "failed" ? "fail" : "",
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

function part2Button(doc, scaffolding) {
	const button = doc.createElement("button");
	button.id = "part2-scaffold";
	button.type = "button";
	button.className = scaffolding ? "rail-item is-working" : "rail-item";
	button.dataset.scaffold = "part2";
	button.disabled = scaffolding;
	button.textContent = scaffolding ? "Adding part 2" : "Add part 2";
	if (scaffolding) button.setAttribute?.("aria-busy", "true");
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

function selectedPart(scaffold, session) {
	const listed = scaffold?.parts ?? [];
	const parts = new Set(listed.map((part) => part.part));
	if (parts.has(session.part)) return session.part;
	return listed[0]?.part ?? 1;
}

function editorView(session, hasViz) {
	if (session.view === "viz" && hasViz) return "viz";
	return "cases";
}

function viewName(tab) {
	if (tab === "test") return "cases";
	if (tab === "viz") return "viz";
	return "part";
}

function railMenu(doc, scaffold, part, view, running, hasViz) {
	const menu = doc.createElement("div");
	menu.className = "rail-menu";
	menu.append(partChoices(doc, scaffold, part, running), viewTabs(doc, view, running, hasViz));
	return menu;
}

function partChoices(doc, scaffold, part, running) {
	const parts = new Set((scaffold?.parts ?? []).map((item) => item.part));
	const field = doc.createElement("fieldset");
	field.className = "part-choice";
	field.setAttribute?.("aria-label", "Part");
	field.append(
		partChoice(doc, 1, part === 1, parts.size === 0 || parts.has(1), running),
		partChoice(doc, 2, part === 2, parts.has(2), running),
	);
	return field;
}

function partChoice(doc, part, selected, scaffolded, running) {
	const label = doc.createElement("label");
	label.htmlFor = `part-${part}`;
	const input = doc.createElement("input");
	input.type = "radio";
	input.name = "part";
	input.id = `part-${part}`;
	input.value = String(part);
	input.checked = selected;
	input.disabled = running || !scaffolded;
	const text = doc.createElement("span");
	text.textContent = `Part ${part}`;
	label.append(input, text);
	return label;
}

function viewTabs(doc, view, running, hasViz) {
	const tabs = doc.createElement("div");
	tabs.className = "view-tabs";
	tabs.setAttribute?.("role", "tablist");
	tabs.setAttribute?.("aria-label", "View");
	tabs.append(viewTab(doc, "test", "Test", view !== "viz", running));
	if (hasViz) tabs.append(viewTab(doc, "viz", "Visualization", view === "viz", running));
	return tabs;
}

function vizPane(doc, state, part) {
	const section = doc.createElement("section");
	section.className = "viz-stage";
	section.setAttribute?.("aria-label", "Visualization");
	const root = doc.createElement("div");
	root.id = "viz-root";
	root.dataset.src = state.visualization;
	root.dataset.part = String(part);
	section.append(root);
	return section;
}

const TAB_IDS = { code: "tab-code", test: "tab-test", viz: "tab-viz" };

function viewTab(doc, view, label, selected, running) {
	const button = doc.createElement("button");
	button.type = "button";
	button.id = TAB_IDS[view];
	button.dataset.view = view;
	button.textContent = label;
	button.disabled = running;
	button.setAttribute?.("role", "tab");
	button.setAttribute?.("aria-selected", selected ? "true" : "false");
	button.tabIndex = selected ? 0 : -1;
	return button;
}

async function startVisualization(doc, state, session) {
	const root = doc.getElementById("viz-root");
	const src = state?.visualization;
	if (!root || typeof src !== "string" || src.length === 0) return;
	const token = {};
	root.token = token;
	try {
		const mod = await import(src);
		if (root.token !== token) return;
		const input = typeof state.input === "string" ? state.input : "";
		const part = session?.part === 2 ? 2 : 1;
		const stop = mod.mount?.(root, { input, parts: [part] });
		if (root.token !== token) {
			if (typeof stop === "function") stop();
			return;
		}
		if (typeof stop === "function") root.stop = stop;
	} catch {
		if (root.token !== token) return;
		root.textContent = "The visualization did not start.";
	}
}

function parkRun(doc) {
	const run = doc.getElementById("run");
	const hold = doc.getElementById("run-hold");
	if (run && hold && run.parentElement !== hold) hold.append(run);
}

function boot(doc) {
	ensureThinkingStages(doc);
	const prompt = createSessionPrompt(doc);
	const keyPrompt = createKeyPrompt(doc);
	let state = null;
	let busy = false;
	let ticking = 0;
	let saveTimer = 0;
	let parseSaveTimer = 0;
	const bench = {
		part: 1,
		stubs: {},
		solve: null,
		parser: null,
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
	let scaffolding = false;
	let waitTimer = 0;
	let waitLabel = "Asking the model";
	let waitDetail = "";
	let waitStarted = 0;
	let thinkingTraces = emptyThinking();
	let thinkingActive = "";
	let thinkingGen = 0;
	let thinkingQueued = false;
	let scaffoldGen = 0;
	let scaffoldAbort = null;
	let scaffoldUrl = "/api/scaffold";
	let refreshGen = 0;
	let picturing = false;
	let pictureOffer = false;
	let pictureGen = 0;
	let pictureAbort = null;
	let runningStages = [];
	let rerun = false;
	let pointfreeBusy = false;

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

	doc.getElementById("panel").addEventListener("keydown", (event) => {
		const tab = event.target.closest?.("[data-view]");
		if (!tab || bench.running) return;
		const dir = event.key === "ArrowDown" || event.key === "ArrowRight" ? 1 : event.key === "ArrowUp" || event.key === "ArrowLeft" ? -1 : 0;
		if (dir === 0) return;
		const tabs = typeof tab.parentElement?.querySelectorAll === "function" ? [...tab.parentElement.querySelectorAll("[data-view]")] : [];
		if (tabs.length === 0) return;
		event.preventDefault();
		const index = tabs.indexOf(tab);
		const next = tabs[(index + dir + tabs.length) % tabs.length];
		bench.view = viewName(next.dataset.view);
		render(doc, state, session());
		doc.getElementById(next.id)?.focus?.();
	});

	doc.getElementById("panel").addEventListener("click", (event) => {
		if (event.target.closest?.("#picture-magnify")) {
			openPictureBox(doc);
			return;
		}
		const redo = event.target.closest?.("[data-picture='redo']");
		if (redo) {
			if (redo.disabled || picturing || scaffolding || bench.running) return;
			void beginPicture();
			return;
		}
		const scaffoldAction = event.target.closest?.("[data-scaffold]");
		if (scaffoldAction) {
			if (scaffoldAction.disabled || busy || bench.running) return;
			const path = scaffoldAction.dataset.scaffold === "part2" ? "/api/scaffold/part2" : "/api/scaffold";
			void beginScaffold(path);
			return;
		}
		const copy = event.target.closest?.("#copy-answer");
		if (copy) {
			void copyAnswer(doc, bench.results[bench.part]?.answer);
			return;
		}
		if (event.target.closest?.("#helper-tests-add")) {
			if (bench.running || scaffolding) return;
			void addHelperTests();
			return;
		}
		if (event.target.closest?.("#pointfree-run")) {
			event.preventDefault();
			if (pointfreeBusy || !state?.scaffold) return;
			void askPointfree();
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
		const viewTab = event.target.closest?.("[data-view]");
		if (viewTab) {
			if (viewTab.disabled || bench.running) return;
			const next = viewName(viewTab.dataset.view);
			if (bench.view !== next) {
				bench.view = next;
				render(doc, state, session());
			}
			doc.getElementById(viewTab.id)?.focus?.();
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
		if (input?.name === "part") {
			if (input.disabled || bench.running) return;
			const next = Number(input.value);
			if (next !== 1 && next !== 2) return;
			if (next !== bench.part) {
				bench.part = next;
				render(doc, state, session());
			}
			doc.getElementById(`part-${bench.part}`)?.focus?.();
			return;
		}
		if (!input?.dataset || bench.running || !state?.scaffold) return;
		const part = bench.part;
		const fixtures = (state.scaffold.fixtures ?? []).filter((item) => item.part === part);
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
		if (event.target?.id === "parser") {
			if (bench.running) return;
			bench.parser = event.target.value;
			const parserHighlight = doc.getElementById("parser-highlight");
			if (parserHighlight) parserHighlight.innerHTML = `${highlightHaskell(event.target.value)}\n`;
			scheduleParseSave(event.target.value);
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
			const highlightId = event.target?.id === "stub" ? "stub-highlight" : event.target?.id === "parser" ? "parser-highlight" : "";
			if (highlightId === "") return;
			const highlight = doc.getElementById(highlightId);
			if (!highlight) return;
			highlight.scrollTop = event.target.scrollTop;
			highlight.scrollLeft = event.target.scrollLeft;
		},
		true,
	);

	doc.getElementById("run").addEventListener("click", () => {
		void startRun();
	});

	if (typeof EventSource !== "undefined") {
		const watch = new EventSource("/api/watch");
		watch.addEventListener("message", (event) => {
			let change;
			try {
				change = JSON.parse(event.data);
			} catch {
				return;
			}
			if (!state || change.year !== state.year || change.day !== state.day) return;
			if (change.file !== "Solve.hs" && change.file !== "Parse.hs") return;
			if (scaffolding || !state.scaffold) return;
			if (change.empty === true) {
				const notice = doc.getElementById("notice");
				notice.dataset.hold = "empty";
				notice.classList.remove("quiet");
				notice.textContent = `${change.file} is empty, so it was not compiled.`;
				return;
			}
			void startRun();
		});
	}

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
		let addPart2 = false;
		try {
			if (target?.target === "part1") {
				const targets = [];
				if (state?.canDownloadPart1) targets.push({ target: "page", part: 1 });
				if (state?.canDownloadInput) targets.push({ target: "input" });
				const results = await runDownloads(io, prompt, targets);
				doc.getElementById("notice").textContent = results.map(describeResult).find((text) => text) ?? "";
				if (results.some((result) => result?.ok || result?.reason === "cached")) await refresh();
				return;
			}
			const result = await runDownload(io, prompt, target);
			doc.getElementById("notice").textContent = describeResult(result);
			if (result.ok || result.reason === "cached") await refresh();
			addPart2 = result.ok === true && target?.target === "page" && target?.part === 2 && state?.canAddPart2 === true;
		} finally {
			busy = false;
		}
		if (addPart2) await beginScaffold("/api/scaffold/part2");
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
				scaffoldUrl,
				{ year: state.year, day: state.day },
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
			parser: bench.parser,
			open: bench.open,
			results: bench.results,
			picked: bench.picked,
			view: bench.view,
			guessDrafts: bench.guessDrafts,
			scratchSelected: bench.scratchSelected,
			scratchDraft: bench.scratchDraft,
			scratchName: bench.scratchName,
			scaffolding,
			keepNotice: true,
			picturing,
			offerPictureRedo: pictureOffer,
			pointfreeBusy,
		};
	}

	async function askPointfree() {
		if (pointfreeBusy || !state?.scaffold) return;
		const panel = doc.getElementById("panel");
		const field = findById(panel, "pointfree-input");
		const source = typeof field?.value === "string" ? field.value : "";
		pointfreeBusy = true;
		render(doc, state, session());
		let result;
		try {
			result = await postJson("/api/pointfree", { source });
		} catch {
			result = { ok: false, message: "Pointfree could not be reached." };
		}
		pointfreeBusy = false;
		const current = doc.getElementById("panel");
		const pre = findById(current, "pointfree-result");
		if (pre) {
			pre.hidden = false;
			if (result?.ok === true && typeof result.result === "string") {
				pre.textContent = result.result;
				pre.className = "pointfree-result";
			} else {
				const message = typeof result?.message === "string" && result.message !== "" ? result.message : "Pointfree could not read that expression.";
				pre.textContent = message;
				pre.className = "pointfree-result is-error";
			}
		}
		const button = findById(current, "pointfree-run");
		if (button) {
			button.disabled = false;
			button.removeAttribute?.("aria-busy");
		}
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
		const stubFocused = doc.activeElement === stub;
		const start = stub?.selectionStart;
		const end = stub?.selectionEnd;
		const scrollTop = stub?.scrollTop;
		render(doc, state, session());
		const again = doc.getElementById("stub");
		if (!again) return;
		if (typeof scrollTop === "number") {
			again.scrollTop = scrollTop;
			const highlight = doc.getElementById("stub-highlight");
			if (highlight) highlight.scrollTop = scrollTop;
		}
		if (!stubFocused) return;
		again.focus();
		if (typeof start === "number" && typeof end === "number") {
			again.selectionStart = start;
			again.selectionEnd = end;
		}
	}

	function noteStageFailure(name, message) {
		if (!THINKING_STAGES.includes(name) || typeof message !== "string" || message === "" || message === "Stopped.") return;
		const current = typeof thinkingTraces?.[name] === "string" ? thinkingTraces[name] : "";
		const gap = current === "" || current.endsWith("\n") ? "" : "\n";
		thinkingTraces = noteThinking(thinkingTraces, { stage: name, thinking: `${gap}${message}` });
		queueThinking();
	}

	async function beginPicture() {
		if (picturing || scaffolding || bench.running || !state || state.locked || state.part1 === null) return;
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
					onStage(stage) {
						if (generation !== pictureGen) return;
						finishStage(stage?.stage);
						if (stage?.ok && typeof stage.picture === "string" && stage.picture !== "") {
							state = { ...state, picture: stage.picture };
							paintSession();
							return;
						}
						if (!stage?.ok) noteStageFailure(stage?.stage, stage?.message);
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

	async function beginScaffold(path = "/api/scaffold") {
		if (busy || bench.running || !state) return;
		scaffoldUrl = path;
		if (path === "/api/scaffold") {
			pictureGen += 1;
			pictureAbort?.abort();
			picturing = false;
		}
		const generation = ++scaffoldGen;
		scaffoldAbort?.abort();
		const controller = new AbortController();
		scaffoldAbort = controller;
		busy = true;
		scaffolding = true;
		let stoppedPicture = false;
		let solveFailure = "";
		let stageFailed = false;
		let keepNotice = false;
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
					const name = stage?.stage;
					finishStage(name);
					if (!stage?.ok) {
						const message = typeof stage?.message === "string" ? stage.message : "";
						if (message === "Stopped.") {
							if (name === "picture") stoppedPicture = true;
							return;
						}
						noteStageFailure(name, message);
						stageFailed = true;
						if (name === "solve" && message !== "") solveFailure = message;
						return;
					}
					if (name === "picture") {
						pictureOffer = true;
						if (typeof stage.picture === "string" && stage.picture !== "") {
							state = { ...state, picture: stage.picture };
						}
						paintSession();
						return;
					}
					if (name === "solve" || name === "parser" || name === "tests") {
						const previous = state?.scaffold?.solve;
						const previousParser = state?.scaffold?.parser;
						void refresh().then(() => {
							if (generation !== scaffoldGen) return;
							let replaced = false;
							if (name === "solve" && typeof previous === "string" && bench.solve === previous && state?.scaffold?.solve !== previous) {
								bench.solve = null;
								replaced = true;
							}
							if (
								name === "parser" &&
								typeof previousParser === "string" &&
								bench.parser === previousParser &&
								state?.scaffold?.parser !== previousParser
							) {
								bench.parser = null;
								replaced = true;
							}
							if (replaced) render(doc, state, session());
						});
					}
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
				keepNotice = true;
				stopWait(result.reason === "cancelled" ? describeResult(result) : (result.message ?? "The scaffold was not prepared."));
				return;
			}
			if (!stageFailed) clearThinking();
			const endNote = solveFailure || (stoppedPicture ? "Stopped." : "");
			if (endNote !== "") {
				keepNotice = true;
				stopWait(endNote);
			} else stopWait("");
		} catch (error) {
			if (generation !== scaffoldGen) return;
			if (isAbortError(error)) {
				if (solveFailure || stoppedPicture) {
					keepNotice = true;
					stopWait(solveFailure || "Stopped.");
				}
				return;
			}
			keepNotice = true;
			stopWait(error instanceof Error ? error.message : "The scaffold was not prepared.");
		} finally {
			if (generation !== scaffoldGen) return;
			busy = false;
			scaffolding = false;
			if (scaffoldAbort === controller) scaffoldAbort = null;
			runningStages = [];
			paintStageThinking(doc, thinkingTraces, thinkingActive, runningStages);
			if (!keepNotice) notice.dataset.hold = "";
			paintSession();
		}
	}

	function scheduleParseSave(source) {
		window.clearTimeout(parseSaveTimer);
		parseSaveTimer = window.setTimeout(() => {
			void postJson("/api/scaffold/parse", { year: state.year, day: state.day, source }).then((result) => {
				if (scaffolding) return;
				const notice = doc.getElementById("notice");
				if (!result.ok && !bench.running) {
					notice.dataset.hold = "save";
					notice.classList.remove("quiet");
					notice.textContent = result.message ?? "Parse.hs was not saved.";
					return;
				}
				if (result.ok && notice.dataset.hold === "save") {
					notice.dataset.hold = "";
					notice.textContent = "";
				}
			});
		}, 400);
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
		if (!state?.scaffold) return;
		if (bench.running) {
			rerun = true;
			return;
		}
		window.clearTimeout(saveTimer);
		window.clearTimeout(parseSaveTimer);
		const part = bench.part;
		const shared = typeof state.scaffold.solve === "string";
		const source = shared
			? (typeof bench.solve === "string" ? bench.solve : state.scaffold.solve)
			: (bench.stubs[part] ?? "");
		const parser = typeof bench.parser === "string" ? bench.parser : (state.scaffold.parser ?? "");
		const fixtures = (state.scaffold.fixtures ?? []).filter((fixture) => fixture.part === part);
		const picked = caseSelection(bench.picked[part], fixtures, state.input != null);
		const selected = casesToRun(fixtures, bench.picked[part], state.input != null);
		const calls = selected
			.filter((fixture) => typeof fixture.call === "string" && fixture.call !== "")
			.map((fixture) => fixture.call);
		bench.running = true;
		const notice = doc.getElementById("notice");
		notice.dataset.hold = "run";
		notice.classList.add("quiet");
		notice.textContent = "Compiling.";
		render(doc, state, session());
		try {
			const outcome = await executeBench(
				{
					fixtures: selected,
					official: state.input ?? null,
					runOfficial: picked.official,
					open: bench.open[part] ?? null,
					switched: calls.length > 0,
				},
				{
					compile: () =>
						postJson("/api/run", {
							year: state.year,
							day: state.day,
							part,
							parser,
							...(shared ? { source } : { stub: source }),
							...(calls.length > 0 ? { calls } : {}),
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
			if (notice.dataset.hold === "run") {
				notice.textContent = "";
				notice.classList.remove("quiet");
			}
		} catch (error) {
			notice.classList.remove("quiet");
			notice.textContent = error instanceof Error ? error.message : "The run failed.";
		} finally {
			bench.running = false;
			if (notice.dataset.hold === "run") notice.dataset.hold = "";
			render(doc, state, session());
			if (rerun) {
				rerun = false;
				void startRun();
			}
		}
	}

	async function addHelperTests() {
		if (bench.running || !state?.scaffold) return;
		const part = bench.part;
		bench.running = true;
		const notice = doc.getElementById("notice");
		notice.dataset.hold = "helpers";
		notice.classList.add("quiet");
		notice.textContent = "Adding helper tests.";
		render(doc, state, session());
		try {
			const result = await postJson("/api/helpers", { year: state.year, day: state.day, part });
			if (!result.ok) {
				notice.classList.remove("quiet");
				notice.textContent = result.message ?? "Helper tests were not added.";
				if (result.reason === "compile" || result.reason === "busy") {
					const output = typeof result.output === "string" ? result.output : (result.message ?? "");
					if (result.reason === "compile") {
						bench.results[part] = { ok: false, reason: "compile", output, fixtures: [], answer: null, stdout: "", stderr: output };
					}
					const shown = doc.getElementById("run-output");
					if (shown) shown.open = true;
				}
				return;
			}
			const added = Array.isArray(result.added) ? result.added.length : 0;
			const skipped = Array.isArray(result.skipped) ? result.skipped.length : 0;
			notice.textContent = added === 0 ? "No new helper tests." : `Added ${added} helper test${added === 1 ? "" : "s"}.`;
			if (skipped > 0) notice.textContent = `${notice.textContent} ${skipped} could not be called.`;
			const fold = doc.getElementById("helper-tests");
			if (fold) fold.open = true;
			await refresh();
		} catch (error) {
			notice.classList.remove("quiet");
			notice.textContent = error instanceof Error ? error.message : "Helper tests were not added.";
		} finally {
			bench.running = false;
			if (notice.dataset.hold === "helpers") notice.dataset.hold = "";
			const fold = doc.getElementById("helper-tests");
			if (fold) fold.open = true;
			render(doc, state, session());
			if (rerun) {
				rerun = false;
				void startRun();
			}
		}
	}

	async function refresh() {
		const generation = ++refreshGen;
		const params = new URLSearchParams(location.search);
		const query = new URLSearchParams();
		if (params.get("year")) query.set("year", params.get("year"));
		if (params.get("day")) query.set("day", params.get("day"));
		const response = await fetch(`/api/day?${query}`);
		const next = await response.json();
		if (generation !== refreshGen) return;
		if (!response.ok) {
			doc.getElementById("notice").textContent = next.message ?? "That day is not available.";
			return;
		}
		const changed = !state || state.year !== next.year || state.day !== next.day;
		state = next;
		if (changed) {
			pictureOffer = false;
			pictureGen += 1;
			pictureAbort?.abort();
			picturing = false;
			runningStages = [];
			paintStageThinking(doc, thinkingTraces, thinkingActive, runningStages);
			const parts = state.scaffold?.parts ?? [];
			bench.part = parts.some((part) => part.part === 1) ? 1 : (parts[0]?.part ?? 1);
			bench.stubs = Object.fromEntries(parts.map((part) => [part.part, part.stub]));
			bench.parser = null;
			if (typeof bench.solve !== "string") bench.solve = null;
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

let copyHold = 0;

function resetCopyButton(button) {
	button.classList.remove("is-copied");
	button.querySelector?.(".copy-word-idle")?.removeAttribute?.("aria-hidden");
	button.querySelector?.(".copy-word-done")?.setAttribute?.("aria-hidden", "true");
}

function showCopied(button) {
	if (!button?.classList) return;
	const idle = button.querySelector?.(".copy-word-idle");
	const done = button.querySelector?.(".copy-word-done");
	button.classList.remove("is-copied");
	void button.offsetWidth;
	button.classList.add("is-copied");
	idle?.setAttribute?.("aria-hidden", "true");
	done?.removeAttribute?.("aria-hidden");
	window.clearTimeout(copyHold);
	copyHold = window.setTimeout(() => resetCopyButton(button), 2400);
}

function clearCopied(button) {
	if (!button?.classList) return;
	window.clearTimeout(copyHold);
	resetCopyButton(button);
}

async function copyAnswer(doc, answer) {
	const notice = doc.getElementById("notice");
	const button = doc.getElementById("copy-answer");
	if (typeof answer !== "string") return;
	try {
		await navigator.clipboard.writeText(answer);
		notice.classList.add("quiet");
		notice.textContent = "Copied.";
		showCopied(button);
	} catch {
		clearCopied(button);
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
