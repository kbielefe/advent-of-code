import { executeBench } from "./bench.js";
import { highlightHaskell } from "./highlight.js";
import { renderSnow } from "./snow.js";
import { runStdin } from "./wasm-run.js";

export function needsSession(result) {
	return result?.ok === false && result.reason === "no-session";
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

export function render(doc, state, session = {}) {
	doc.getElementById("title").textContent = `December ${state.day}`;
	doc.getElementById("year-label").textContent = String(state.year);
	const note = doc.getElementById("note");
	note.textContent = state.locked ? `Unlocks ${state.unlocksAt}` : "";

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
	const run = doc.getElementById("run");
	if (run) {
		run.hidden = scaffold === null;
		run.disabled = running;
	}
	const main = doc.querySelector?.("main");
	if (main?.classList) main.classList.toggle("bench-open", scaffold !== null);

	const panel = doc.getElementById("panel");
	panel.className = scaffold ? "bench-panel" : "card";
	panel.replaceChildren();
	if (state.locked) {
		const countdown = doc.createElement("p");
		countdown.id = "countdown";
		const left = Date.parse(state.unlocksAt) - Date.parse(state.now);
		countdown.textContent = left > 0 ? `Unlocks in ${formatRemaining(left)}` : "Unlocks soon";
		panel.append(countdown);
	}

	const buttons = [];
	if (state.canDownloadPart1) buttons.push(action(doc, "Download part 1", "page", 1));
	if (state.canDownloadPart2) buttons.push(action(doc, "Download part 2", "page", 2));
	if (state.canDownloadInput) buttons.push(action(doc, "Download input", "input"));
	if (buttons.length > 0) {
		const actions = doc.createElement("div");
		actions.className = "actions";
		for (const button of buttons) button.disabled = running;
		actions.append(...buttons);
		panel.append(actions);
	}

	if (!scaffold) {
		if (!state.locked) {
			const empty = doc.createElement("p");
			empty.id = "no-scaffold";
			empty.textContent = "This day has no scaffold yet, so there is nothing to edit.";
			panel.append(empty);
		}
		if (state.part1 !== null) panel.append(stored(doc, "Part 1", state.part1));
		if (state.part2 !== null) panel.append(stored(doc, "Part 2", state.part2));
		if (state.input !== null) panel.append(stored(doc, "Input", state.input));
	} else {
		panel.append(renderBench(doc, scaffold, session));
	}

	if (session.keepNotice !== true) {
		const notice = doc.getElementById("notice");
		notice.textContent = state.throttle ? `${state.throttle.timeLeft} left before the next request.` : "";
	}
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

function renderBench(doc, scaffold, session) {
	const parts = new Set(scaffold.parts.map((part) => part.part));
	const part = parts.has(session.part) ? session.part : (scaffold.parts[0]?.part ?? 1);
	const running = session.running === true;
	const stub = session.stubs?.[part] ?? scaffold.parts.find((item) => item.part === part)?.stub ?? "";
	const result = session.results?.[part] ?? null;
	const fixtures = scaffold.fixtures.filter((fixture) => fixture.part === part);
	const openName = result?.open ?? session.open?.[part] ?? fixtures[0]?.name ?? null;

	const stack = doc.createElement("div");
	stack.className = "bench-stack";

	const tabs = doc.createElement("div");
	tabs.className = "part-tabs";
	tabs.setAttribute?.("role", "tablist");
	tabs.append(partTab(doc, 1, part, parts.has(1), running), partTab(doc, 2, part, parts.has(2), running));
	stack.append(tabs);

	const grid = doc.createElement("div");
	grid.className = "bench";

	const code = doc.createElement("div");
	code.className = "bench-code";
	const strip = doc.createElement("section");
	strip.className = "parser-strip";
	const stripLabel = doc.createElement("p");
	stripLabel.textContent = "Parser and types · read only";
	const parser = doc.createElement("pre");
	parser.id = "parser";
	const parserText = scaffold.parser.trim() === "" ? "The parser is not in the store yet." : scaffold.parser;
	parser.innerHTML = highlightHaskell(parserText);
	strip.append(stripLabel, parser);
	code.append(strip);

	const stubCard = doc.createElement("section");
	stubCard.className = "stub-card";
	const stubHeading = doc.createElement("h2");
	stubHeading.textContent = "Stub";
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
	input.setAttribute?.("aria-label", "Answer stub");
	editor.append(highlight, input);
	stubCard.append(stubHeading, editor);
	code.append(stubCard);

	const side = doc.createElement("div");
	side.className = "bench-side";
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
		side.append(error);
	} else {
		side.append(fixtureColumn(doc, fixtures, result, openName, running));
	}

	grid.append(code, side);
	stack.append(grid);
	return stack;
}

function partTab(doc, part, selected, scaffolded, running) {
	const button = doc.createElement("button");
	button.type = "button";
	button.id = `tab-${part}`;
	button.dataset.partTab = String(part);
	button.textContent = `Part ${part}`;
	button.disabled = running || !scaffolded;
	button.setAttribute?.("role", "tab");
	button.setAttribute?.("aria-selected", part === selected ? "true" : "false");
	if (!scaffolded) button.setAttribute?.("aria-disabled", "true");
	return button;
}

function fixtureColumn(doc, fixtures, result, openName, running) {
	const column = doc.createElement("div");
	column.className = "bench-fixtures";
	if (fixtures.length === 0) {
		const empty = doc.createElement("p");
		empty.textContent = "This part has no fixtures.";
		column.append(empty);
	} else {
		const rail = doc.createElement("div");
		rail.className = "fixture-rail";
		for (const fixture of fixtures) {
			const judged = result?.fixtures?.find((item) => item.name === fixture.name);
			const button = doc.createElement("button");
			button.type = "button";
			button.dataset.fixture = fixture.name;
			button.disabled = running;
			if (fixture.name === openName) button.setAttribute?.("aria-current", "true");
			const name = doc.createElement("span");
			name.textContent = fixture.name;
			const mark = doc.createElement("span");
			if (judged?.ok === true) {
				mark.className = "mark-pass";
				mark.textContent = "pass";
			} else if (judged?.ok === false) {
				mark.className = "mark-fail";
				mark.textContent = "fail";
			}
			button.append(name, mark);
			rail.append(button);
		}
		column.append(rail);

		const fixture = fixtures.find((item) => item.name === openName) ?? fixtures[0];
		const judged = result?.fixtures?.find((item) => item.name === fixture.name);
		const card = doc.createElement("section");
		card.className = "fixture-case";
		const heading = doc.createElement("h2");
		heading.textContent = fixture.name;
		const fields = doc.createElement("div");
		fields.className = "fixture-fields";
		fields.append(
			field(doc, "Input", fixture.input, ""),
			field(doc, "Expected", fixture.expected, ""),
			field(doc, "Actual", judged?.actual ?? "Not run", judged ? (judged.ok ? "mark-pass" : "mark-fail") : ""),
		);
		card.append(heading, fields);
		if (judged && !judged.ok && judged.why) {
			const why = doc.createElement("p");
			why.className = "fixture-why";
			why.textContent = judged.why;
			card.append(why);
		}
		column.append(card);
	}
	column.append(officialBlock(doc, result));
	return column;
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

function officialBlock(doc, result) {
	const held = doc.createElement("section");
	held.className = "official";
	const heading = doc.createElement("h2");
	heading.textContent = "Official input";
	held.append(heading);
	if (result?.reason === "pass" && typeof result.answer === "string") {
		const row = doc.createElement("div");
		row.className = "official-row";
		const answer = doc.createElement("p");
		answer.id = "official-answer";
		answer.className = "official-answer";
		answer.textContent = result.answer;
		const copy = doc.createElement("button");
		copy.id = "copy-answer";
		copy.type = "button";
		copy.textContent = "Copy";
		row.append(answer, copy);
		held.append(row);
		return held;
	}
	const message = doc.createElement("p");
	if (result?.reason === "no-input") message.textContent = "The official input is not downloaded yet.";
	else if (result?.reason === "official") message.textContent = result.output || "The official input did not run.";
	else message.textContent = "Shown when every fixture passes.";
	held.append(message);
	return held;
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

function stored(doc, label, text) {
	const block = doc.createElement("section");
	block.className = "stored";
	const heading = doc.createElement("h3");
	heading.textContent = label;
	const pre = doc.createElement("pre");
	pre.textContent = text;
	block.append(heading, pre);
	return block;
}

function boot(doc) {
	const prompt = createSessionPrompt(doc);
	let state = null;
	let busy = false;
	let ticking = 0;
	let saveTimer = 0;
	const bench = { part: 1, stubs: {}, open: {}, results: {}, running: false };

	doc.getElementById("panel").addEventListener("click", (event) => {
		const copy = event.target.closest?.("#copy-answer");
		if (copy) {
			void copyAnswer(doc, bench.results[bench.part]?.answer);
			return;
		}
		const tab = event.target.closest?.("[data-part-tab]");
		if (tab) {
			if (tab.disabled || bench.running) return;
			bench.part = Number(tab.dataset.partTab);
			render(doc, state, session());
			return;
		}
		const fixture = event.target.closest?.("[data-fixture]");
		if (fixture) {
			if (fixture.disabled || bench.running) return;
			bench.open[bench.part] = fixture.dataset.fixture;
			if (bench.results[bench.part]) bench.results[bench.part] = { ...bench.results[bench.part], open: fixture.dataset.fixture };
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

	doc.getElementById("panel").addEventListener("input", (event) => {
		if (event.target?.id !== "stub" || bench.running) return;
		bench.stubs[bench.part] = event.target.value;
		const highlight = doc.getElementById("stub-highlight");
		if (highlight) highlight.innerHTML = `${highlightHaskell(event.target.value)}\n`;
		scheduleSave(bench.part, event.target.value);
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
	};

	function session() {
		return {
			running: bench.running,
			part: bench.part,
			stubs: bench.stubs,
			open: bench.open,
			results: bench.results,
			keepNotice: true,
		};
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
		const fixtures = state.scaffold.fixtures.filter((fixture) => fixture.part === part);
		bench.running = true;
		const notice = doc.getElementById("notice");
		notice.dataset.hold = "run";
		notice.classList.add("quiet");
		notice.textContent = "Compiling.";
		render(doc, state, session());
		try {
			const outcome = await executeBench(
				{ fixtures, official: state.input, open: bench.open[part] ?? null },
				{
					compile: () => postJson("/api/run", { year: state.year, day: state.day, part, stub: bench.stubs[part] ?? "" }),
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
			const parts = state.scaffold?.parts ?? [];
			bench.part = parts.some((part) => part.part === 1) ? 1 : (parts[0]?.part ?? 1);
			bench.stubs = Object.fromEntries(parts.map((part) => [part.part, part.stub]));
			bench.open = {};
			bench.results = {};
			bench.running = false;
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
