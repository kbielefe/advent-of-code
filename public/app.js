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

export function render(doc, state) {
	doc.getElementById("title").textContent = `December ${state.day}`;
	doc.getElementById("year-label").textContent = String(state.year);
	const note = doc.getElementById("note");
	note.textContent = state.locked ? `Unlocks ${state.unlocksAt}` : "";

	const prev = doc.getElementById("prev");
	const next = doc.getElementById("next");
	prev.disabled = state.prev === null;
	next.disabled = state.next === null;
	prev.dataset.year = state.prev ? String(state.prev.year) : "";
	prev.dataset.day = state.prev ? String(state.prev.day) : "";
	next.dataset.year = state.next ? String(state.next.year) : "";
	next.dataset.day = state.next ? String(state.next.day) : "";

	const panel = doc.getElementById("panel");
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
		actions.append(...buttons);
		panel.append(actions);
	}

	if (state.part1 !== null) panel.append(stored(doc, "Part 1", state.part1));
	if (state.part2 !== null) panel.append(stored(doc, "Part 2", state.part2));
	if (state.input !== null) panel.append(stored(doc, "Input", state.input));

	const notice = doc.getElementById("notice");
	notice.textContent = state.throttle ? `${state.throttle.timeLeft} left before the next request.` : "";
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

	doc.getElementById("panel").addEventListener("click", (event) => {
		const button = event.target.closest?.("[data-target]");
		if (!button || busy) return;
		const target = {
			target: button.dataset.target,
			part: button.dataset.part ? Number(button.dataset.part) : undefined,
		};
		void beginDownload(target);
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

	async function refresh() {
		const params = new URLSearchParams(location.search);
		const query = new URLSearchParams();
		if (params.get("year")) query.set("year", params.get("year"));
		if (params.get("day")) query.set("day", params.get("day"));
		const response = await fetch(`/api/day?${query}`);
		state = await response.json();
		if (!response.ok) {
			doc.getElementById("notice").textContent = state.message ?? "That day is not available.";
			return;
		}
		render(doc, state);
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

function renderSnow(doc) {
	const snow = doc.getElementById("snow");
	if (!snow || window.matchMedia("(prefers-reduced-motion: reduce)").matches) return;
	if (snow.childElementCount > 0) return;
	const count = 30;
	const rng = seededRandom(42);
	const flakes = [];
	for (let index = 0; index < count; index += 1) {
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

if (typeof document !== "undefined") boot(document);
