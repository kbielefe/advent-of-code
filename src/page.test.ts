import { describe, expect, test } from "vitest";
import {
	createKeyPrompt,
	createSessionPrompt,
	describeResult,
	formatClock,
	needsKey,
	needsSession,
	emptyThinking,
	noteThinking,
	collapseThinkingStage,
	paintStageThinking,
	paintThinking,
	paintWait,
	drawingFailureCopy,
	drawingModuleSource,
	drawingInputsKey,
	drawingSample,
	drawingSource,
	exampleSample,
	mergeReview,
	mountDrawing,
	readScaffoldResponse,
	render,
	runDownload,
	runScaffold,
	scaffoldCount,
	scaffoldLabel,
	openPictureBox,
	pictureSrc,
	puzzleTitle,
	syncPictureBox,
	THINKING_LIMIT,
} from "../public/app.js";

const unlocked = {
	year: 2025,
	day: 3,
	now: "2025-12-03T05:00:00.000Z",
	unlocksAt: "2025-12-03T05:00:00.000Z",
	locked: false,
	part1: null,
	part2: null,
	input: null,
	canDownloadPart1: true,
	canDownloadPart2: false,
	canDownloadInput: true,
	prev: { year: 2025, day: 2 },
	next: { year: 2025, day: 4 },
	throttle: null,
};

describe("workshop page", () => {
	test("asks for the session cookie only when a download would send a request", async () => {
		const asked: string[] = [];
		const saved: string[] = [];
		let downloads = 0;
		const result = await runDownload(io(), prompt(asked, ["  abc123\n"]), { target: "page", part: 1 });
		expect(result).toEqual({ ok: true, text: "<article>one</article>" });
		expect(asked).toEqual(["open", "close"]);
		expect(saved).toEqual(["  abc123\n"]);
		expect(downloads).toBe(2);

		function io() {
			return {
				async download() {
					downloads += 1;
					if (downloads === 1) return { ok: false, reason: "no-session" };
					return { ok: true, text: "<article>one</article>" };
				},
				async saveSession(sessionId: string) {
					saved.push(sessionId);
					return { ok: true };
				},
			};
		}
	});

	test("cancel stores nothing and does not send the request", async () => {
		let downloads = 0;
		let saves = 0;
		const result = await runDownload(
			{
				async download() {
					downloads += 1;
					return { ok: false, reason: "no-session" };
				},
				async saveSession() {
					saves += 1;
					return { ok: true };
				},
			},
			prompt([], [null]),
			{ target: "input" },
		);
		expect(result).toEqual({ ok: false, reason: "cancelled" });
		expect(downloads).toBe(1);
		expect(saves).toBe(0);
	});

	test("a refused cookie stays in the dialog until a valid one is saved", async () => {
		const errors: string[] = [];
		const saved: string[] = [];
		const result = await runDownload(
			{
				async download(target: { target: string }) {
					saved.push(`download:${target.target}`);
					if (saved.length === 1) return { ok: false, reason: "no-session" };
					return { ok: true, text: "10\n" };
				},
				async saveSession(sessionId: string) {
					saved.push(`save:${sessionId}`);
					if (sessionId === "nope") return { ok: false, message: "session id must be hex" };
					return { ok: true };
				},
			},
			{
				open() {},
				showError(message: string) {
					errors.push(message);
				},
				entry: answers(["nope", "abc"]),
				close() {},
			},
			{ target: "input" },
		);
		expect(result).toEqual({ ok: true, text: "10\n" });
		expect(errors).toEqual(["session id must be hex"]);
		expect(saved).toEqual(["download:input", "save:nope", "save:abc", "download:input"]);
	});

	test("locked, cached, and throttled clicks do not ask", async () => {
		for (const reason of ["locked", "cached", "throttled", "part-2-needs-part-1"] as const) {
			let opened = false;
			const result = await runDownload(
				{
					async download() {
						return reason === "throttled"
							? { ok: false, reason, timeLeft: "5 minutes", remainingMs: 1, retryAt: "2025-12-03T05:15:00.000Z" }
							: { ok: false, reason, unlocksAt: unlocked.unlocksAt };
					},
					async saveSession() {
						throw new Error("save should not be called");
					},
				},
				{
					open() {
						opened = true;
					},
					showError() {},
					async entry() {
						throw new Error("entry should not be called");
					},
					close() {},
				},
				{ target: "page", part: 1 },
			);
			expect(opened, reason).toBe(false);
			expect(needsSession(result)).toBe(false);
		}
	});

	test("an unlocked day shows the stored scenario picture", () => {
		const page = fakeDocument();
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false, picture: "abc" });
		const image = find(page, "scenario-picture");
		expect(image?.tag).toBe("img");
		expect(image?.alt).toBe("Scenario picture");
		expect(image?.src.startsWith("data:image/png;base64,")).toBe(true);
		expect(image?.src).toBe("data:image/png;base64,abc");
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false, picture: "/9j/still" });
		expect(find(page, "scenario-picture")?.src).toBe("data:image/jpeg;base64,/9j/still");
		expect(pictureSrc("abc")).toBe("data:image/png;base64,abc");
		expect(find(page, "scenario-empty")).toBeUndefined();
		expect(find(page, "picture-redo")?.textContent).toBe("Regenerate picture");
		expect(find(page, "picture-redo")?.disabled).toBe(false);
		const magnify = find(page, "picture-magnify");
		expect(magnify?.tag).toBe("button");
		expect(magnify?.children.some((node) => node.id === "scenario-picture")).toBe(true);
		expect(walk(magnify ?? null).some((node) => node.className === "bi bi-search")).toBe(true);
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false, picture: "abc" }, { picturing: true });
		expect(find(page, "picture-redo")?.textContent).toBe("Regenerating");
		expect(find(page, "picture-redo")?.disabled).toBe(true);
	});

	test("an unlocked day without a picture offers to make one", () => {
		const page = fakeDocument();
		render(page, unlocked);
		expect(find(page, "scenario-placeholder")).toBeUndefined();
		expect(find(page, "scenario-picture")).toBeUndefined();
		expect(find(page, "picture-redo")).toBeUndefined();
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false });
		expect(find(page, "scenario-placeholder")?.alt).toBe("Elves preparing a puzzle");
		expect(find(page, "scenario-placeholder")?.src).toBe("/scenario-placeholder.jpg");
		expect(find(page, "picture-magnify")?.tag).toBe("button");
		expect(find(page, "picture-redo")?.textContent).toBe("Make the picture");
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false }, { picturing: true });
		expect(find(page, "picture-redo")?.textContent).toBe("Making the picture");
		expect(find(page, "picture-redo")?.disabled).toBe(true);
	});

	test("a locked day does not show the scenario picture", () => {
		const page = fakeDocument();
		render(page, {
			...unlocked,
			locked: true,
			canDownloadPart1: false,
			canDownloadInput: false,
			now: "2025-12-03T04:00:00.000Z",
			picture: "abc",
		});
		expect(find(page, "scenario-picture")).toBeUndefined();
		expect(find(page, "picture-magnify")).toBeUndefined();
		expect(find(page, "scenario-empty")).toBeUndefined();
	});

	test("the magnifier opens the picture in a shadowbox and closes when the still is gone", () => {
		const image = { id: "", src: "", alt: "" };
		const box = {
			open: false,
			children: [] as unknown[],
			append(node: unknown) {
				this.children.push(node);
			},
			showModal() {
				this.open = true;
			},
			close() {
				this.open = false;
			},
		};
		let source: { src: string; alt: string } | null = { src: "data:image/png;base64,abc", alt: "Scenario picture" };
		const doc = {
			getElementById(id: string) {
				if (id === "picture-box") return box;
				if (id === "picture-box-image") return image.id === "" ? null : image;
				if (id === "scenario-picture") return source;
				return null;
			},
			createElement() {
				return image;
			},
		};
		openPictureBox(doc);
		expect(box.open).toBe(true);
		expect(image.id).toBe("picture-box-image");
		expect(image.src).toBe("data:image/png;base64,abc");
		expect(image.alt).toBe("Scenario picture");
		source = { src: "data:image/jpeg;base64,/9j/still", alt: "Scenario picture" };
		syncPictureBox(doc);
		expect(image.src).toBe("data:image/jpeg;base64,/9j/still");
		expect(box.open).toBe(true);
		source = null;
		syncPictureBox(doc);
		expect(box.open).toBe(false);
		openPictureBox(doc);
		expect(box.open).toBe(false);
	});

	test("before unlock the page has a countdown and no download", () => {
		const page = fakeDocument();
		render(page, {
			...unlocked,
			locked: true,
			canDownloadPart1: false,
			canDownloadInput: false,
			now: "2025-12-03T04:00:00.000Z",
		});
		expect(targets(page)).toEqual([]);
		expect(walk(page.getElementById("panel")).find((node) => node.id === "countdown")?.textContent).toBe("Unlocks in 1 hour");
		expect(page.getElementById("note")?.textContent).toContain(unlocked.unlocksAt);
	});

	test("after unlock the page offers each download once and shows stored text as text", () => {
		const page = fakeDocument();
		render(page, {
			...unlocked,
			part1: "<article>not html</article>",
			canDownloadPart1: false,
			canDownloadPart2: true,
		});
		expect(targets(page)).toEqual(["page:2", "input"]);
		const stored = walk(page.getElementById("panel")).find((node) => node.textContent === "<article>not html</article>");
		expect(stored?.textContent).toBe("<article>not html</article>");
		expect(walk(page.getElementById("panel")).some((node) => node.className === "part-html")).toBe(false);
	});

	test("renders one puzzle part without the site chrome", () => {
		const page = fakeDocument();
		const article = `<article class="day-desc"><h2>--- Day 3: Widgets ---</h2><p>Count the <em>widgets</em>.</p></article>`;
		const raw = `<header>site header</header>${article}<footer>site footer</footer><script>alert(1)</script>`;
		render(page, {
			...unlocked,
			part1: raw,
			part1Html: article,
			canDownloadPart1: false,
			canDownloadPart2: true,
		});
		const view = walk(page.getElementById("panel")).find((node) => node.className === "part-html");
		expect(view?.innerHTML).toBe(article);
		expect(view?.innerHTML).not.toContain("site header");
		expect(view?.innerHTML).not.toContain("<script");
		expect(walk(page.getElementById("panel")).some((node) => node.textContent?.includes("site header"))).toBe(false);
		expect(find(page, "puzzle-title")?.textContent).toBe("Widgets");
		expect(page.getElementById("title")?.textContent).toBe("December 3");
	});

	test("the puzzle title is the day name under the date navigation", () => {
		expect(puzzleTitle(`<article><h2>--- Day 1: Secret Entrance ---</h2><p>Go.</p></article>`)).toBe("Secret Entrance");
		expect(puzzleTitle(`<h2>--- Day 3: Widgets ---</h2>`)).toBe("Widgets");
		expect(puzzleTitle(`<h2 id="part2">--- Part Two ---</h2>`)).toBe("");
		expect(puzzleTitle(`<h2>Day 4: <em>A &amp; B</em></h2>`)).toBe("A & B");
		expect(puzzleTitle("no heading")).toBe("");
		expect(puzzleTitle(null)).toBe("");
		const page = fakeDocument();
		render(page, {
			...unlocked,
			part1: "raw",
			part1Html: `<article class="day-desc"><h2>--- Day 1: Secret Entrance ---</h2><p>Go.</p></article>`,
			canDownloadPart1: false,
		});
		expect(page.getElementById("title")?.textContent).toBe("December 3");
		expect(page.getElementById("prev")?.id).toBe("prev");
		expect(find(page, "puzzle-title")?.textContent).toBe("Secret Entrance");
		const columns = walk(page.getElementById("panel")).find((node) => node.className === "day-columns");
		expect(columns?.children.map((node) => node.className)).toEqual(["day-rail", "day-work"]);
		expect(columns?.children[1]?.children[0]?.id).toBe("puzzle-title");
		expect(find(page, "hoogle")).toBeUndefined();
	});

	test("a successful scaffold does not open the prompt", async () => {
		let opened = false;
		let scaffolds = 0;
		const result = await runScaffold(
			{
				async scaffold() {
					scaffolds += 1;
					return { ok: true, proposal: {}, diff: {} };
				},
				async saveKey() {
					throw new Error("save should not be called");
				},
			},
			{
				open() {
					opened = true;
				},
				showError() {},
				async entry() {
					throw new Error("entry should not be called");
				},
				close() {},
			},
		);
		expect(needsKey(result)).toBe(false);
		expect(opened).toBe(false);
		expect(scaffolds).toBe(1);
		expect(result).toEqual({ ok: true, proposal: {}, diff: {} });
	});

	test("no key opens the prompt, saves it, and scaffolds again", async () => {
		const asked: string[] = [];
		const saved: string[] = [];
		let scaffolds = 0;
		const result = await runScaffold(
			{
				async scaffold() {
					scaffolds += 1;
					if (scaffolds === 1) return { ok: false, reason: "no-key", message: "The xAI key is not set." };
					return { ok: true, proposal: { picture: "abc" }, diff: {} };
				},
				async saveKey(apiKey: string) {
					saved.push(apiKey);
					return { ok: true };
				},
			},
			prompt(asked, ["xai-test-key-1234567890"]),
		);
		expect(result).toEqual({ ok: true, proposal: { picture: "abc" }, diff: {} });
		expect(saved).toEqual(["xai-test-key-1234567890"]);
		expect(scaffolds).toBe(2);
		expect(asked).toEqual(["open", "close"]);
	});

	test("cancelling the key prompt stores nothing", async () => {
		let scaffolds = 0;
		let saves = 0;
		const result = await runScaffold(
			{
				async scaffold() {
					scaffolds += 1;
					return { ok: false, reason: "no-key" };
				},
				async saveKey() {
					saves += 1;
					return { ok: true };
				},
			},
			prompt([], [null]),
		);
		expect(result).toEqual({ ok: false, reason: "cancelled" });
		expect(scaffolds).toBe(1);
		expect(saves).toBe(0);
	});

	test("a refused key stays in the dialog until a valid one is saved", async () => {
		const errors: string[] = [];
		const saved: string[] = [];
		const result = await runScaffold(
			{
				async scaffold() {
					saved.push("scaffold");
					if (saved.filter((item) => item === "scaffold").length === 1) return { ok: false, reason: "no-key" };
					return { ok: true, proposal: {}, diff: {} };
				},
				async saveKey(apiKey: string) {
					saved.push(`save:${apiKey}`);
					if (apiKey === "nope") return { ok: false, message: "The xAI key was refused." };
					return { ok: true };
				},
			},
			{
				open() {},
				showError(message: string) {
					errors.push(message);
				},
				entry: answers(["nope", "xai-test-key-1234567890"]),
				close() {},
			},
		);
		expect(result).toEqual({ ok: true, proposal: {}, diff: {} });
		expect(errors).toEqual(["The xAI key was refused."]);
		expect(saved).toEqual(["scaffold", "save:nope", "save:xai-test-key-1234567890", "scaffold"]);
	});

	test("the key dialog returns the key on submit and nothing on cancel", async () => {
		const doc = keyDocument();
		const prompt = createKeyPrompt(doc);
		const pending = prompt.entry();
		prompt.open();
		expect(doc.dialog.open).toBe(true);
		doc.input.value = "xai-test-key-1234567890";
		doc.form.emit("submit", { preventDefault() {} });
		await expect(pending).resolves.toBe("xai-test-key-1234567890");

		const cancelled = prompt.entry();
		doc.cancel.emit("click");
		await expect(cancelled).resolves.toBeNull();
		expect(doc.dialog.open).toBe(false);
	});

	test("the session dialog returns the cookie on submit and nothing on cancel", async () => {
		const doc = sessionDocument();
		const prompt = createSessionPrompt(doc);
		const pending = prompt.entry();
		prompt.open();
		expect(doc.dialog.open).toBe(true);
		doc.input.value = "abc123";
		doc.form.emit("submit", { preventDefault() {} });
		await expect(pending).resolves.toBe("abc123");

		const cancelled = prompt.entry();
		doc.cancel.emit("click");
		await expect(cancelled).resolves.toBeNull();
		expect(doc.dialog.open).toBe(false);
	});

	test("a day with no scaffold explains that and does not open an editor", () => {
		const page = fakeDocument();
		render(page, unlocked);
		expect(page.getElementById("run")?.hidden).toBe(true);
		expect(find(page, "no-scaffold")?.textContent).toContain("no scaffold");
		expect(find(page, "scaffold-day")).toBeUndefined();
		expect(walk(page.getElementById("panel")).some((node) => node.tag === "textarea")).toBe(false);
	});

	test("an accepted Solve.hs stays editable while the rest of the scaffold is still running", () => {
		const page = fakeDocument();
		render(
			page,
			{
				...unlocked,
				part1: "stored page",
				canDownloadPart1: false,
				scaffold: {
					parser: "module Parse where\nparse = Input\n",
					solve: "module Solve where\nanswer _ = 0\n",
					parts: [{ part: 1 as const, stub: "module Solve where\nanswer _ = 0\n" }],
					fixtures: [],
				},
			},
			{ scaffolding: true },
		);
		expect(find(page, "no-scaffold")).toBeUndefined();
		expect(find(page, "stub")?.tag).toBe("textarea");
		expect(find(page, "stub")?.value).toContain("answer _ = 0");
		expect(find(page, "parser")?.innerHTML).toContain("Parse");
		expect(page.getElementById("run")?.hidden).toBe(false);
		expect(page.getElementById("run")?.disabled).toBe(true);
		expect(page.getElementById("run")?.textContent).toBe("Compile and run");
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Solve.hs")).toBe(true);

		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false }, { scaffolding: true });
		expect(find(page, "no-scaffold")).toBeUndefined();
	});

	test("a scaffolded day shows the read-only parser, the stub, and part 2 inert", () => {
		const page = fakeDocument();
		render(page, { ...unlocked, part1: "<article>hidden</article>", canDownloadPart1: false, scaffold });
		expect(page.getElementById("run")?.hidden).toBe(false);
		expect(page.getElementById("run")?.textContent).toBe("Compile and run");
		expect(find(page, "no-scaffold")).toBeUndefined();
		expect(find(page, "parser")?.tag).toBe("pre");
		expect(find(page, "parser")?.innerHTML).toContain("Input");
		expect(find(page, "parser")?.innerHTML).toContain('class="kw"');
		const stub = find(page, "stub");
		expect(stub?.tag).toBe("textarea");
		expect(stub?.value).toContain("undefined");
		expect(stub?.readOnly).toBe(false);
		expect(find(page, "tab-2")?.disabled).toBe(true);
		expect(find(page, "tab-1")?.disabled).toBe(false);
		expect(fixtures(page)).toEqual(["small", "edge"]);

		const parser = find(page, "parser");
		const strip = walk(page.getElementById("panel")).find((node) => node.className === "parser-strip");
		expect(parser).toBeDefined();
		expect(strip).toBeDefined();
		parser!.style.height = "320px";
		strip!.open = true;
		render(page, { ...unlocked, part1: "<article>hidden</article>", canDownloadPart1: false, scaffold });
		expect(find(page, "parser")?.style.height).toBe("320px");
		expect(walk(page.getElementById("panel")).find((node) => node.className === "parser-strip")?.open).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent.includes("<article>hidden</article>"))).toBe(true);
		expect(find(page, "copy-answer")).toBeUndefined();
	});

	test("a scaffolded day keeps the selected puzzle, the input, and a quiet scaffold", () => {
		const page = fakeDocument();
		const day = {
			...unlocked,
			part1: "raw",
			part1Html: `<article class="day-desc"><p>Count the widgets.</p></article>`,
			part2: "raw2",
			part2Html: `<article class="day-desc"><p>Part two.</p></article>`,
			input: "1\n2\n3\n",
			canDownloadPart1: false,
			scaffold: {
				...scaffold,
				solve: "module Solve where\nanswer _ = 0\npart2 _ = 1\n",
				parts: [
					{ part: 1 as const, stub: "module Solve where\nanswer _ = 0\npart2 _ = 1\n" },
					{ part: 2 as const, stub: "module Solve where\nanswer _ = 0\npart2 _ = 1\n" },
				],
			},
		};
		render(page, day);
		const view = walk(page.getElementById("panel")).find((node) => node.className === "part-html");
		expect(view?.innerHTML).toContain("Count the widgets.");
		expect(walk(page.getElementById("panel")).some((node) => node.innerHTML?.includes("Part two."))).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "1\n2\n3\n")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Your input · 3 lines")).toBe(false);
		expect(find(page, "picture-redo")?.textContent).toBe("Make the picture");
		expect(find(page, "picture-redo")?.className).toBe("rail-item");
		expect(find(page, "scaffold-day")?.textContent).toBe("Scaffold again");
		expect(find(page, "scaffold-day")?.className).toBe("rail-item");
		render(page, day, { part: 2 });
		expect(walk(page.getElementById("panel")).some((node) => node.innerHTML?.includes("Part two."))).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.innerHTML?.includes("Count the widgets."))).toBe(false);
	});

	test("a drawing that mentions root says what failed", () => {
		expect(drawingFailureCopy("root is not defined")).toEqual({
			title: "The visualization did not start.",
			detail: "The drawing uses root before mount gives it a place to draw.",
		});
		expect(drawingFailureCopy("Draw.js does not export mount.")).toEqual({
			title: "The visualization did not start.",
			detail: "Draw.js does not export mount.",
		});
	});

	test("a run locks the bench, a compile error takes the fixture pane, and a pass shows Copy", () => {
		const page = fakeDocument();
		render(page, { ...unlocked, prev: { year: 2025, day: 2 }, scaffold }, { running: true, part: 1 });
		expect(page.getElementById("prev")?.disabled).toBe(true);
		expect(page.getElementById("next")?.disabled).toBe(true);
		expect(page.getElementById("run")?.disabled).toBe(true);
		expect(find(page, "stub")?.readOnly).toBe(true);
		expect(find(page, "tab-1")?.disabled).toBe(true);
		expect(find(page, "tab-2")?.disabled).toBe(true);

		render(page, { ...unlocked, scaffold }, {
			part: 1,
			results: { 1: { reason: "compile", output: "parse error", fixtures: [], open: null, answer: null } },
		});
		expect(find(page, "compile-error")?.textContent).toBe("parse error");
		expect(fixtures(page)).toEqual([]);
		expect(find(page, "stub")?.readOnly).toBe(false);

		render(page, { ...unlocked, scaffold }, {
			part: 1,
			results: {
				1: {
					reason: "fixtures",
					output: "",
					open: "edge",
					answer: null,
					fixtures: [
						{ name: "small", ok: true, actual: "1", why: "" },
						{ name: "edge", ok: false, actual: "undefined", why: "The stub is still undefined." },
					],
				},
			},
		});
		expect(find(page, "copy-answer")).toBeUndefined();
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "The stub is still undefined.")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.className === "test-case" && walk(node).some((child) => child.textContent === "edge"))).toBe(
			true,
		);

		render(page, { ...unlocked, scaffold }, {
			part: 1,
			results: {
				1: {
					reason: "pass",
					output: "",
					open: "small",
					answer: "42",
					fixtures: [{ name: "small", ok: true, actual: "1", why: "" }],
				},
			},
		});
		expect(find(page, "official-answer")?.textContent).toBe("42");
		expect(find(page, "copy-answer")?.textContent).toBe("Copy");
		expect(find(page, "guess-answer")?.value).toBe("42");
		expect(verdictButtons(page)).toEqual(["correct", "incorrect", "high", "low"]);
	});

	test("a known wrong answer is not offered as new, and high and low stay off a word", () => {
		const page = fakeDocument();
		render(
			page,
			{ ...unlocked, input: "1\n", guesses: [{ part: 1, answer: "10", verdict: "low" }], scaffold },
			{ part: 1, results: { 1: { reason: "pass", output: "", fixtures: [], open: null, answer: "5" } } },
		);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "This answer is at or below a known low.")).toBe(true);
		expect(verdictButtons(page).every((name) => walk(page.getElementById("panel")).find((node) => node.dataset.verdict === name)?.disabled)).toBe(true);

		render(
			page,
			{
				...unlocked,
				input: "1\n",
				guesses: [{ part: 1, answer: "42", verdict: "correct" }],
				scaffold,
			},
			{ part: 1, results: { 1: { reason: "pass", output: "", fixtures: [], open: null, answer: "42" } } },
		);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "42 is already accepted.")).toBe(true);
		expect(verdictButtons(page).every((name) => walk(page.getElementById("panel")).find((node) => node.dataset.verdict === name)?.disabled)).toBe(true);

		render(
			page,
			{ ...unlocked, input: "1\n", guesses: [], scaffold },
			{ part: 1, results: { 1: { reason: "pass", output: "", fixtures: [], open: null, answer: "nope" } } },
		);
		expect(verdictButtons(page)).toEqual(["correct", "incorrect"]);
	});

	test("a scratch input can be selected without replacing the official input", () => {
		const page = fakeDocument();
		render(
			page,
			{
				...unlocked,
				input: "1\n2\n3\n",
				scratches: [{ name: "tiny", body: "9\n" }],
				scaffold,
			},
			{
				part: 1,
				scratchSelected: "tiny",
				scratchDraft: "9\n",
				results: { 1: { reason: "pass", output: "", fixtures: [], open: null, answer: "4", scratch: { name: "tiny", answer: "8", error: "" } } },
			},
		);
		expect(find(page, "official-input")?.textContent).toBe("1\n2\n3\n");
		expect(find(page, "scratch-body")?.value).toBe("9\n");
		expect(find(page, "scratch-answer")?.textContent).toBe("8");
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "tiny")).toBe(true);
		const sample = drawingSample(
			{ input: "1\n2\n3\n", scratches: [{ name: "tiny", body: "9\n" }], scaffold: { fixtures: [] } },
			null,
			() => 0,
		);
		expect(sample.official).toBe("1\n2\n3\n");
		expect(sample.scratches).toEqual([{ name: "tiny", input: "9\n" }]);
		expect(sample.examples).toContainEqual({ name: "tiny", input: "9\n" });
	});

	test("a scaffolded day puts the picture and parts on the left, the editor in the middle, and the cases on the right", () => {
		const page = fakeDocument();
		const day = {
			...unlocked,
			part1: "raw",
			part1Html: `<article class="day-desc"><h2>--- Day 3: Widgets ---</h2><p>Count the widgets.</p></article>`,
			input: "1\n2\n3\n",
			canDownloadPart1: false,
			canDownloadInput: false,
			scaffold,
		};
		render(page, day);
		const panel = page.getElementById("panel");
		expect(page.getElementById("title")?.textContent).toBe("December 3");
		const columns = walk(panel).find((node) => node.className === "day-columns");
		expect(columns?.children.map((node) => node.className)).toEqual(["day-rail", "day-work", "day-cases"]);
		const rail = columns?.children[0];
		const work = columns?.children[1];
		const cases = columns?.children[2];
		expect(rail?.children.map((node) => node.className)).toEqual(["scenario", "part-tabs", "hoogle-search", "rail-actions"]);
		expect(rail?.children[1]?.children.map((node) => node.textContent)).toEqual(["Part 1", "Part 2", "Visualization"]);
		const hoogle = rail?.children[2] as Node & { action: string; method: string; target: string; rel: string };
		expect(hoogle?.action).toBe("https://hoogle.haskell.org/");
		expect(hoogle?.method).toBe("get");
		expect(hoogle?.target).toBe("_blank");
		expect(hoogle?.rel).toBe("noopener noreferrer");
		const query = find(page, "hoogle") as (Node & { name: string; placeholder: string; required: boolean }) | undefined;
		expect(query?.tag).toBe("input");
		expect(query?.type).toBe("search");
		expect(query?.name).toBe("hoogle");
		expect(query?.placeholder).toBe("Hoogle");
		expect(query?.required).toBe(true);
		expect(hoogle?.children.some((node) => node.type === "submit")).toBe(true);
		expect(rail?.children[3]?.children.map((node) => node.id)).toEqual(["scaffold-day", "picture-redo"]);
		expect(find(page, "picture-redo")?.textContent).toBe("Make the picture");
		expect(work?.children.map((node) => node.className ?? node.id)).toEqual([
			"puzzle-title",
			"stub-card is-focus",
			"puzzle-reading",
			"parser-strip",
		]);
		expect(find(page, "puzzle-title")?.textContent).toBe("Widgets");
		expect(walk(work ?? null).find((node) => node.className === "stored")?.children[0]?.textContent).toBe("description");
		expect(walk(work ?? null).find((node) => node.className === "stored")?.open).toBeFalsy();
		expect(walk(work ?? null).find((node) => node.className === "parser-strip")?.open).toBeFalsy();
		expect(walk(cases ?? null).some((node) => node.textContent === "test cases")).toBe(true);
		expect(walk(work ?? null).some((node) => node.className === "test-cases")).toBe(false);
		expect(walk(panel).some((node) => node.className === "example-choice")).toBe(false);
		expect(walk(panel).some((node) => node.className === "day-menu")).toBe(false);
		expect(find(page, "tab-drawing")?.textContent).toBe("Visualization");
		const boxes = walk(panel).filter((node) => node.dataset.case);
		expect(boxes.map((node) => [node.dataset.case, node.checked])).toEqual([
			["small", true],
			["edge", true],
			["official", true],
		]);
		const input = walk(panel).find((node) => node.className === "case-input");
		expect(input?.open).toBeFalsy();
		expect(walk(panel).find((node) => node.dataset.selectAll === "cases")?.checked).toBe(true);
		render(page, {
			...day,
			scaffold: {
				...scaffold,
				fixtures: [...scaffold.fixtures, { part: 1 as const, name: "from 11", input: "", expected: "19", call: "rotate 11 (R 8)" }],
			},
		});
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Call")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "rotate 11 (R 8)")).toBe(true);

		render(page, day, { picked: { 1: { fixtures: { edge: false }, official: false } } });
		const again = walk(page.getElementById("panel")).filter((node) => node.dataset.case);
		expect(again.map((node) => [node.dataset.case, node.checked])).toEqual([
			["small", true],
			["edge", false],
			["official", false],
		]);
		const selectAll = walk(page.getElementById("panel")).find((node) => node.dataset.selectAll === "cases");
		expect(selectAll?.checked).toBe(false);
		expect(selectAll?.indeterminate).toBe(true);

		render(page, { ...day, scaffold: { ...scaffold, drawing: "export function mount() { return 1; }\n" } }, { view: "drawing" });
		expect(find(page, "viz-pane")).toBeDefined();
		expect(find(page, "draw-preview-slot")).toBeDefined();
		expect(find(page, "stub")).toBeUndefined();
		expect(page.getElementById("title")?.textContent).toBe("December 3");
		const drawn = walk(page.getElementById("panel")).find((node) => node.className === "day-columns");
		expect(drawn?.children[1]?.children.map((node) => node.className)).toEqual([
			"puzzle-title",
			"viz-pane",
			"puzzle-reading",
			"parser-strip",
		]);
		expect(walk(drawn?.children[2] ?? null).some((node) => node.textContent === "test cases")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "This day has no visualization yet.")).toBe(false);
	});

	test("a stubbed scaffold diff is on the page, including a refused write", () => {
		const page = fakeDocument();
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false });
		expect(find(page, "scaffold-day")?.textContent).toBe("Scaffold this day");
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false }, { scaffolding: true });
		expect(find(page, "scaffold-day")?.textContent).toBe("Scaffolding");
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "stored page")).toBe(false);
		expect(find(page, "scaffold-day")?.className).toBe("action is-working");
		expect(find(page, "scaffold-day")?.disabled).toBe(true);

		render(
			page,
			{ ...unlocked, part1: "stored page", canDownloadPart1: false },
			{
				review: {
					proposal: { picture: "abc" },
					diff: {
						refusal: "Parse.hs has been edited, so this scaffold was not written.",
						fixtures: [
						{ part: 1, name: "example", input: "1\n", expected: "0" },
						{ part: 1, name: "from 11", input: "", expected: "19", call: "rotate 11 (R 8)" },
					],
						files: [
							{
								path: "Parse.hs",
								action: "blocked",
								note: null,
								lines: [
									{ kind: "del", text: "human" },
									{ kind: "add", text: "module Parse where" },
								],
							},
						],
					},
				},
			},
		);
		expect(find(page, "scaffold-refused")?.textContent).toBe(
			"Parse.hs has been edited, so this scaffold was not written.",
		);
		expect(find(page, "diff-Parse.hs")?.className).toBe("diff");
		const lines = walk(find(page, "diff-Parse.hs") ?? null).map((node) => node.textContent);
		expect(lines).toContain("+ module Parse where");
		expect(lines).toContain("- human");
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Part 1 · example · expected 0")).toBe(
			true,
		);
		expect(
			walk(page.getElementById("panel")).some((node) => node.textContent === "Part 1 · from 11 · rotate 11 (R 8) · expected 19"),
		).toBe(true);
		expect(find(page, "scaffold-picture")?.alt).toBe("Scenario picture");
		expect(find(page, "scaffold-accept")?.textContent).toBe("Accept");
		expect(find(page, "scaffold-accept")?.disabled).toBe(false);
		expect(find(page, "draw-preview-slot")).toBeUndefined();
		expect(find(page, "scaffold-retry-help")?.textContent).toBe(
			"Files and fixtures stay unstored until you accept. You can say what should change, then try again.",
		);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "What should change?")).toBe(true);
		expect(find(page, "scaffold-feedback")?.tag).toBe("textarea");
		expect(find(page, "scaffold-feedback")?.disabled).toBe(false);
		expect(find(page, "scaffold-retry")?.textContent).toBe("Try again");
		expect(find(page, "scaffold-retry")?.disabled).toBe(false);

		render(
			page,
			{ ...unlocked, part1: "stored page", canDownloadPart1: false },
			{
				scaffolding: true,
				review: {
					proposal: { files: [{ path: "Parse.hs", source: "module Parse where\n" }], fixtures: [], picture: null },
					diff: { refusal: null, fixtures: [], files: [{ path: "Parse.hs", action: "add", note: null, lines: [] }] },
				},
			},
		);
		expect(find(page, "scaffold-day")?.textContent).toBe("Scaffolding");
		expect(find(page, "scaffold-day")?.disabled).toBe(true);
		expect(find(page, "scaffold-accept")?.disabled).toBe(false);
		expect(find(page, "scaffold-retry")?.disabled).toBe(false);
		expect(find(page, "diff-Parse.hs")).toBeDefined();

		render(
			page,
			{ ...unlocked, part1: "stored page", canDownloadPart1: false },
			{
				accepting: true,
				feedback: "Name the parser.",
				review: {
					proposal: { files: [], fixtures: [], picture: null },
					diff: { refusal: null, fixtures: [], files: [] },
				},
			},
		);
		expect(find(page, "scaffold-accept")?.disabled).toBe(true);
		expect(find(page, "scaffold-retry")?.disabled).toBe(true);
		expect(find(page, "scaffold-feedback")?.disabled).toBe(true);
		expect(find(page, "scaffold-feedback")?.value).toBe("Name the parser.");
	});

	test("a visualization review uses made-up frames", () => {
		const steady = exampleSample(() => 0);
		expect(exampleSample(() => 0)).toEqual(steady);
		expect(steady.frames).toHaveLength(6);
		expect(steady.values).toEqual([0, 0, 0, 0]);
		for (const frame of steady.frames) {
			expect(frame.cells).toHaveLength(4);
			for (const row of frame.cells) expect(row).toEqual([".", ".", ".", ".", "."]);
			expect(frame.marker).toEqual({ row: 0, col: 0 });
		}
		const edge = exampleSample(() => 1);
		expect(edge.frames[0]?.cells[0]?.[0]).toBe(".");
		expect(edge.frames[0]?.marker).toEqual({ row: 0, col: 0 });
		expect(edge.values).toEqual([0, 0, 0, 0]);
		const glyphs = [".", "#", "o", "+"];
		for (const frame of exampleSample(() => 0.25).frames) {
			expect(frame.marker.row).toBeGreaterThanOrEqual(0);
			expect(frame.marker.row).toBeLessThan(4);
			expect(frame.marker.col).toBeGreaterThanOrEqual(0);
			expect(frame.marker.col).toBeLessThan(5);
			for (const row of frame.cells) {
				expect(row).toHaveLength(5);
				for (const cell of row) expect(glyphs).toContain(cell);
			}
		}
		expect(exampleSample(() => 0.25).values.every((value: number) => Number.isInteger(value) && value >= 0 && value < 10)).toBe(
			true,
		);

		const doc = elementDocument();
		const root = doc.createElement("div");
		const sample = { frames: steady.frames, values: steady.values };
		const seen: { stage: unknown; sample: unknown } = { stage: null, sample: null };
		mountDrawing(
			root,
			(stage: unknown, options: { sample: unknown }) => {
				seen.stage = stage;
				seen.sample = options.sample;
			},
			sample,
			doc,
		);
		const note = root.children[0] as { id?: string; className: string; textContent: string };
		const stage = root.children[1] as { id?: string };
		expect(note.textContent).toBe("Plays the input you pick. Not the Haskell solution.");
		expect(note.id).toBe("draw-note");
		expect(note.className).toBe("draw-note");
		expect(stage.id).toBe("draw-stage");
		expect(seen.stage).toBe(root.children[1]);
		expect(seen.sample).toBe(sample);
		expect(() => mountDrawing({ replaceChildren() {} }, () => {}, sample)).toThrow(/document/);

		const gridUrl = "http://127.0.0.1:4173/grid.js";
		expect(drawingModuleSource('import { mountGrid } from "/grid.js";\n', gridUrl)).toBe(
			`import { mountGrid } from ${JSON.stringify(gridUrl)};\n`,
		);
		expect(drawingModuleSource("import { mountGrid } from '/grid.js';\n", gridUrl)).toBe(
			`import { mountGrid } from ${JSON.stringify(gridUrl)};\n`,
		);

		const proposal = "export function mount(root, { sample }) { return sample.frames; }\n";
		const stored = "export function mount() { return 1; }\n";
		const page = fakeDocument();
		let shown = "";
		render(
			page,
			{ ...unlocked, part1: "stored page", canDownloadPart1: false, scaffold: { ...scaffold, drawing: stored } },
			{
				onDrawing(source: string) {
					shown = source;
				},
				review: {
					proposal: { files: [{ path: "Draw.js", source: proposal }], fixtures: [], picture: null },
					diff: {
						refusal: null,
						fixtures: [],
						files: [{ path: "Draw.js", action: "add", note: null, lines: [{ kind: "add", text: "export function mount" }] }],
					},
				},
			},
		);
		expect(shown).toBe(proposal);
		expect(shown).not.toBe(stored);
		const host = walk(page.getElementById("panel")).find(
			(node) =>
				node.children.some((child) => child.id === "diff-Draw.js") &&
				node.children.some((child) => child.id === "draw-preview-slot"),
		);
		expect(host).toBeDefined();

		render(
			page,
			{ ...unlocked, part1: "stored page", canDownloadPart1: false },
			{
				onDrawing(source: string) {
					shown = source;
				},
				review: {
					proposal: { files: [{ path: "Draw.js", source: proposal }], fixtures: [], picture: null },
					diff: { refusal: null, fixtures: [], files: [] },
				},
			},
		);
		expect(find(page, "draw-preview-slot")).toBeDefined();
		expect(find(page, "diff-Draw.js")).toBeUndefined();

		render(
			page,
			{ ...unlocked, part1: "stored page", canDownloadPart1: false, scaffold: { ...scaffold, drawing: stored } },
			{
				onDrawing(source: string) {
					shown = source;
				},
			},
		);
		expect(shown).toBe(stored);
		expect(find(page, "draw-preview-slot")).toBeUndefined();
		expect(drawingSource({ proposal: { files: [{ path: "Draw.js", source: " \n" }] } }, stored)).toBe(stored);
	});

	test("a drawing sample plays extracted examples and the official input", () => {
		const stored = {
			input: "aa\nbb\n",
			scaffold: {
				fixtures: [
					{ part: 1, name: "one move", input: "aa\n", expected: "0" },
					{ part: 1, name: "a step", input: "", expected: "0", call: "stepName 1" },
					{ part: 1, name: "one move", input: "aa\n", expected: "1" },
					{ part: 2, name: "two moves", input: "aa\nbb\n", expected: "0" },
				],
			},
		};
		const proposed = {
			proposal: {
				fixtures: [{ part: 1, name: "from the review", input: "cc\n", expected: "9" }],
			},
		};
		const fromStore = drawingSample(stored, null, () => 0);
		expect(fromStore.examples).toEqual([
			{ name: "Part 1 · one move", input: "aa\n" },
			{ name: "Part 2 · two moves", input: "aa\nbb\n" },
		]);
		expect(fromStore.official).toBe("aa\nbb\n");
		expect(fromStore.examples.every((item) => Object.keys(item).sort().join() === "input,name")).toBe(true);
		expect(fromStore.frames).toHaveLength(6);

		const fromReview = drawingSample(stored, proposed, () => 0);
		expect(fromReview.examples).toEqual([{ name: "Part 1 · from the review", input: "cc\n" }]);
		expect(drawingSample({ input: "" }, null, () => 0).official).toBeNull();
		expect(drawingSample({}, { proposal: { fixtures: [] } }, () => 0).examples).toEqual([]);

		const again = drawingSample(stored, null, () => 0.25);
		expect(drawingInputsKey(fromStore)).toBe(drawingInputsKey(again));
		expect(drawingInputsKey(fromStore)).not.toBe(drawingInputsKey(fromReview));
		expect(drawingInputsKey({ ...fromStore, official: null })).not.toBe(drawingInputsKey(fromStore));
	});

	test("a scaffold stream shows thinking before the result", async () => {
		const updates: unknown[] = [];
		const response = new Response(
			new ReadableStream({
				start(controller) {
					const encode = new TextEncoder();
					controller.enqueue(encode.encode('event: update\ndata: {"phase":"thinking","thi'));
					controller.enqueue(encode.encode('nking":"Count the rows."}\n\n'));
					controller.enqueue(encode.encode('event: update\ndata: {"phase":"writing","written":12}\n\n'));
					controller.enqueue(encode.encode('event: result\ndata: {"ok":true,"proposal":{},"diff":{}}\n\n'));
					controller.close();
				},
			}),
			{ status: 200, headers: { "content-type": "text/event-stream" } },
		);
		await expect(readScaffoldResponse(response, (update: unknown) => updates.push(update))).resolves.toEqual({
			ok: true,
			proposal: {},
			diff: {},
		});
		expect(updates).toEqual([
			{ phase: "thinking", thinking: "Count the rows." },
			{ phase: "writing", written: 12 },
		]);
		expect(scaffoldLabel({ phase: "connected" })).toBe("Waiting for the model");
		expect(scaffoldLabel({ phase: "thinking" })).toBe("Thinking");
		expect(scaffoldLabel({ phase: "writing", written: 1200 })).toBe("Writing the scaffold");
		expect(scaffoldCount({ phase: "writing", written: 1200 })).toBe("1,200 characters");
		expect(scaffoldCount({ phase: "thinking" })).toBe("");
		expect(scaffoldLabel({ phase: "thinking", stage: "stubs" })).toBe("Thinking about the stubs");
		expect(scaffoldLabel({ phase: "writing", stage: "tests" })).toBe("Writing the tests");
		expect(scaffoldLabel({ phase: "thinking", stage: "drawing" })).toBe("Thinking about the visualization");
		expect(scaffoldLabel({ phase: "writing", stage: "picture" })).toBe("Writing the picture");
		expect(scaffoldLabel({ phase: "connected" })).toBe("Waiting for the model");
	});

	test("a scaffold stream delivers a stage before the result", async () => {
		const stages: unknown[] = [];
		const response = new Response(
			new ReadableStream({
				start(controller) {
					const encode = new TextEncoder();
					controller.enqueue(
						encode.encode(
							'event: stage\ndata: {"ok":true,"stage":"stubs","proposal":{"files":[{"path":"Parse.hs","source":"parse"}]},"diff":{"files":[{"path":"Parse.hs"}]}}\n\n',
						),
					);
					controller.enqueue(encode.encode('event: result\ndata: {"ok":true,"proposal":{"files":[]},"diff":{}}\n\n'));
					controller.close();
				},
			}),
			{ status: 200, headers: { "content-type": "text/event-stream" } },
		);
		await expect(readScaffoldResponse(response, () => {}, (stage: unknown) => stages.push(stage))).resolves.toEqual({
			ok: true,
			proposal: { files: [] },
			diff: {},
		});
		expect(stages).toEqual([
			{
				ok: true,
				stage: "stubs",
				proposal: { files: [{ path: "Parse.hs", source: "parse" }] },
				diff: { files: [{ path: "Parse.hs" }] },
			},
		]);
	});

	test("a later stage keeps the stub files already on the review", () => {
		const merged = mergeReview(
			{
				proposal: {
					files: [
						{ path: "Parse.hs", source: "parse" },
						{ path: "Solve.hs", source: "solve" },
					],
					fixtures: [],
					picture: null,
				},
				diff: {
					files: [
						{ path: "Parse.hs", action: "add" },
						{ path: "Solve.hs", action: "add" },
					],
					fixtures: [],
					refusal: null,
				},
			},
			{
				proposal: { files: [], fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }], picture: null },
				diff: { files: [], fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }], refusal: null },
			},
		);
		expect(merged.proposal.files.map((file: { path: string }) => file.path)).toEqual(["Parse.hs", "Solve.hs"]);
		expect(merged.diff.files.map((file: { path: string }) => file.path)).toEqual(["Parse.hs", "Solve.hs"]);
		expect(merged.proposal.fixtures).toEqual([{ part: 1, name: "example", input: "1\n", expected: "0" }]);
	});

	test("each scaffold stage keeps its own thinking", () => {
		let traces = emptyThinking();
		traces = noteThinking(traces, { stage: "stubs", thinking: "Parse the rows." });
		traces = noteThinking(traces, { stage: "tests", thinking: "The example expects 0." });
		traces = noteThinking(traces, { stage: "drawing", thinking: "A grid of cells." });
		traces = noteThinking(traces, { stage: "picture", thinking: "A quiet courtyard." });
		expect(traces.stubs).toBe("Parse the rows.");
		expect(traces.tests).toBe("The example expects 0.");
		expect(traces.drawing).toBe("A grid of cells.");
		expect(traces.picture).toBe("A quiet courtyard.");
		const trimmed = noteThinking(traces, { stage: "stubs", thinking: "s".repeat(THINKING_LIMIT) });
		expect(trimmed.tests).toBe("The example expects 0.");
		expect(trimmed.stubs.endsWith("s")).toBe(true);
		expect(trimmed.stubs.length).toBe(THINKING_LIMIT);

		const boxes = new Map<string, { hidden: boolean; textContent: string; scrollTop: number; scrollHeight: number }>();
		const sections = new Map<
			string,
			{
				hidden: boolean;
				open: boolean;
				dataset: { thinkingLive?: string };
				classList: { toggle: (name: string, on: boolean) => void; contains: (name: string) => boolean };
			}
		>();
		const doc = {
			getElementById(id: string) {
				if (id.startsWith("scaffold-stage-")) {
					const stage = id.slice("scaffold-stage-".length);
					let section = sections.get(stage);
					if (!section) {
						const names = new Set<string>();
						section = {
							hidden: true,
							open: false,
							dataset: {},
							classList: {
								toggle(name: string, on: boolean) {
									if (on) names.add(name);
									else names.delete(name);
								},
								contains(name: string) {
									return names.has(name);
								},
							},
						};
						sections.set(stage, section);
					}
					return section;
				}
				if (id.startsWith("scaffold-thinking-")) {
					const stage = id.slice("scaffold-thinking-".length);
					let box = boxes.get(stage);
					if (!box) {
						box = { hidden: true, textContent: "", scrollTop: 0, scrollHeight: 12 };
						boxes.set(stage, box);
					}
					return box;
				}
				return null;
			},
		};
		paintStageThinking(doc, traces, "stubs");
		expect(sections.get("stubs")?.open).toBe(true);
		expect(sections.get("tests")?.open).toBe(false);

		sections.get("stubs")!.open = false;
		paintStageThinking(doc, traces, "stubs");
		expect(sections.get("stubs")?.open).toBe(false);

		paintStageThinking(doc, traces, "tests");
		expect(boxes.get("stubs")?.textContent).toContain("Parse the rows.");
		expect(boxes.get("stubs")?.hidden).toBe(false);
		expect(sections.get("stubs")?.hidden).toBe(false);
		expect(sections.get("stubs")?.classList.contains("is-active")).toBe(false);
		expect(sections.get("stubs")?.open).toBe(false);
		expect(boxes.get("tests")?.textContent).toBe("The example expects 0.");
		expect(sections.get("tests")?.classList.contains("is-active")).toBe(true);
		expect(sections.get("tests")?.open).toBe(true);
		expect(boxes.get("drawing")?.textContent).toBe("A grid of cells.");
		expect(boxes.get("picture")?.textContent).toBe("A quiet courtyard.");

		collapseThinkingStage(doc, "stubs");
		collapseThinkingStage(doc, "drawing");
		expect(sections.get("stubs")?.open).toBe(false);
		paintStageThinking(doc, traces, "tests");
		expect(sections.get("stubs")?.open).toBe(false);
		expect(sections.get("tests")?.open).toBe(true);

		paintStageThinking(doc, emptyThinking(), "");
		expect(sections.get("stubs")?.open).toBe(false);
		expect(sections.get("tests")?.open).toBe(false);
		paintStageThinking(doc, traces, "stubs");
		expect(sections.get("stubs")?.open).toBe(true);
	});

	test("a running stage shows its stop control before any thinking", () => {
		const sections = new Map<string, {
			hidden: boolean;
			open: boolean;
			dataset: { thinkingLive?: string };
			stop: { hidden: boolean };
			classList: { toggle: (name: string, on: boolean) => void; contains: (name: string) => boolean };
			querySelector: (selector: string) => { hidden: boolean } | null;
		}>();
		const boxes = new Map<string, { hidden: boolean; textContent: string; scrollTop: number; scrollHeight: number }>();
		const doc = {
			getElementById(id: string) {
				if (id.startsWith("scaffold-stage-")) {
					const stage = id.slice("scaffold-stage-".length);
					let section = sections.get(stage);
					if (!section) {
						const names = new Set<string>();
						const stop = { hidden: true };
						section = {
							hidden: true,
							open: false,
							dataset: {},
							stop,
							classList: {
								toggle(name: string, on: boolean) {
									if (on) names.add(name);
									else names.delete(name);
								},
								contains(name: string) {
									return names.has(name);
								},
							},
							querySelector(selector: string) {
								return selector === "[data-stop]" ? stop : null;
							},
						};
						sections.set(stage, section);
					}
					return section;
				}
				if (id.startsWith("scaffold-thinking-")) {
					const stage = id.slice("scaffold-thinking-".length);
					let box = boxes.get(stage);
					if (!box) {
						box = { hidden: true, textContent: "", scrollTop: 0, scrollHeight: 0 };
						boxes.set(stage, box);
					}
					return box;
				}
				return null;
			},
		};
		paintStageThinking(doc, emptyThinking(), "tests", ["tests"]);
		expect(sections.get("tests")?.hidden).toBe(false);
		expect(sections.get("tests")?.stop.hidden).toBe(false);
		expect(sections.get("tests")?.open).toBe(true);
		expect(sections.get("tests")?.classList.contains("is-active")).toBe(true);
		expect(sections.get("stubs")?.hidden).toBe(true);
		expect(sections.get("stubs")?.stop.hidden).toBe(true);

		const traces = emptyThinking();
		traces.tests = "Counting.";
		paintStageThinking(doc, traces, "", []);
		expect(sections.get("tests")?.hidden).toBe(false);
		expect(sections.get("tests")?.stop.hidden).toBe(true);
		expect(boxes.get("tests")?.textContent).toBe("Counting.");
	});

	test("thinking on the page keeps the newest part", () => {
		const box = { hidden: true, textContent: "", scrollTop: 0, scrollHeight: 40 };
		paintThinking(box, "");
		expect(box.hidden).toBe(true);
		paintThinking(box, "Count the rows.");
		expect(box.hidden).toBe(false);
		expect(box.textContent).toBe("Count the rows.");
		expect(box.scrollTop).toBe(40);
		paintThinking(box, `x${"y".repeat(THINKING_LIMIT)}`);
		expect(box.textContent?.endsWith("y")).toBe(true);
		expect(box.textContent?.startsWith("x")).toBe(false);
		expect(box.textContent?.length).toBe(THINKING_LIMIT);
	});

	test("the scaffold wait shows elapsed time and does not rebuild the clock", () => {
		expect(formatClock(0)).toBe("0:00");
		expect(formatClock(65_000)).toBe("1:05");
		const doc = elementDocument();
		const notice = doc.createElement("p");
		paintWait(doc, notice, "Asking the model", 0);
		expect(notice.classList.contains("is-working")).toBe(true);
		expect(notice.querySelector(".notice-copy")?.textContent).toBe("Asking the model");
		expect(notice.querySelector(".notice-clock")?.textContent).toBe("0:00");
		expect(notice.querySelector(".notice-clock")?.getAttribute("aria-hidden")).toBe("true");
		const copy = notice.querySelector(".notice-copy");
		paintWait(doc, notice, "Asking the model", 65_000);
		expect(notice.querySelector(".notice-copy")).toBe(copy);
		expect(notice.querySelector(".notice-clock")?.textContent).toBe("1:05");
	});

	test("a second scaffold attempt is marked before the request", async () => {
		const attempts: string[] = [];
		let scaffolds = 0;
		await runScaffold(
			{
				async scaffold() {
					scaffolds += 1;
					attempts.push(`scaffold:${scaffolds}`);
					if (scaffolds === 1) return { ok: false, reason: "no-key" };
					return { ok: true, proposal: {}, diff: {} };
				},
				async saveKey() {
					attempts.push("save");
					return { ok: true };
				},
			},
			{
				onAttempt() {
					attempts.push("attempt");
				},
				open() {},
				showError() {},
				entry: answers(["xai-test-key-1234567890"]),
				close() {},
			},
		);
		expect(attempts).toEqual(["attempt", "scaffold:1", "save", "attempt", "scaffold:2"]);
	});

	test("a throttled result reports the time left", () => {
		expect(describeResult({ ok: false, reason: "throttled", timeLeft: "5 minutes", remainingMs: 1, retryAt: "" })).toBe(
			"5 minutes left before the next request.",
		);
		expect(describeResult({ ok: false, reason: "cancelled" })).toBe("");
	});
});

function keyDocument() {
	return dialogDocument("key");
}

function sessionDocument() {
	return dialogDocument("session");
}

function dialogDocument(prefix: string) {
	const form = listener();
	const dialog = listener();
	const cancel = listener();
	const input = { value: "", focus() {} };
	const error = { textContent: "" };
	const elements = new Map<string, unknown>([
		[`${prefix}-dialog`, dialog],
		[`${prefix}-input`, input],
		[`${prefix}-form`, form],
		[`${prefix}-error`, error],
		[`${prefix}-cancel`, cancel],
	]);
	Object.assign(dialog, {
		open: false,
		showModal() {
			dialog.open = true;
		},
		close() {
			dialog.open = false;
			dialog.emit("close");
		},
	});
	return {
		getElementById(id: string) {
			return elements.get(id);
		},
		dialog,
		form,
		input,
		cancel,
	};
}

function listener() {
	let handler: ((event: unknown) => void) | null = null;
	return {
		open: false,
		addEventListener(_type: string, fn: (event: unknown) => void) {
			handler = fn;
		},
		removeEventListener(_type: string, fn: (event: unknown) => void) {
			if (handler === fn) handler = null;
		},
		emit(type: string, event?: unknown) {
			void type;
			handler?.(event);
		},
	};
}

function prompt(trace: string[], values: Array<string | null>) {
	return {
		open() {
			trace.push("open");
		},
		showError() {},
		entry: answers(values),
		close() {
			trace.push("close");
		},
	};
}

function answers(values: Array<string | null>) {
	const pending = [...values];
	return () => Promise.resolve(pending.shift() ?? null);
}

const scaffold = {
	parser: "module Parse where\ntype Input = Int\n",
	parts: [{ part: 1 as const, stub: "answer :: Input -> Int\nanswer input = undefined\n" }],
	fixtures: [
		{ part: 1 as const, name: "small", input: "1", expected: "1" },
		{ part: 1 as const, name: "edge", input: "9", expected: "27" },
		{ part: 2 as const, name: "later", input: "2", expected: "2" },
	],
};

type Node = {
	id: string;
	tag: string;
	textContent: string;
	className: string;
	type: string;
	disabled: boolean;
	hidden: boolean;
	readOnly: boolean;
	value: string;
	innerHTML: string;
	dataset: Record<string, string>;
	style: { height: string };
	open?: boolean;
	checked?: boolean;
	indeterminate?: boolean;
	alt: string;
	src: string;
	children: Node[];
	attrs: Record<string, string>;
	append: (...nodes: Node[]) => void;
	replaceChildren: (...nodes: Node[]) => void;
	setAttribute: (name: string, value: string) => void;
	removeAttribute: (name: string) => void;
	getAttribute: (name: string) => string | null;
};

function fakeDocument() {
	const elements = new Map<string, Node>();
	const make = (id = "", tag = ""): Node => {
		const node: Node = {
			id,
			tag,
			textContent: "",
			className: "",
			type: "",
			disabled: false,
			hidden: false,
			readOnly: false,
			value: "",
			innerHTML: "",
			dataset: {},
			style: { height: "" },
			alt: "",
			src: "",
			children: [],
			attrs: {} as Record<string, string>,
			append(...nodes) {
				this.children.push(...nodes);
			},
			replaceChildren(...nodes) {
				this.children = [...nodes];
			},
			setAttribute(name: string, value: string) {
				this.attrs[name] = value;
				if (name === "data-scratch-pick") this.dataset.scratchPick = value;
				if (name === "disabled") this.disabled = true;
			},
			removeAttribute(name: string) {
				delete this.attrs[name];
				if (name === "disabled") this.disabled = false;
			},
			getAttribute(name: string) {
				return this.attrs[name] ?? null;
			},
		};
		return node;
	};
	for (const id of ["title", "year-label", "note", "prev", "next", "run", "panel", "notice"]) {
		elements.set(id, make(id));
	}
	return {
		getElementById(id: string) {
			return elements.get(id) ?? null;
		},
		createElement(tag?: string) {
			return make("", tag ?? "");
		},
	};
}

interface WaitNode {
	tag: string;
	className: string;
	textContent: string;
	dataset: Record<string, string>;
	attrs: Record<string, string>;
	children: WaitNode[];
	hidden?: boolean;
	classList: {
		add: (...names: string[]) => void;
		remove: (...names: string[]) => void;
		contains: (name: string) => boolean;
	};
	setAttribute: (name: string, value: string) => void;
	getAttribute: (name: string) => string | null;
	querySelector: (selector: string) => WaitNode | null;
	replaceChildren: (...children: WaitNode[]) => void;
}

function elementDocument() {
	function make(tag: string): WaitNode {
		const node: WaitNode = {
			tag,
			className: "",
			textContent: "",
			dataset: {},
			attrs: {},
			children: [],
			classList: {
				add(...names: string[]) {
					const current = new Set(node.className.split(/\s+/).filter(Boolean));
					for (const name of names) current.add(name);
					node.className = [...current].join(" ");
				},
				remove(...names: string[]) {
					const drop = new Set(names);
					node.className = node.className
						.split(/\s+/)
						.filter((name) => name && !drop.has(name))
						.join(" ");
				},
				contains(name: string) {
					return node.className.split(/\s+/).includes(name);
				},
			},
			setAttribute(name: string, value: string) {
				node.attrs[name] = value;
			},
			getAttribute(name: string) {
				return node.attrs[name] ?? null;
			},
			querySelector(selector: string) {
				const className = selector.startsWith(".") ? selector.slice(1) : "";
				return node.children.find((child) => child.className === className) ?? null;
			},
			replaceChildren(...children: WaitNode[]) {
				node.children = children;
			},
		};
		return node;
	}
	return { createElement: make };
}

function find(page: ReturnType<typeof fakeDocument>, id: string): Node | undefined {
	return walk(page.getElementById("panel")).find((node) => node.id === id);
}

function verdictButtons(page: ReturnType<typeof fakeDocument>): string[] {
	return walk(page.getElementById("panel"))
		.filter((node) => node.dataset.verdict)
		.map((node) => node.dataset.verdict);
}

function fixtures(page: ReturnType<typeof fakeDocument>): string[] {
	return walk(page.getElementById("panel"))
		.filter((node) => node.dataset.fixture)
		.map((node) => node.dataset.fixture);
}

function targets(page: ReturnType<typeof fakeDocument>): string[] {
	return walk(page.getElementById("panel"))
		.filter((node) => node.dataset.target)
		.map((node) => (node.dataset.part ? `${node.dataset.target}:${node.dataset.part}` : node.dataset.target));
}

function walk(node: Node | null): Node[] {
	if (!node || typeof node !== "object") return [];
	const children = Array.isArray(node.children) ? node.children : [];
	return [node, ...children.flatMap((child) => walk(child))];
}
