import { describe, expect, test } from "vitest";
import {
	createKeyPrompt,
	createSessionPrompt,
	describeResult,
	formatClock,
	needsKey,
	needsSession,
	casesToRun,
	emptyThinking,
	noteThinking,
	collapseThinkingStage,
	paintStageThinking,
	paintThinking,
	paintWait,
	readScaffoldResponse,
	render,
	runDownload,
	runDownloads,
	runScaffold,
	scaffoldCount,
	scaffoldLabel,
	openPictureBox,
	pictureSrc,
	puzzleTitle,
	syncPictureBox,
	THINKING_LIMIT,
	THINKING_STAGES,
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

	test("runDownloads starts both downloads before either resolves", async () => {
		let inFlight = 0;
		let maxInFlight = 0;
		const seen: string[] = [];
		const result = await runDownloads(
			{
				async download(target: { target: string }) {
					inFlight += 1;
					maxInFlight = Math.max(maxInFlight, inFlight);
					seen.push(target.target);
					await Promise.resolve();
					inFlight -= 1;
					return { ok: false, reason: "no-session" };
				},
				async saveSession() {
					throw new Error("save should not be called");
				},
			},
			prompt([], [null]),
			[
				{ target: "page", part: 1 },
				{ target: "input" },
			],
		);
		expect(maxInFlight).toBe(2);
		expect(seen).toEqual(["page", "input"]);
		expect(result).toEqual([
			{ ok: false, reason: "cancelled" },
			{ ok: false, reason: "cancelled" },
		]);
	});

	test("a missing session prompts once and retries the missing downloads together", async () => {
		const order: string[] = [];
		let saved = false;
		let inFlight = 0;
		let maxRetry = 0;
		const result = await runDownloads(
			{
				async download(target: { target: string }) {
					const phase = saved ? "retry" : "first";
					order.push(`${phase}:${target.target}`);
					if (saved) {
						inFlight += 1;
						maxRetry = Math.max(maxRetry, inFlight);
						await Promise.resolve();
						inFlight -= 1;
						return { ok: true, text: target.target };
					}
					return { ok: false, reason: "no-session" };
				},
				async saveSession(sessionId: string) {
					order.push(`save:${sessionId}`);
					saved = true;
					return { ok: true };
				},
			},
			prompt(order, ["abc"]),
			[
				{ target: "page", part: 1 },
				{ target: "input" },
			],
		);
		expect(order).toEqual(["first:page", "first:input", "open", "save:abc", "retry:page", "retry:input", "close"]);
		expect(maxRetry).toBe(2);
		expect(result).toEqual([
			{ ok: true, text: "page" },
			{ ok: true, text: "input" },
		]);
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
		expect(targets(page)).toEqual(["part1", "page:2"]);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Download part 1")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Download input")).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "<article>not html</article>")).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.className === "part-html")).toBe(false);
	});

	test("one Download part 1 button covers a missing page, a missing input, or both", () => {
		const page = fakeDocument();
		render(page, unlocked);
		expect(targets(page)).toEqual(["part1"]);
		expect(walk(page.getElementById("panel")).filter((node) => node.dataset.target).map((node) => node.textContent)).toEqual([
			"Download part 1",
		]);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Download input")).toBe(false);

		render(page, { ...unlocked, canDownloadPart1: false });
		expect(targets(page)).toEqual(["part1"]);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Download part 1")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Download input")).toBe(false);

		render(page, { ...unlocked, canDownloadPart1: false, canDownloadInput: false, canDownloadPart2: true });
		expect(targets(page)).toEqual(["page:2"]);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Download part 1")).toBe(false);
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
		expect(walk(page.getElementById("panel")).some((node) => node.className === "part-html")).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent?.includes("Count the"))).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent?.includes("site header"))).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.innerHTML?.includes("<script"))).toBe(false);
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
		const title = find(page, "puzzle-title");
		expect(title?.textContent).toBe("Secret Entrance");
		expect(title?.href).toBe("https://adventofcode.com/2025/day/3");
		expect(title?.target).toBe("_blank");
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
		expect(find(page, "pointfree-input")).toBeUndefined();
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
					solve: "module Solve where\npart1 _ = 0\n",
					parts: [{ part: 1 as const, stub: "module Solve where\npart1 _ = 0\n" }],
					fixtures: [],
				},
			},
			{ scaffolding: true },
		);
		expect(find(page, "no-scaffold")).toBeUndefined();
		expect(find(page, "stub")).toBeUndefined();
		expect(find(page, "parser")).toBeUndefined();
		expect(walk(find(page, "source-path") ?? null).some((node) => node.textContent === "haskell/days/2025/3")).toBe(true);
		expect(page.getElementById("run")?.hidden).toBe(false);
		expect(page.getElementById("run")?.disabled).toBe(false);
		expect(page.getElementById("run")?.textContent).toBe("Compile and run");
		expect(find(page, "run-output")?.tag).toBe("details");
		expect(find(page, "run-output")?.open).toBeFalsy();

		render(
			page,
			{
				...unlocked,
				part1: "stored page",
				canDownloadPart1: false,
				scaffold: {
					parser: "",
					solve: "module Solve where\npart1 _ = 0\n",
					parts: [{ part: 1 as const, stub: "" }],
					fixtures: [],
				},
			},
			{ scaffolding: true },
		);
		expect(find(page, "parser")).toBeUndefined();
		expect(page.getElementById("run")?.disabled).toBe(true);

		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false }, { scaffolding: true });
		expect(find(page, "no-scaffold")?.textContent).toBe("This day has no scaffold yet, so there is nothing to edit.");
		expect(find(page, "stub")).toBeUndefined();
	});

	test("a scaffolded day shows the tests, the title, and part 2 inert", () => {
		const page = fakeDocument();
		render(page, { ...unlocked, part1: "<article>hidden</article>", canDownloadPart1: false, scaffold });
		expect(page.getElementById("run")?.hidden).toBe(false);
		expect(page.getElementById("run")?.textContent).toBe("Compile and run");
		expect(find(page, "no-scaffold")).toBeUndefined();
		expect(find(page, "parser")).toBeUndefined();
		expect(find(page, "stub")).toBeUndefined();
		expect(walk(find(page, "source-path") ?? null).some((node) => node.textContent === "haskell/days/2025/3")).toBe(true);
		expect(find(page, "official-status")?.textContent).toBe("Not run");
		expect(find(page, "official-time")).toBeUndefined();
		expect(find(page, "part-2")?.disabled).toBe(true);
		expect(find(page, "part-1")?.disabled).toBe(false);
		expect(find(page, "part-1")?.checked).toBe(true);
		expect(find(page, "tab-code")).toBeUndefined();
		expect(find(page, "tab-test")?.textContent).toBe("Test");
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");
		expect(fixtures(page)).toEqual(["small", "edge"]);
		expect(find(page, "run-output")?.open).toBeFalsy();

		const output = find(page, "run-output");
		expect(output).toBeDefined();
		output!.open = true;
		render(page, { ...unlocked, part1: "<article>hidden</article>", canDownloadPart1: false, scaffold });
		expect(find(page, "run-output")?.open).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent.includes("<article>hidden</article>"))).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.className === "part-html")).toBe(false);
		expect(find(page, "copy-answer")).toBeUndefined();
		expect(fixtures(page)).toEqual(["small", "edge"]);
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
				solve: "module Solve where\npart1 _ = 0\npart2 _ = 1\n",
				parts: [
					{ part: 1 as const, stub: "module Solve where\npart1 _ = 0\n" },
					{ part: 2 as const, stub: "module Solve where\npart2 _ = 1\n" },
				],
			},
		};
		render(page, day);
		expect(walk(page.getElementById("panel")).some((node) => node.className === "part-html")).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "description")).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.innerHTML?.includes("Count the widgets."))).toBe(false);
		expect(find(page, "official-input")?.textContent).toBe("1\n2\n3\n");
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Your input · 3 lines")).toBe(false);
		expect(find(page, "picture-redo")?.textContent).toBe("Make the picture");
		expect(find(page, "picture-redo")?.className).toBe("rail-item");
		expect(find(page, "scaffold-day")?.textContent).toBe("Scaffold again");
		expect(find(page, "scaffold-day")?.className).toBe("rail-item");
		expect(find(page, "part2-scaffold")).toBeUndefined();
		render(page, { ...day, canAddPart2: true });
		expect(find(page, "part2-scaffold")?.textContent).toBe("Add part 2");
		expect(find(page, "part2-scaffold")?.dataset.scaffold).toBe("part2");
		render(page, { ...day, canAddPart2: true }, { scaffolding: true });
		expect(find(page, "part2-scaffold")?.textContent).toBe("Adding part 2");
		expect(find(page, "part2-scaffold")?.disabled).toBe(true);
		render(page, day, { part: 2 });
		expect(find(page, "part-2")?.checked).toBe(true);
		expect(find(page, "part-1")?.checked).toBe(false);
		expect(find(page, "tab-code")).toBeUndefined();
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");
		expect(fixtures(page)).toEqual(["later"]);
		expect(find(page, "stub")).toBeUndefined();
		expect(walk(page.getElementById("panel")).some((node) => node.innerHTML?.includes("Part two."))).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.className === "day-cases")).toBe(false);
		render(page, day, { part: 2, view: "cases" });
		expect(find(page, "part-2")?.checked).toBe(true);
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");
		expect(fixtures(page)).toEqual(["later"]);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Part 2 test cases")).toBe(true);
		expect(find(page, "stub")).toBeUndefined();
	});

	test("before a scaffold the part radios and the code and test tabs stay off the page", () => {
		const page = fakeDocument();
		render(page, { ...unlocked, locked: true, canDownloadPart1: false, canDownloadInput: false });
		expect(find(page, "part-1")).toBeUndefined();
		expect(find(page, "tab-code")).toBeUndefined();
		expect(page.getElementById("run")?.hidden).toBe(true);

		render(page, unlocked);
		expect(targets(page)).toEqual(["part1"]);
		expect(find(page, "part-1")).toBeUndefined();
		expect(find(page, "tab-test")).toBeUndefined();
		expect(find(page, "scaffold-day")).toBeUndefined();
		expect(find(page, "hoogle")).toBeUndefined();
		expect(find(page, "no-scaffold")?.textContent).toContain("no scaffold");
		expect(fixtures(page)).toEqual([]);

		render(page, {
			...unlocked,
			part1: "stored page",
			part1Html: `<article class="day-desc"><h2>--- Day 3: Widgets ---</h2><p>Count.</p></article>`,
			canDownloadPart1: false,
			canDownloadPart2: true,
		});
		expect(targets(page)).toEqual(["part1", "page:2"]);
		expect(find(page, "scaffold-day")?.textContent).toBe("Scaffold this day");
		expect(find(page, "puzzle-title")?.textContent).toBe("Widgets");
		expect(find(page, "part-2")).toBeUndefined();
		expect(find(page, "tab-code")).toBeUndefined();

		render(
			page,
			{ ...unlocked, part1: "stored page", canDownloadPart1: false, canDownloadInput: false, canDownloadPart2: true },
			{ view: "cases", part: 2 },
		);
		expect(targets(page)).toEqual(["page:2"]);
		expect(find(page, "part-1")).toBeUndefined();
		expect(find(page, "tab-test")).toBeUndefined();
		expect(find(page, "stub")).toBeUndefined();
		expect(fixtures(page)).toEqual([]);
		expect(find(page, "no-scaffold")).toBeDefined();
	});

	test("a part 1 scaffold keeps part 2 off and shows only part 1 cases", () => {
		const page = fakeDocument();
		const day = {
			...unlocked,
			part1: "stored page",
			part1Html: `<article class="day-desc"><h2>--- Day 3: Widgets ---</h2></article>`,
			input: "1\n",
			canDownloadPart1: false,
			canDownloadInput: false,
			canDownloadPart2: true,
			scaffold,
		};
		render(page, day, { part: 2, view: "cases" });
		expect(find(page, "part-1")?.checked).toBe(true);
		expect(find(page, "part-1")?.disabled).toBe(false);
		expect(find(page, "part-2")?.checked).toBe(false);
		expect(find(page, "part-2")?.disabled).toBe(true);
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");
		expect(find(page, "tab-code")).toBeUndefined();
		expect(targets(page)).toEqual(["page:2"]);
		expect(find(page, "part2-scaffold")).toBeUndefined();
		expect(fixtures(page)).toEqual(["small", "edge"]);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Part 1 test cases")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "later")).toBe(false);
		expect(find(page, "stub")).toBeUndefined();
		expect(find(page, "official-input")?.textContent).toBe("1\n");
		expect(page.getElementById("run")?.hidden).toBe(false);

		render(page, day);
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");
		expect(find(page, "stub")).toBeUndefined();
		expect(find(page, "puzzle-title")?.textContent).toBe("Widgets");
		expect(fixtures(page)).toEqual(["small", "edge"]);
		expect(find(page, "part-2")?.disabled).toBe(true);
	});

	test("a downloaded part 2 page can be added without enabling the part 2 radio", () => {
		const page = fakeDocument();
		const day = {
			...unlocked,
			part1: "stored page",
			part2: "stored part 2",
			input: "1\n",
			canDownloadPart1: false,
			canDownloadInput: false,
			canDownloadPart2: false,
			canAddPart2: true,
			scaffold,
		};
		render(page, day, { view: "cases", part: 2 });
		expect(targets(page)).toEqual([]);
		expect(find(page, "part2-scaffold")?.textContent).toBe("Add part 2");
		expect(find(page, "part2-scaffold")?.disabled).toBe(false);
		expect(find(page, "part-2")?.disabled).toBe(true);
		expect(find(page, "part-1")?.checked).toBe(true);
		expect(fixtures(page)).toEqual(["small", "edge"]);
		expect(find(page, "tab-code")).toBeUndefined();
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");

		render(page, day, { view: "cases", scaffolding: true });
		expect(find(page, "part2-scaffold")?.textContent).toBe("Adding part 2");
		expect(find(page, "part2-scaffold")?.disabled).toBe(true);
		expect(find(page, "part-2")?.disabled).toBe(true);
		expect(find(page, "tab-test")?.disabled).toBe(false);
		expect(fixtures(page)).toEqual(["small", "edge"]);
	});

	test("part 2 cases appear only after that part is scaffolded, and a missing input is not run", () => {
		const page = fakeDocument();
		const both = {
			...scaffold,
			solve: "module Solve where\npart1 _ = 0\npart2 _ = 1\n",
			parts: [
				{ part: 1 as const, stub: "module Solve where\npart1 _ = 0\n" },
				{ part: 2 as const, stub: "module Solve where\npart2 _ = 1\n" },
			],
		};
		const day = {
			...unlocked,
			part1: "stored page",
			part2: "stored part 2",
			input: null,
			canDownloadPart1: false,
			canDownloadInput: true,
			canDownloadPart2: false,
			scaffold: both,
		};
		render(page, day, { part: 2, view: "cases" });
		expect(find(page, "part-2")?.checked).toBe(true);
		expect(find(page, "part-2")?.disabled).toBe(false);
		expect(find(page, "part-1")?.checked).toBe(false);
		expect(fixtures(page)).toEqual(["later"]);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "small")).toBe(false);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Part 2 test cases")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "The official input is not downloaded yet.")).toBe(true);
		const official = walk(page.getElementById("panel")).find((node) => node.dataset.case === "official");
		expect(official?.disabled).toBe(true);
		expect(official?.checked).toBe(false);
		expect(targets(page)).toEqual(["part1"]);
		expect(find(page, "part2-scaffold")).toBeUndefined();

		render(page, { ...day, input: "9\n", canDownloadInput: false }, { part: 2 });
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");
		expect(find(page, "part-2")?.checked).toBe(true);
		expect(fixtures(page)).toEqual(["later"]);
		expect(find(page, "stub")).toBeUndefined();

		render(
			page,
			{
				...day,
				input: "9\n",
				canDownloadInput: false,
				scaffold: {
					...both,
					parts: [{ part: 2 as const, stub: "part2 _ = 0\n" }],
					fixtures: [{ part: 2 as const, name: "later", input: "2", expected: "2" }],
				},
			},
			{ part: 1, view: "cases" },
		);
		expect(find(page, "part-1")?.disabled).toBe(true);
		expect(find(page, "part-1")?.checked).toBe(false);
		expect(find(page, "part-2")?.checked).toBe(true);
		expect(fixtures(page)).toEqual(["later"]);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Part 2 test cases")).toBe(true);
	});

	test("a run locks the bench, a compile error takes the fixture pane, and a pass shows Copy", () => {
		const page = fakeDocument();
		render(page, { ...unlocked, prev: { year: 2025, day: 2 }, scaffold }, { running: true, part: 1 });
		expect(page.getElementById("prev")?.disabled).toBe(true);
		expect(page.getElementById("next")?.disabled).toBe(true);
		expect(page.getElementById("run")?.disabled).toBe(true);
		expect(find(page, "stub")).toBeUndefined();
		expect(find(page, "parser")).toBeUndefined();
		expect(find(page, "part-1")?.disabled).toBe(true);
		expect(find(page, "part-2")?.disabled).toBe(true);
		expect(find(page, "tab-code")).toBeUndefined();
		expect(find(page, "tab-test")?.disabled).toBe(true);

		render(page, { ...unlocked, scaffold }, {
			part: 1,
			results: { 1: { reason: "compile", output: "parse error", stdout: "kept", stderr: "nope", fixtures: [], open: null, answer: null } },
		});
		expect(find(page, "compile-error")).toBeUndefined();
		expect(find(page, "compile-notice")?.textContent).toBe("The compile failed.");
		expect(find(page, "run-output")?.tag).toBe("details");
		expect(find(page, "run-output")?.open).toBeFalsy();
		expect(find(page, "run-stdout")?.textContent).toBe("");
		expect(find(page, "run-stderr")?.textContent).toBe("parse error");
		expect(find(page, "stub")).toBeUndefined();
		expect(find(page, "parser")).toBeUndefined();
		const kept = find(page, "run-output");
		kept!.open = true;
		render(page, { ...unlocked, scaffold }, {
			part: 1,
			results: { 1: { reason: "compile", output: "parse error", stdout: "kept", stderr: "nope", fixtures: [], open: null, answer: null } },
		});
		expect(find(page, "run-output")?.open).toBe(true);
		render(page, { ...unlocked, scaffold }, {
			view: "cases",
			part: 1,
			results: { 1: { reason: "compile", output: "parse error", fixtures: [], open: null, answer: null } },
		});
		expect(fixtures(page)).toEqual(["small", "edge"]);
		expect(find(page, "compile-error")).toBeUndefined();

		render(page, { ...unlocked, scaffold }, {
			view: "cases",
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
		expect(find(page, "official-time")).toBeUndefined();
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "The stub is still undefined.")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.className === "test-case" && walk(node).some((child) => child.textContent === "edge"))).toBe(
			true,
		);

		render(page, { ...unlocked, scaffold }, {
			view: "cases",
			part: 1,
			results: {
				1: {
					reason: "pass",
					output: "",
					stdout: "# small\n1\n",
					stderr: "",
					open: "small",
					answer: "42",
					officialMs: 1200,
					fixtures: [{ name: "small", ok: true, actual: "1", why: "" }],
				},
			},
		});
		expect(find(page, "official-answer")?.textContent).toBe("42");
		expect(find(page, "official-time")?.textContent).toBe("1.2 seconds");
		expect(find(page, "official-time")?.getAttribute("aria-label")).toBe("Official input ran in 1.2 seconds");
		expect(
			walk(find(page, "copy-answer") ?? null)
				.map((node) => node.textContent)
				.filter(Boolean),
		).toEqual(["Copy", "Copied"]);
		expect(find(page, "guess-answer")?.value).toBe("42");
		expect(verdictButtons(page)).toEqual(["correct", "incorrect", "high", "low"]);
	});

	test("a known wrong answer is not offered as new, and high and low stay off a word", () => {
		const page = fakeDocument();
		render(
			page,
			{ ...unlocked, input: "1\n", guesses: [{ part: 1, answer: "10", verdict: "low" }], scaffold },
			{ view: "cases", part: 1, results: { 1: { reason: "pass", output: "", fixtures: [], open: null, answer: "5" } } },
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
			{ view: "cases", part: 1, results: { 1: { reason: "pass", output: "", fixtures: [], open: null, answer: "42" } } },
		);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "42 is already accepted.")).toBe(true);
		expect(verdictButtons(page).every((name) => walk(page.getElementById("panel")).find((node) => node.dataset.verdict === name)?.disabled)).toBe(true);

		render(
			page,
			{ ...unlocked, input: "1\n", guesses: [], scaffold },
			{ view: "cases", part: 1, results: { 1: { reason: "pass", output: "", fixtures: [], open: null, answer: "nope" } } },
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
				view: "cases",
				part: 1,
				scratchSelected: "tiny",
				scratchDraft: "9\n",
				results: { 1: { reason: "pass", output: "", fixtures: [], open: null, answer: "4", scratch: { name: "tiny", answer: "8", error: "" } } },
			},
		);
		expect(find(page, "official-input")?.textContent).toBe("1\n2\n3\n");
		expect(find(page, "scratch-body")).toBeUndefined();
		expect(find(page, "scratch-answer")).toBeUndefined();
	});

	test("a scaffolded day puts the picture and parts on the rail and the work in the other column", () => {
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
		expect(columns?.children.map((node) => node.className)).toEqual(["day-rail", "day-work"]);
		const rail = columns?.children[0];
		const work = columns?.children[1];
		expect(rail?.children.map((node) => node.className)).toEqual([
			"scenario",
			"rail-menu",
			"hoogle-search",
			"pointfree-box",
			"rail-item",
			"hackage-packages",
			"rail-actions",
		]);
		expect(rail?.children[1]?.children.map((node) => node.className)).toEqual(["part-choice", "view-tabs"]);
		expect(walk(rail?.children[1]?.children[0] ?? null).flatMap((node) => (node.textContent ? [node.textContent] : []))).toEqual(["Part 1", "Part 2"]);
		expect(rail?.children[1]?.children[1]?.children.map((node) => node.textContent)).toEqual(["Test"]);
		expect(find(page, "part-1")?.checked).toBe(true);
		expect(find(page, "part-2")?.checked).toBe(false);
		expect(find(page, "part-2")?.disabled).toBe(true);
		expect(find(page, "tab-code")).toBeUndefined();
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");
		expect(find(page, "tab-viz")).toBeUndefined();
		expect(find(page, "megathread")?.textContent).toBe("Solution megathread");
		expect(find(page, "megathread")?.href).toContain("2025%20Day%203%20Solutions");
		expect(find(page, "megathread")?.target).toBe("_blank");
		expect(fixtures(page)).toEqual(["small", "edge"]);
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
		const pointfree = rail?.children[3];
		expect(pointfree?.className).toBe("pointfree-box");
		const expression = find(page, "pointfree-input") as (Node & { placeholder: string }) | undefined;
		expect(expression?.tag).toBe("textarea");
		expect(expression?.placeholder).toBe("f x = …");
		expect(find(page, "pointfree-run")?.textContent).toBe("Pointfree");
		expect(find(page, "pointfree-run")?.type).toBe("button");
		expect(find(page, "pointfree-result")?.hidden).toBe(true);
		const packages = rail?.children[5];
		expect(packages?.tag).toBe("details");
		expect(packages?.id).toBe("hackage-packages");
		expect(packages?.open).toBeFalsy();
		expect(packages?.children[0]?.tag).toBe("summary");
		expect(packages?.children[0]?.textContent).toBe("Packages");
		const links = walk(packages ?? null).filter((node) => node.tag === "a");
		expect(links).toHaveLength(58);
		expect(links.map((node) => node.textContent)).toEqual([...links.map((node) => node.textContent)].sort((a, b) => a.localeCompare(b)));
		expect(links.map((node) => node.textContent)).toContain("base-4.22.1.0");
		expect(links.map((node) => node.textContent)).toContain("vector-0.13.2.0");
		expect(links.map((node) => node.textContent)).toContain("hashable-1.5.1.0");
		expect(links.map((node) => node.textContent)).toContain("unordered-containers-0.2.21.1");
		expect(links.map((node) => node.textContent)).toContain("megaparsec-9.8.3");
		expect(links.map((node) => node.textContent)).toContain("split-0.2.5.1");
		expect(links.map((node) => node.textContent)).toContain("extra-1.8.1");
		expect(links.map((node) => node.textContent)).toContain("clock-0.8.4");
		expect(links.some((node) => node.textContent === "ghc-9.14.1.20260731")).toBe(false);
		expect(links.every((node) => node.href === `https://hackage.haskell.org/package/${node.textContent}`)).toBe(true);
		expect(links.every((node) => node.target === "_blank" && node.rel === "noopener noreferrer")).toBe(true);
		expect(rail?.children[6]?.children.map((node) => node.id)).toEqual(["scaffold-day", "picture-redo"]);
		expect(find(page, "picture-redo")?.textContent).toBe("Make the picture");
		expect(work?.children.map((node) => node.className ?? node.id)).toEqual(["cycle", "test-cases"]);
		expect(find(page, "puzzle-title")?.textContent).toBe("Widgets");
		expect(find(page, "official-status")?.textContent).toBe("Not run");
		expect(find(page, "official-time")).toBeUndefined();
		expect(walk(find(page, "test-tally") ?? null).some((node) => node.textContent === "0 passed")).toBe(true);
		expect(walk(work ?? null).some((node) => node.textContent === "description")).toBe(false);
		expect(walk(work ?? null).some((node) => node.className === "part-html")).toBe(false);
		expect(find(page, "run-output")?.tag).toBe("details");
		expect(find(page, "run-output")?.open).toBeFalsy();
		expect(walk(work ?? null).some((node) => node.className === "test-cases")).toBe(true);
		expect(find(page, "tab-drawing")).toBeUndefined();
		expect(find(page, "tab-viz")).toBeUndefined();

		render(page, { ...day, visualization: "/viz/2026/2.js" }, { view: "viz", part: 1 });
		const tabs = walk(page.getElementById("panel")).find((node) => node.className === "view-tabs");
		expect(tabs?.children.map((node) => node.textContent)).toEqual(["Test", "Visualization"]);
		expect(find(page, "tab-viz")?.getAttribute("aria-selected")).toBe("true");
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("false");
		expect(find(page, "viz-root")?.dataset.src).toBe("/viz/2026/2.js");
		expect(find(page, "viz-root")?.dataset.part).toBe("1");
		expect(find(page, "stub")).toBeUndefined();
		expect(page.getElementById("run")?.hidden).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Part 1 test cases")).toBe(false);

		const kept = find(page, "pointfree-input");
		if (kept) kept.value = "f x = x + 1";
		const shown = find(page, "pointfree-result");
		if (shown) {
			shown.hidden = false;
			shown.textContent = "f = (+ 1)";
			shown.className = "pointfree-result";
		}
		render(page, day, { view: "cases" });
		expect(find(page, "pointfree-input")?.value).toBe("f x = x + 1");
		expect(find(page, "pointfree-result")?.textContent).toBe("f = (+ 1)");
		expect(find(page, "pointfree-result")?.hidden).toBe(false);
		expect(find(page, "pointfree-result")?.className).toBe("pointfree-result");
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Part 1 test cases")).toBe(true);
		expect(find(page, "stub")).toBeUndefined();
		expect(find(page, "part-1")?.checked).toBe(true);
		expect(find(page, "tab-test")?.getAttribute("aria-selected")).toBe("true");
		expect(find(page, "tab-code")).toBeUndefined();
		expect(page.getElementById("run")?.hidden).toBe(false);
		const boxes = walk(page.getElementById("panel")).filter((node) => node.dataset.case);
		expect(boxes.map((node) => [node.dataset.case, node.checked])).toEqual([
			["small", true],
			["edge", true],
			["official", true],
		]);
		const folded = walk(page.getElementById("panel")).find((node) => node.className === "case-input");
		expect(folded?.open).toBeFalsy();
		expect(walk(page.getElementById("panel")).find((node) => node.dataset.selectAll === "cases")?.checked).toBe(true);

		render(
			page,
			{
				...day,
				scaffold: {
					...scaffold,
					fixtures: [...scaffold.fixtures, { part: 1 as const, name: "from 11", input: "", expected: "19", call: "rotate 11 (R 8)" }],
				},
			},
			{ view: "cases" },
		);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "from 11")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Call")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "rotate 11 (R 8)")).toBe(true);
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "Shown only. Not run.")).toBe(false);
		expect(find(page, "helper-tests")?.open).toBeFalsy();
		expect(walk(page.getElementById("panel")).some((node) => node.dataset.case === "from 11")).toBe(true);
		const selectCall = walk(page.getElementById("panel")).find((node) => node.dataset.selectAll === "cases");
		expect(selectCall?.checked).toBe(true);
		expect(selectCall?.indeterminate).toBe(false);
		expect(
			casesToRun(
				[
					{ part: 1, name: "small", input: "1", expected: "1" },
					{ part: 1, name: "from 11", input: "", expected: "19", call: "rotate 11 (R 8)" },
				],
				undefined,
				false,
			).map((fixture) => fixture.name),
		).toEqual(["small", "from 11"]);

		render(page, day, { view: "cases", picked: { 1: { fixtures: { edge: false }, official: false } } });
		const again = walk(page.getElementById("panel")).filter((node) => node.dataset.case);
		expect(again.map((node) => [node.dataset.case, node.checked])).toEqual([
			["small", true],
			["edge", false],
			["official", false],
		]);
		const selectAll = walk(page.getElementById("panel")).find((node) => node.dataset.selectAll === "cases");
		expect(selectAll?.checked).toBe(false);
		expect(selectAll?.indeterminate).toBe(true);
	});

	test("scaffolding disables the request and does not review a diff", () => {
		const page = fakeDocument();
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false });
		expect(find(page, "scaffold-day")?.textContent).toBe("Scaffold this day");
		expect(find(page, "no-scaffold")?.textContent).toContain("nothing to edit");
		render(page, { ...unlocked, part1: "stored page", canDownloadPart1: false }, { scaffolding: true });
		expect(find(page, "scaffold-day")?.textContent).toBe("Scaffolding");
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "stored page")).toBe(false);
		expect(find(page, "scaffold-day")?.className).toBe("action is-working");
		expect(find(page, "scaffold-day")?.disabled).toBe(true);
		expect(find(page, "scaffold-accept")).toBeUndefined();
		expect(find(page, "scaffold-retry")).toBeUndefined();
		expect(walk(page.getElementById("panel")).some((node) => node.textContent === "What should change?")).toBe(false);
		expect(find(page, "no-scaffold")).toBeDefined();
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
		expect(THINKING_STAGES).toEqual(["solve", "parser", "tests", "picture"]);
		expect(emptyThinking()).toEqual({ solve: "", parser: "", tests: "", picture: "" });
		expect(scaffoldLabel({ phase: "thinking", stage: "solve" })).toBe("Thinking about Solve.hs");
		expect(scaffoldLabel({ phase: "writing", stage: "parser" })).toBe("Writing the parser");
		expect(scaffoldLabel({ phase: "thinking", stage: "tests" })).toBe("Thinking about the tests");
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

	test("each scaffold stage keeps its own thinking", () => {
		let traces = emptyThinking();
		traces = noteThinking(traces, { stage: "solve", thinking: "Parse the rows." });
		traces = noteThinking(traces, { stage: "parser", thinking: "Split on commas." });
		traces = noteThinking(traces, { stage: "tests", thinking: "The example expects 0." });
		traces = noteThinking(traces, { stage: "picture", thinking: "A quiet courtyard." });
		expect(traces.solve).toBe("Parse the rows.");
		expect(traces.parser).toBe("Split on commas.");
		expect(traces.tests).toBe("The example expects 0.");
		expect(traces.picture).toBe("A quiet courtyard.");
		const trimmed = noteThinking(traces, { stage: "solve", thinking: "s".repeat(THINKING_LIMIT) });
		expect(trimmed.tests).toBe("The example expects 0.");
		expect(trimmed.solve.endsWith("s")).toBe(true);
		expect(trimmed.solve.length).toBe(THINKING_LIMIT);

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
		paintStageThinking(doc, traces, "solve", ["solve"]);
		expect(sections.get("solve")?.open).toBe(true);
		expect(sections.get("tests")?.open).toBe(false);

		sections.get("solve")!.open = false;
		paintStageThinking(doc, traces, "solve", ["solve"]);
		expect(sections.get("solve")?.open).toBe(false);

		paintStageThinking(doc, traces, "tests", ["tests"]);
		expect(boxes.get("solve")?.textContent).toContain("Parse the rows.");
		expect(boxes.get("solve")?.hidden).toBe(false);
		expect(sections.get("solve")?.hidden).toBe(false);
		expect(sections.get("solve")?.classList.contains("is-active")).toBe(false);
		expect(sections.get("solve")?.open).toBe(false);
		expect(boxes.get("tests")?.textContent).toBe("The example expects 0.");
		expect(sections.get("tests")?.classList.contains("is-active")).toBe(true);
		expect(sections.get("tests")?.open).toBe(true);
		expect(boxes.get("parser")?.textContent).toBe("Split on commas.");
		expect(boxes.get("picture")?.textContent).toBe("A quiet courtyard.");

		collapseThinkingStage(doc, "solve");
		collapseThinkingStage(doc, "picture");
		expect(sections.get("solve")?.open).toBe(false);
		paintStageThinking(doc, traces, "tests", ["tests"]);
		expect(sections.get("solve")?.open).toBe(false);
		expect(sections.get("tests")?.open).toBe(true);

		paintStageThinking(doc, emptyThinking(), "");
		expect(sections.get("solve")?.open).toBe(false);
		expect(sections.get("tests")?.open).toBe(false);
		paintStageThinking(doc, traces, "solve", ["solve"]);
		expect(sections.get("solve")?.open).toBe(true);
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
		expect(sections.get("solve")?.hidden).toBe(true);
		expect(sections.get("solve")?.stop.hidden).toBe(true);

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
	solve: "module Solve where\npart1 _ = 0\n",
	parts: [{ part: 1 as const, stub: "module Solve where\npart1 _ = 0\n" }],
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
	href?: string;
	target?: string;
	rel?: string;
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
