import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import type { Server } from "node:http";
import { describe, expect, test } from "vitest";
import type { AdventHeaders, HttpGet, HttpResponse } from "./download";
import { ensureAnswerWasm } from "./answer-wasm";
import { createApp, type BenchCompile } from "./server";
import type { ImagineImage, ModelComplete } from "./scaffold-model";
import { databaseFileName, openStore, type Store } from "./store";

const UNLOCK = "2025-12-03T05:00:00.000Z";
const SESSION = "cafebabe";
const PNG =
	"iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==";
const PROMPT = "A quiet courtyard.";

describe("workshop server", () => {
	test("asks for a session only when the download would be sent", async () => {
		const http = recorder(async () => ({ status: 200, body: "<article>part one</article>" }));
		await withServer(UNLOCK, http.get, async ({ base, store }) => {
			expect(await post(base, "/api/download", { year: 2025, day: 3, target: "page", part: 1 })).toEqual({
				status: 200,
				body: { ok: false, reason: "no-session" },
			});
			expect(http.calls).toEqual([]);

			expect((await post(base, "/api/session", { sessionId: "not hex" })).status).toBe(400);
			expect(store.sessionId()).toBeNull();
			expect(await post(base, "/api/session", { sessionId: `  ${SESSION}\n` })).toEqual({
				status: 200,
				body: { ok: true },
			});

			expect(await post(base, "/api/download", { year: 2025, day: 3, target: "page", part: 1 })).toEqual({
				status: 200,
				body: { ok: true, text: "<article>part one</article>" },
			});
			expect(http.calls).toEqual([
				{
					url: "https://adventofcode.com/2025/day/3",
					headers: {
						userAgent: expect.any(String),
						cookie: `session=${SESSION}`,
					},
				},
			]);

			const day = await get(base, "/api/day?year=2025&day=3");
			expect(day.part1).toBe("<article>part one</article>");
			expect(day.part1Html).toBeNull();
			expect(day.canDownloadPart1).toBe(false);
			expect(JSON.stringify(day)).not.toContain(SESSION);

			expect(await post(base, "/api/download", { year: 2025, day: 3, target: "page", part: 1 })).toMatchObject({
				body: { ok: false, reason: "cached" },
			});
			expect(http.calls).toHaveLength(1);
		});
	});

	test("a guess and a scratch stay on this machine", async () => {
		const http = recorder();
		await withServer(UNLOCK, http.get, async ({ base, store }) => {
			store.putOfficialInput(2025, 3, "10\n");
			expect(await post(base, "/api/scratch", { year: 2025, day: 3, name: " ", body: "x" })).toEqual({
				status: 200,
				body: { ok: false, message: "A scratch input needs a name." },
			});
			expect(await post(base, "/api/scratch", { year: 2025, day: 3, name: " tiny ", body: "1\n" })).toEqual({
				status: 200,
				body: { ok: true, scratches: [{ name: "tiny", body: "1\n" }] },
			});
			expect(store.inputs(2025, 3)).toEqual([
				{ year: 2025, day: 3, kind: "official", name: null, body: "10\n" },
				{ year: 2025, day: 3, kind: "scratch", name: "tiny", body: "1\n" },
			]);
			const day = await get(base, "/api/day?year=2025&day=3");
			expect(day.input).toBe("10\n");
			expect(day.scratches).toEqual([{ name: "tiny", body: "1\n" }]);
			expect(day.guesses).toEqual([]);

			expect(
				await post(base, "/api/guess", { year: 2025, day: 3, part: 1, answer: "042", verdict: "incorrect" }),
			).toMatchObject({ status: 200, body: { ok: true } });
			expect(
				await post(base, "/api/guess", { year: 2025, day: 3, part: 1, answer: "42", verdict: "high" }),
			).toMatchObject({
				status: 200,
				body: { ok: false, warning: "This answer is already incorrect." },
			});
			expect(store.guesses(2025, 3, 1).map((guess) => guess.answer)).toEqual(["42"]);
			expect(await post(base, "/api/guess", { year: 2025, day: 3, part: 1, answer: "nope", verdict: "high" })).toMatchObject({
				status: 400,
			});
			expect(await post(base, "/api/scratch/remove", { year: 2025, day: 3, name: "tiny" })).toMatchObject({
				status: 200,
				body: { ok: true, scratches: [] },
			});
			expect(store.inputs(2025, 3)).toEqual([{ year: 2025, day: 3, kind: "official", name: null, body: "10\n" }]);
			expect(http.calls).toEqual([]);
		});
	});

	test("before unlock there is a countdown and no download", async () => {
		const http = recorder();
		await withServer("2025-12-03T04:59:59.999Z", http.get, async ({ base }) => {
			const day = await get(base, "/api/day?year=2025&day=3");
			expect(day.locked).toBe(true);
			expect(day.unlocksAt).toBe(UNLOCK);
			expect(day.canDownloadPart1).toBe(false);
			expect(day.canDownloadPart2).toBe(false);
			expect(day.canDownloadInput).toBe(false);
			expect(await post(base, "/api/download", { year: 2025, day: 3, target: "input" })).toEqual({
				status: 200,
				body: { ok: false, reason: "locked", unlocksAt: UNLOCK },
			});
			expect(http.calls).toEqual([]);
		});
	});

	test("the part page and the input can be downloaded together", async () => {
		const http = recorder(async (url) => ({ status: 200, body: url.endsWith("/input") ? "10\n" : "<article>part one</article>" }));
		await withServer(UNLOCK, http.get, async ({ base, store }) => {
			store.setSessionId(SESSION);
			expect(await post(base, "/api/download", { year: 2025, day: 3, target: "page", part: 1 })).toMatchObject({
				body: { ok: true },
			});
			expect(await post(base, "/api/download", { year: 2025, day: 3, target: "input" })).toMatchObject({
				body: { ok: true, text: "10\n" },
			});
			const day = await get(base, "/api/day?year=2025&day=3");
			expect(day.throttle).toBeNull();
			expect(day.part1).toBe("<article>part one</article>");
			expect(day.input).toBe("10\n");
			expect(http.calls).toHaveLength(2);
		});
	});

	test("a 429 with Retry-After reports the time left and does not ask again", async () => {
		const http = recorder(async () => ({ status: 429, body: "slow down", headers: { "Retry-After": "120" } }));
		await withServer(UNLOCK, http.get, async ({ base, store }) => {
			store.setSessionId(SESSION);
			expect(await post(base, "/api/download", { year: 2025, day: 3, target: "input" })).toMatchObject({
				body: { ok: false, reason: "throttled", timeLeft: "2 minutes" },
			});
			const again = await post(base, "/api/download", { year: 2025, day: 1, target: "page", part: 1 });
			expect(again.body).toMatchObject({ ok: false, reason: "throttled", timeLeft: "2 minutes" });
			const day = await get(base, "/api/day?year=2025&day=3");
			expect(day).toMatchObject({ throttle: { timeLeft: "2 minutes" } });
			expect(http.calls).toHaveLength(1);
		});
	});

	test("a later visit reads the store and does not request again", async () => {
		const http = recorder(async () => ({ status: 200, body: "10\n20\n" }));
		await withServer(UNLOCK, http.get, async ({ base, store, dir }) => {
			store.setSessionId(SESSION);
			await post(base, "/api/download", { year: 2025, day: 3, target: "input" });

			const againHttp = recorder();
			const reopened = openStore(join(dir, databaseFileName));
			const server = createApp({
				store: reopened,
				http: againHttp.get,
				now: () => new Date("2025-12-03T06:00:00.000Z"),
			});
			const nested = await listen(server);
			try {
				const day = await get(nested.base, "/api/day?year=2025&day=3");
				expect(day.input).toBe("10\n20\n");
				expect(day.canDownloadInput).toBe(false);
				expect(againHttp.calls).toEqual([]);
			} finally {
				reopened.close();
				await nested.close();
			}
		});
	});

	test("refuses a day the event did not have", async () => {
		const http = recorder();
		await withServer(UNLOCK, http.get, async ({ base }) => {
			expect((await post(base, "/api/download", { year: 2025, day: 13, target: "input" })).status).toBe(400);
			expect((await post(base, "/api/download", { year: 2026, day: 13, target: "input" })).status).toBe(400);
			const day = await get(base, "/api/day?year=2025&day=12");
			expect(day.next).toEqual({ year: 2026, day: 1 });
			expect(day.prev).toEqual({ year: 2025, day: 11 });
			const last = await get(base, "/api/day?year=2026&day=12");
			expect(last.next).toBeNull();
			expect(last.prev).toEqual({ year: 2026, day: 11 });
			expect(http.calls).toEqual([]);
		});
	});

	test("the haskell page loads the wasm artifact with the WASI shim", async () => {
		const http = recorder();
		await withServer(UNLOCK, http.get, async ({ base }) => {
			const html = await fetch(`${base}/haskell`).then((response) => response.text());
			expect(html).toContain('id="result"');
			expect(html).toContain("@bjorn3/browser_wasi_shim");
			expect(html).toContain("/haskell.js");
			const shim = await fetch(`${base}/wasi/index.js`);
			expect(shim.status).toBe(200);
			expect(shim.headers.get("content-type")).toContain("javascript");
			expect(await shim.text()).toContain("WASI");
			expect((await fetch(`${base}/wasi/../package.json`)).status).toBe(404);
			expect((await fetch(`${base}/wasi/not-a-module.js`)).status).toBe(404);
			const viz = await fetch(`${base}/viz/2026/2.js`);
			expect(viz.status).toBe(200);
			expect(viz.headers.get("content-type")).toContain("javascript");
			expect(await viz.text()).toContain("export function mount");
			expect((await fetch(`${base}/viz/2026/3.js`)).status).toBe(404);
			expect((await fetch(`${base}/viz/2026/../server.ts`)).status).toBe(404);
			const shown = await get(base, "/api/day?year=2026&day=2");
			expect(shown.visualization).toBe("/viz/2026/2.js");
			const bare = await get(base, "/api/day?year=2026&day=3");
			expect(bare.visualization).toBeNull();

			ensureAnswerWasm();
			const wasm = await fetch(`${base}/answer.wasm`);
			expect(wasm.status).toBe(200);
			expect(wasm.headers.get("content-type")).toBe("application/wasm");
			const bytes = new Uint8Array(await wasm.arrayBuffer());
			expect(Buffer.from(bytes.subarray(0, 4)).toString("utf8")).toBe("\0asm");
			expect(http.calls).toEqual([]);
		});
	});

	test("the page shell contains the session dialog and hides snow when motion is reduced", async () => {
		const http = recorder();
		await withServer(UNLOCK, http.get, async ({ base }) => {
			const html = await fetch(`${base}/`).then((response) => response.text());
			expect(html).toContain('rel="icon" href="/favicon.svg"');
			expect(html).toContain('class="repo-link" href="https://github.com/kbielefe/advent-of-code"');
			expect(html).toContain('id="run"');
			expect(html).toContain('id="session-dialog"');
			expect(html).toContain('id="key-dialog"');
			expect(html).toContain('id="key-input"');
			expect(html).toContain("Save and scaffold");
			expect(html).toContain('type="password"');
			expect(html).not.toContain("Download part");
			const css = await fetch(`${base}/app.css`).then((response) => response.text());
			expect(css).toContain("@media (max-width: 800px)");
			expect(css).toContain("@media (prefers-reduced-motion: reduce)");
			expect(css).toContain(".snow");
			const icon = await fetch(`${base}/favicon.svg`);
			expect(icon.headers.get("content-type")).toBe("image/svg+xml");
			expect(await icon.text()).toContain("#a93226");
			const snow = await fetch(`${base}/snow.js`).then((response) => response.text());
			expect(snow).toContain("export function renderSnow");
			expect((await fetch(`${base}/grid`)).status).toBe(404);
			expect((await fetch(`${base}/grid.html`)).status).toBe(404);
			expect((await fetch(`${base}/grid.js`)).status).toBe(404);
			expect((await fetch(`${base}/grid-demo.js`)).status).toBe(404);
			const guesses = await fetch(`${base}/guesses.js`).then((response) => response.text());
			expect(guesses).toContain("export function guessPanel");
			const scratch = await fetch(`${base}/scratch.js`).then((response) => response.text());
			expect(scratch).toContain("export function scratchPane");
			const duration = await fetch(`${base}/duration.js`).then((response) => response.text());
			expect(duration).toContain("export function formatDuration");
			expect(http.calls).toEqual([]);
		});
	});

	test("a scaffolded day is on the day payload, and a run compiles that stub once", async () => {
		let calls = 0;
		let release = () => {};
		const gate = new Promise<void>((resolve) => {
			release = resolve;
		});
		const compile: BenchCompile = async (input) => {
			calls += 1;
			expect(input.stub).toBe("answer = 1\n");
			expect(input.parser).toContain("module Parse");
			await gate;
			return { ok: true, wasm: Buffer.from("wasm") };
		};
		const http = recorder();
		await withServer(
			UNLOCK,
			http.get,
			async ({ base, store }) => {
				store.putParser(2025, 3, "module Parse where\nparse :: String -> Int\nparse = read\n");
				store.putStub(2025, 3, 1, "old\n");
				store.putFixture({ year: 2025, day: 3, part: 1, name: "small", input: "1", expected: "1" });
				store.putFixture({ year: 2025, day: 3, part: 2, name: "later", input: "2", expected: "2" });

				const day = await get(base, "/api/day?year=2025&day=3");
				expect(day.scaffold).toMatchObject({
					parts: [{ part: 1, stub: "old\n" }],
					fixtures: [
						{ part: 1, name: "small" },
						{ part: 2, name: "later" },
					],
				});

				const first = post(base, "/api/run", { year: 2025, day: 3, part: 1, stub: "answer = 1\n" });
				await waitFor(() => calls === 1);
				const second = await post(base, "/api/run", { year: 2025, day: 3, part: 1, stub: "answer = 2\n" });
				expect(second.body).toEqual({ ok: false, reason: "busy" });
				release();
				expect(await first).toEqual({ status: 200, body: { ok: true, wasm: Buffer.from("wasm").toString("base64") } });
				expect(calls).toBe(1);
				expect(store.stub(2025, 3, 1)).toBe("answer = 1\n");
			},
			{ compile },
		);
	});

	test("a Solve.hs run compiles the source on screen", async () => {
		const seen: Array<{ binding?: string; stub: string; parser: string }> = [];
		const compile: BenchCompile = async (input) => {
			seen.push({ binding: input.binding, stub: input.stub, parser: input.parser });
			return { ok: true, wasm: Buffer.from("wasm") };
		};
		const http = recorder();
		await withServer(
			UNLOCK,
			http.get,
			async ({ base, store }) => {
				store.putScaffoldFile({
					scope: "2025/3",
					path: "Parse.hs",
					role: "generated",
					source: "module Parse where\nparse = id\n",
				});
				store.putScaffoldFile({
					scope: "2025/3",
					path: "Solve.hs",
					role: "human",
					source: "module Solve where\npart1 _ = 0\n",
				});
				expect(await post(base, "/api/run", { year: 2025, day: 3, part: 1, source: "   " })).toEqual({
					status: 200,
					body: { ok: false, reason: "compile", output: "Solve.hs is empty." },
				});
				expect(seen).toEqual([]);
				const source = "module Solve where\npart1 _ = 1\npart2 _ = 2\n";
				expect(await post(base, "/api/run", { year: 2025, day: 3, part: 1, source })).toEqual({
					status: 200,
					body: { ok: true, wasm: Buffer.from("wasm").toString("base64") },
				});
				expect(await post(base, "/api/run", { year: 2025, day: 3, part: 2, source })).toEqual({
					status: 200,
					body: { ok: true, wasm: Buffer.from("wasm").toString("base64") },
				});
				expect(seen).toEqual([
					{ binding: "part1", stub: source, parser: "module Parse where\nparse = id\n" },
					{ binding: "part2", stub: source, parser: "module Parse where\nparse = id\n" },
				]);
				store.putScaffoldFixture({
					scope: "2025/3",
					part: 1,
					name: "from 11",
					input: "",
					expected: "19",
					call: "rotate 11 (R 8)",
				});
				expect(await post(base, "/api/run", { year: 2025, day: 3, part: 1, source })).toMatchObject({
					status: 200,
					body: { ok: true },
				});
				expect(seen[2]).toEqual({ binding: "part1", stub: source, parser: "module Parse where\nparse = id\n" });
				const nextParser = "module DayParse where\nparse = lines\n";
				expect(await post(base, "/api/run", { year: 2025, day: 3, part: 1, source, parser: nextParser })).toMatchObject({
					status: 200,
					body: { ok: true },
				});
				expect(seen[3]).toEqual({ binding: "part1", stub: source, parser: nextParser });
				expect(store.scaffoldFile("2025/3", "Parse.hs")).toMatchObject({ source: nextParser, edited: true });
				expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain("import qualified DayParse as DayParse");
				expect(await post(base, "/api/run", { year: 2025, day: 3, part: 1, source, parser: " " })).toEqual({
					status: 200,
					body: { ok: false, reason: "compile", output: "Parse.hs is empty." },
				});
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toBe(nextParser);
				const day = await get(base, "/api/day?year=2025&day=3");
				expect(day.scaffold).toMatchObject({
					fixtures: [{ part: 1, name: "from 11", call: "rotate 11 (R 8)", expected: "19" }],
				});
				expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toBe(source);
			},
			{ compile },
		);
	});

	test("a compiler error is text and an unscaffolded day does not compile", async () => {
		let calls = 0;
		const compile: BenchCompile = async () => {
			calls += 1;
			return { ok: false, output: "no parse" };
		};
		const http = recorder();
		await withServer(
			UNLOCK,
			http.get,
			async ({ base, store }) => {
				expect((await post(base, "/api/run", { year: 2025, day: 3, part: 1, stub: "answer = 1\n" })).status).toBe(400);
				expect((await post(base, "/api/stub", { year: 2025, day: 3, part: 1, source: "answer = 1\n" })).status).toBe(400);
				expect(calls).toBe(0);

				store.putParser(2025, 3, "   ");
				store.putStub(2025, 3, 1, "answer = 1\n");
				expect(await post(base, "/api/run", { year: 2025, day: 3, part: 1, stub: "answer = 2\n" })).toEqual({
					status: 200,
					body: { ok: false, reason: "compile", output: "This day has no parser." },
				});

				store.putParser(2025, 3, "module Parse where\n");
				expect(await post(base, "/api/run", { year: 2025, day: 3, part: 1, stub: "answer = 2\n" })).toEqual({
					status: 200,
					body: { ok: false, reason: "compile", output: "no parse" },
				});
				expect(store.stub(2025, 3, 1)).toBe("answer = 2\n");
				expect(calls).toBe(1);

				expect(await post(base, "/api/stub", { year: 2025, day: 3, part: 1, source: "answer = 3\n" })).toEqual({
					status: 200,
					body: { ok: true },
				});
				expect(store.stub(2025, 3, 1)).toBe("answer = 3\n");
			},
			{ compile },
		);
	});

	test("a solve stage stores Solve.hs when that chat returns", async () => {
		const part1 = "stored-part-one-9f3a";
		const part2 = "stored-part-two-9f3a";
		const users = new Set<string>();
		let calls = 0;
		let releaseOthers = () => {};
		const others = new Promise<void>((resolve) => {
			releaseOthers = resolve;
		});
		const model: ModelComplete = async ({ system, user }) => {
			calls += 1;
			users.add(user);
			if (stageOf(system) !== "solve") await others;
			return JSON.stringify({
				files: [
					{ path: "Parse.hs", source: "module Parse where\nparse = Input\n" },
					{ path: "Solve.hs", source: "module Solve where\npart1 _ = 0\n" },
					{ path: "Draw.js", source: "export function mount() {}\n" },
				],
				fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }],
				picture: PNG,
				prompt: PROMPT,
			});
		};
		const http = recorder();
		await withServer(
			UNLOCK,
			http.get,
			async ({ base, store }) => {
				expect(await post(base, "/api/scaffold", { year: 2025, day: 3 })).toEqual({
					status: 200,
					body: { ok: false, message: "Download the page before scaffolding." },
				});
				expect(calls).toBe(0);

				store.putPage({ year: 2025, day: 3, part: 1, text: part1, fetchedAt: UNLOCK });
				store.putPage({ year: 2025, day: 3, part: 2, text: part2, fetchedAt: UNLOCK });
				const pending = post(base, "/api/scaffold", { year: 2025, day: 3 });
				await waitFor(() => store.scaffoldFile("2025/3", "Solve.hs") !== null);
				expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("part1 _ = 0");
				expect(store.scaffoldFile("2025/3", "Solve.hs")?.edited).toBe(false);
				expect(store.scaffoldFile("2025/3", "Parse.hs")).toBeNull();
				expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
				releaseOthers();
				const asked = await pending;
				expect(users).toEqual(new Set([`${part1}\n\n${part2}`]));
				expect(JSON.stringify({ year: 2025, day: 3 })).not.toContain(part1);
				expect(calls).toBe(4);
				expect(http.calls).toEqual([]);
				expect(asked).toEqual({ status: 200, body: { ok: true } });
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
				expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain('foreign export ccall "part1"');
				expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example"]);
				expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);
				expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
				expect((await post(base, "/api/scaffold/accept", { year: 2025, day: 3 })).status).toBe(404);

				store.putScaffoldFile({
					scope: "2025/3",
					path: "Parse.hs",
					role: "generated",
					source: "module Parse where\nhuman\n",
				});
				releaseOthers();
				const again = await post(base, "/api/scaffold", { year: 2025, day: 3 });
				expect(again.body).toEqual({ ok: true });
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("human");
				expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example"]);
			},
			{ model },
		);
	});

	test("scaffolding streams thinking before the model finishes", async () => {
		let release: () => void = () => {};
		const gate = new Promise<void>((resolve) => {
			release = resolve;
		});
		const model: ModelComplete = async (_input, onProgress) => {
			onProgress?.({ phase: "thinking", thinking: "Count the rows." });
			await gate;
			return JSON.stringify({
				files: [
					{ path: "Parse.hs", source: "module Parse where\nparse = Input\n" },
					{ path: "Solve.hs", source: "module Solve where\nanswer _ = 0\n" },
					{ path: "Draw.js", source: "export function mount() {}\n" },
				],
				fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }],
				picture: PNG,
				prompt: PROMPT,
			});
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				const response = await fetch(`${base}/api/scaffold`, {
					method: "POST",
					headers: { "content-type": "application/json" },
					body: JSON.stringify({ year: 2025, day: 3 }),
				});
				expect(response.headers.get("content-type")).toContain("text/event-stream");
				const reader = response.body?.getReader();
				if (!reader) throw new Error("no stream");
				const decoder = new TextDecoder();
				try {
					const first = await Promise.race([
						reader.read(),
						new Promise<never>((_, reject) => setTimeout(() => reject(new Error("thinking was not streamed")), 500)),
					]);
					const chunk = decoder.decode(first.value);
					expect(chunk).toContain("Count the rows.");
					expect(chunk).not.toContain("event: result");
					release();
					let rest = "";
					while (true) {
						const next = await reader.read();
						if (next.done) break;
						rest += decoder.decode(next.value, { stream: true });
					}
					expect(rest).toContain('"ok":true');
					expect(`${chunk}${rest}`).not.toContain("stored page");
				} finally {
					release();
				}
			},
			{ model },
		);
	});

	test("solve, parser, tests, and picture run together on the puzzle alone", async () => {
		const order: string[] = [];
		const users = new Map<string, string>();
		let release = () => {};
		const gate = new Promise<void>((resolve) => {
			release = resolve;
		});
		let mark = () => {};
		const allStarted = new Promise<void>((resolve) => {
			mark = resolve;
		});
		const model: ModelComplete = async ({ system, user }) => {
			const stage = stageOf(system);
			order.push(stage);
			users.set(stage, user);
			if (order.length === 4) mark();
			await gate;
			return fullScaffold();
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored-part-one", fetchedAt: UNLOCK });
				const pending = fetch(`${base}/api/scaffold`, {
					method: "POST",
					headers: { "content-type": "application/json" },
					body: JSON.stringify({ year: 2025, day: 3 }),
				});
				try {
					await Promise.race([
						allStarted,
						new Promise<never>((_, reject) => {
							setTimeout(() => reject(new Error("the four chats did not start together")), 500);
						}),
					]);
					expect(new Set(order)).toEqual(new Set(["solve", "parser", "tests", "picture"]));
					expect(users.get("solve")).toBe("stored-part-one");
					expect(users.get("parser")).toBe("stored-part-one");
					expect(users.get("tests")).toBe("stored-part-one");
					expect(users.get("picture")).toBe("stored-part-one");
					release();
					const events = parseSse(await (await pending).text());
					const stages = events.filter((event) => event.event === "stage");
					expect(stages.map((event) => event.data.stage)).toEqual(
						expect.arrayContaining(["solve", "parser", "tests", "picture"]),
					);
					expect(stages.find((event) => event.data.stage === "picture")?.data).toMatchObject({
						ok: true,
						picture: PNG,
					});
					expect(stages.find((event) => event.data.stage === "solve")?.data).toEqual({ ok: true, stage: "solve" });
					expect(events.at(-1)).toEqual({ event: "result", data: { ok: true } });
					expect(JSON.stringify(events)).not.toContain("proposal");
					expect(JSON.stringify(events)).not.toContain("diff");
					expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("part1 _ = 0");
					expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
					expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
					expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example"]);
				} finally {
					release();
				}
			},
			{ model },
		);
	});

	test("extra feedback is not sent, and each stage is stored when it returns", async () => {
		const users = new Map<string, string>();
		let calls = 0;
		const previousSource = `module Parse where\n${"p".repeat(5000)}\n`;
		const model: ModelComplete = async ({ system, user }) => {
			calls += 1;
			users.set(stageOf(system), user);
			return fullScaffold();
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored-part-one", fetchedAt: UNLOCK });
				const asked = await post(base, "/api/scaffold", {
					year: 2025,
					day: 3,
					feedback: " Use the example. ",
					previous: {
						picture: PNG,
						files: [{ path: "Parse.hs", source: previousSource }],
						fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }],
					},
				});
				expect(asked).toEqual({ status: 200, body: { ok: true } });
				expect(calls).toBe(4);
				for (const user of users.values()) {
					expect(user).toBe("stored-part-one");
					expect(user).not.toContain("previous attempt");
					expect(user).not.toContain(previousSource);
				}
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
				expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("part1 _ = 0");
				expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example"]);
				expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);
				expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
			},
			{ model },
		);
	});

	test("a solve failure still lets the other chats finish", async () => {
		const order: string[] = [];
		const model: ModelComplete = async ({ system }) => {
			order.push(stageOf(system));
			if (stageOf(system) === "solve") throw new Error("The model took too long.");
			return fullScaffold();
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				const response = await fetch(`${base}/api/scaffold`, {
					method: "POST",
					headers: { "content-type": "application/json" },
					body: JSON.stringify({ year: 2025, day: 3 }),
				});
				const events = parseSse(await response.text());
				expect(new Set(order)).toEqual(new Set(["solve", "parser", "tests", "picture"]));
				expect(events.find((event) => event.data.stage === "solve")?.data).toMatchObject({
					ok: false,
					message: "The model took too long.",
				});
				expect(events.at(-1)).toEqual({ event: "result", data: { ok: true } });
				expect(store.scaffoldFile("2025/3", "Solve.hs")).toBeNull();
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
			},
			{ model },
		);
	});

	test("a fixture failure still draws and then pictures the day", async () => {
		const order: string[] = [];
		const model: ModelComplete = async ({ system }) => {
			const stage = stageOf(system);
			order.push(stage);
			if (stage === "tests") throw new Error("The model took too long.");
			return fullScaffold();
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				const response = await fetch(`${base}/api/scaffold`, {
					method: "POST",
					headers: { "content-type": "application/json" },
					body: JSON.stringify({ year: 2025, day: 3 }),
				});
				const events = parseSse(await response.text());
				expect(new Set(order)).toEqual(new Set(["solve", "parser", "tests", "picture"]));
				expect(events.find((event) => event.event === "stage" && event.data.stage === "tests")?.data).toMatchObject({
					ok: false,
					message: "The model took too long.",
				});
				expect(events.find((event) => event.event === "stage" && event.data.stage === "parser")?.data.ok).toBe(true);
				expect(events.find((event) => event.event === "stage" && event.data.stage === "picture")?.data).toMatchObject({
					ok: true,
					picture: PNG,
				});
				expect(events.at(-1)).toEqual({ event: "result", data: { ok: true } });
				expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
				expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("part1 _ = 0");
				expect(store.scaffoldFixtures("2025/3")).toEqual([]);
				expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
			},
			{ model },
		);
	});

	test("a picture redo stores a new png and leaves the other files", async () => {
		let calls = 0;
		const model: ModelComplete = async ({ system }, onProgress) => {
			calls += 1;
			expect(stageOf(system)).toBe("picture");
			onProgress?.({ phase: "thinking", thinking: "A quiet scene." });
			return JSON.stringify({ prompt: PROMPT });
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				expect(await post(base, "/api/scaffold/picture", { year: 2025, day: 3 })).toEqual({
					status: 200,
					body: { ok: false, message: "Download the page before scaffolding." },
				});
				expect(calls).toBe(0);
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				store.putScaffoldFile({
					scope: "2025/3",
					path: "Parse.hs",
					role: "generated",
					source: "module Parse where\nparse = Input\n",
				});
				const asked = await post(base, "/api/scaffold/picture", { year: 2025, day: 3 });
				expect(asked).toEqual({ status: 200, body: { ok: true, picture: PNG } });
				expect(calls).toBe(1);
				expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
				expect(store.scaffoldFile("2025/3", "Solve.hs")).toBeNull();
			},
			{ model },
		);
	});

	test("stopping the tests leaves the other chats running", async () => {
		const seen = { base: "", tests: false, solve: false, order: [] as string[] };
		const model: ModelComplete = async ({ system, signal }) => {
			const stage = stageOf(system);
			seen.order.push(stage);
			signal?.addEventListener("abort", () => {
				if (stage === "tests") seen.tests = true;
				if (stage === "solve") seen.solve = true;
			});
			if (stage === "tests") await stoppedStage(signal, seen.base, "tests");
			return fullScaffold();
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				seen.base = base;
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				const response = await fetch(`${base}/api/scaffold`, {
					method: "POST",
					headers: { "content-type": "application/json" },
					body: JSON.stringify({ year: 2025, day: 3 }),
				});
				const events = parseSse(await response.text());
				expect(new Set(seen.order)).toEqual(new Set(["solve", "parser", "tests", "picture"]));
				expect(seen.tests).toBe(true);
				expect(seen.solve).toBe(false);
				expect(events.find((event) => event.event === "stage" && event.data.stage === "tests")?.data).toMatchObject({
					ok: false,
					message: "Stopped.",
				});
				expect(events.find((event) => event.event === "stage" && event.data.stage === "solve")?.data).toEqual({
					ok: true,
					stage: "solve",
				});
				expect(events.at(-1)).toEqual({ event: "result", data: { ok: true } });
				expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);
				expect(store.scaffoldFixtures("2025/3")).toEqual([]);
				expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("part1 _ = 0");
				expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
			},
			{ model },
		);
	});

	test("stopping solve leaves the other chats running", async () => {
		const seen = { base: "", order: [] as string[] };
		const model: ModelComplete = async ({ system, signal }) => {
			const stage = stageOf(system);
			seen.order.push(stage);
			if (stage === "solve") await stoppedStage(signal, seen.base, "solve");
			return fullScaffold();
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				seen.base = base;
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				const response = await fetch(`${base}/api/scaffold`, {
					method: "POST",
					headers: { "content-type": "application/json" },
					body: JSON.stringify({ year: 2025, day: 3 }),
				});
				const events = parseSse(await response.text());
				expect(new Set(seen.order)).toEqual(new Set(["solve", "parser", "tests", "picture"]));
				expect(events.find((event) => event.data.stage === "solve")?.data).toMatchObject({
					ok: false,
					message: "Stopped.",
				});
				expect(events.at(-1)).toEqual({ event: "result", data: { ok: true } });
				expect(store.scaffoldFile("2025/3", "Solve.hs")).toBeNull();
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
				expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);
			},
			{ model },
		);
	});

	test("stopping the picture keeps the earlier scaffold and stores no png", async () => {
		const seen = { base: "", order: [] as string[] };
		const model: ModelComplete = async ({ system, signal }) => {
			const stage = stageOf(system);
			seen.order.push(stage);
			if (stage === "picture") await stoppedStage(signal, seen.base, "picture");
			return fullScaffold();
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				seen.base = base;
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				const response = await fetch(`${base}/api/scaffold`, {
					method: "POST",
					headers: { "content-type": "application/json" },
					body: JSON.stringify({ year: 2025, day: 3 }),
				});
				const events = parseSse(await response.text());
				expect(new Set(seen.order)).toEqual(new Set(["solve", "parser", "tests", "picture"]));
				expect(events.find((event) => event.event === "stage" && event.data.stage === "picture")?.data).toMatchObject({
					ok: false,
					message: "Stopped.",
				});
				expect(events.at(-1)).toEqual({ event: "result", data: { ok: true } });
				expect(store.picture("2025/3")).toBeNull();
				expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
				expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("part1 _ = 0");
				expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example"]);
				expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
			},
			{ model },
		);
	});

	test("stopping a stage that is not running does nothing", async () => {
		await withServer(UNLOCK, recorder().get, async ({ base }) => {
			expect(await post(base, "/api/scaffold/stop", { year: 2025, day: 3, stage: "export" })).toEqual({
				status: 400,
				body: { ok: false, message: "That stage cannot be stopped." },
			});
			expect(await post(base, "/api/scaffold/stop", { year: 2025, day: 3, stage: "stubs" })).toEqual({
				status: 400,
				body: { ok: false, message: "That stage cannot be stopped." },
			});
			expect(await post(base, "/api/scaffold/stop", { year: 2025, day: 3, stage: "drawing" })).toEqual({
				status: 400,
				body: { ok: false, message: "That stage cannot be stopped." },
			});
			expect(await post(base, "/api/scaffold/stop", { year: 2025, day: 3, stage: "tests" })).toEqual({
				status: 200,
				body: { ok: true },
			});
		});
	});

	test("a model failure arrives on the scaffold stream", async () => {
		const model: ModelComplete = async (_input, onProgress) => {
			onProgress?.({ phase: "connected" });
			throw new Error("The model sent no response before the connection gave up.");
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				const response = await fetch(`${base}/api/scaffold`, {
					method: "POST",
					headers: { "content-type": "application/json" },
					body: JSON.stringify({ year: 2025, day: 3 }),
				});
				const events = parseSse(await response.text());
				expect(events.find((event) => event.event === "stage" && event.data.stage === "solve")?.data).toMatchObject({
					ok: false,
					message: "The model sent no response before the connection gave up.",
				});
				expect(events.at(-1)).toEqual({ event: "result", data: { ok: true } });
			},
			{ model },
		);
	});

	test("scaffolding before unlock does not ask the model", async () => {
		let calls = 0;
		const model: ModelComplete = async () => {
			calls += 1;
			return "{}";
		};
		await withServer(
			"2025-12-03T04:59:59.999Z",
			recorder().get,
			async ({ base, store }) => {
				store.putPage({ year: 2025, day: 3, part: 1, text: "page", fetchedAt: UNLOCK });
				expect(await post(base, "/api/scaffold", { year: 2025, day: 3 })).toEqual({
					status: 200,
					body: { ok: false, message: "This day is still locked." },
				});
				expect(calls).toBe(0);
			},
			{ model },
		);
	});

	test("scaffolding without a stored key does not call the network", async () => {
		const http = recorder();
		await withServer(UNLOCK, http.get, async ({ base, store }) => {
			store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
			expect(await post(base, "/api/scaffold", { year: 2025, day: 3 })).toEqual({
				status: 200,
				body: { ok: false, reason: "no-key", message: "The xAI key is not set." },
			});
			expect(http.calls).toEqual([]);
			expect(store.apiKey()).toBeNull();
		});
	});

	test("stores a trimmed xAI key and does not return it on the day", async () => {
		const key = "xai-test-key-1234567890";
		await withServer(UNLOCK, recorder().get, async ({ base, store }) => {
			expect(await post(base, "/api/xai-key", { apiKey: "has space" })).toEqual({
				status: 400,
				body: { ok: false, message: "The xAI key was refused." },
			});
			expect(store.apiKey()).toBeNull();
			expect(await post(base, "/api/xai-key", {})).toEqual({
				status: 400,
				body: { ok: false, message: "The xAI key was refused." },
			});
			expect(await post(base, "/api/xai-key", { apiKey: `  ${key}\n` })).toEqual({
				status: 200,
				body: { ok: true },
			});
			expect(store.apiKey()).toBe(key);
			const day = await get(base, "/api/day?year=2025&day=3");
			expect(JSON.stringify(day)).not.toContain(key);
		});
	});

	test("a stored key builds the model for that scaffold and stays out of the response", async () => {
		const key = "xai-test-key-1234567890";
		const seen: string[] = [];
		const modelFromKey = (apiKey: string): ModelComplete => {
			seen.push(apiKey);
			return async () =>
				JSON.stringify({
					files: [
						{ path: "Parse.hs", source: "module Parse where\nparse = Input\n" },
						{ path: "Solve.hs", source: "module Solve where\nanswer _ = 0\n" },
						{ path: "Draw.js", source: "export function mount() {}\n" },
					],
					fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }],
					picture: PNG,
					prompt: PROMPT,
				});
		};
		const imagineFromKey = (apiKey: string): ImagineImage => {
			seen.push(apiKey);
			return async ({ prompt }) => {
				expect(prompt).toBe(PROMPT);
				return PNG;
			};
		};
		await withServer(
			UNLOCK,
			recorder().get,
			async ({ base, store }) => {
				store.setApiKey(key);
				store.putPage({ year: 2025, day: 3, part: 1, text: "stored page", fetchedAt: UNLOCK });
				const asked = await post(base, "/api/scaffold", { year: 2025, day: 3 });
				expect(seen).toEqual([key, key]);
				expect(asked.status).toBe(200);
				expect(asked.body.ok).toBe(true);
				expect(JSON.stringify(asked)).not.toContain(key);
			},
			{ modelFromKey, imagineFromKey },
		);
	});

	test("the day page edits the stored solve module", async () => {
		await withServer(UNLOCK, recorder().get, async ({ base, store }) => {
			store.putPage({ year: 2025, day: 3, part: 1, text: "page", fetchedAt: UNLOCK });
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Parse.hs",
				role: "generated",
				source: "module Parse where\nparse = Input\n",
			});
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Solve.hs",
				role: "human",
				source: "module Solve where\npart1 _ = 0\npart2 _ = 1\n",
			});
			const day = await get(base, "/api/day?year=2025&day=3");
			const scaffold = day.scaffold as { parser: string; solve: string; parts: { part: number }[] };
			expect(scaffold.parser).toContain("parse = Input");
			expect(scaffold.solve).toContain("part2 _ = 1");
			expect(scaffold.parts.map((part) => part.part)).toEqual([1, 2]);
			expect(scaffold).not.toHaveProperty("drawing");
			expect((await post(base, "/api/scaffold/accept", { year: 2025, day: 3 })).status).toBe(404);

			expect(
				await post(base, "/api/scaffold/solve", {
					year: 2025,
					day: 3,
					source: "module Solve where\npart1 _ = 4\n",
				}),
			).toEqual({ status: 200, body: { ok: true } });
			expect(store.scaffoldFile("2025/3", "Solve.hs")).toMatchObject({
				source: "module Solve where\npart1 _ = 4\n",
				edited: true,
			});
			const exported = store.scaffoldFile("2025/3", "Export.hs")?.source ?? "";
			expect(exported).toContain('foreign export ccall "part1"');
			expect(exported).not.toContain('foreign export ccall "part2"');
			expect(exported).not.toContain('foreign export ccall "answer"');

			const parsed = "module DayParse where\nparse = read\n";
			expect(await post(base, "/api/scaffold/parse", { year: 2025, day: 3, source: parsed })).toEqual({
				status: 200,
				body: { ok: true },
			});
			expect(store.scaffoldFile("2025/3", "Parse.hs")).toMatchObject({ source: parsed, edited: true });
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain("import qualified DayParse as DayParse");
			expect(await post(base, "/api/scaffold/parse", { year: 2025, day: 3, source: " " })).toEqual({
				status: 200,
				body: { ok: false, message: "Parse.hs is empty." },
			});
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toBe(parsed);
		});
	});

	test("the day payload renders the extracted article and keeps the raw page", async () => {
		const article = `<article class="day-desc"><h2>--- Day 3: Widgets ---</h2><p>Count the <em>widgets</em>.</p><script>alert(1)</script><img src="https://adventofcode.com/favicon.png"></article>`;
		const raw = `<header>site header</header>${article}<footer>site footer</footer>`;
		await withServer(UNLOCK, recorder().get, async ({ base, store }) => {
			store.putPage({ year: 2025, day: 3, part: 1, text: raw, fetchedAt: UNLOCK });
			const day = await get(base, "/api/day?year=2025&day=3");
			expect(day.part1).toBe(raw);
			expect(day.part1Html).toContain("Count the <em>widgets</em>.");
			expect(day.part1Html).not.toContain("site header");
			expect(day.part1Html).not.toContain("<script");
			expect(day.part1Html).not.toContain("<img");
			expect(day.part1Html).not.toContain("adventofcode.com");
		});
	});

	test("the day payload includes the stored picture and null when there is none", async () => {
		await withServer("2025-12-03T04:00:00.000Z", recorder().get, async ({ base, store }) => {
			store.putPicture("2025/3", Buffer.from(PNG, "base64"));
			const locked = await get(base, "/api/day?year=2025&day=3");
			expect(locked.locked).toBe(true);
			expect(locked.picture).toBe(PNG);
		});
		await withServer(UNLOCK, recorder().get, async ({ base, store }) => {
			expect((await get(base, "/api/day?year=2025&day=3")).picture).toBeNull();
			store.putPicture("2025/3", Buffer.from(PNG, "base64"));
			const day = await get(base, "/api/day?year=2025&day=3");
			expect(day.picture).toBe(PNG);
			expect(day.locked).toBe(false);
		});
	});

	test("uses the dev clock for the day on screen", async () => {
		const http = recorder();
		await withServer("2025-12-03T04:00:00.000Z", http.get, async ({ base }) => {
			const day = await get(base, "/api/day");
			expect(day).toMatchObject({ year: 2025, day: 3, locked: true });
		});
		await withServer("2026-10-29T12:00:00.000Z", http.get, async ({ base }) => {
			const day = await get(base, "/api/day");
			expect(day).toMatchObject({
				year: 2026,
				day: 1,
				locked: true,
				unlocksAt: "2026-12-01T05:00:00.000Z",
			});
		});
		await withServer("2026-12-01T03:00:00.000Z", http.get, async ({ base }) => {
			const day = await get(base, "/api/day");
			expect(day).toMatchObject({
				year: 2026,
				day: 1,
				locked: true,
				unlocksAt: "2026-12-01T05:00:00.000Z",
				canDownloadPart1: false,
				canDownloadInput: false,
			});
		});
	});

	test("an edited Solve.hs is left alone and is not sent to the chats", async () => {
		const users = new Map<string, string>();
		const model: ModelComplete = async ({ system, user }) => {
			users.set(stageOf(system), user);
			return fullScaffold();
		};
		await withServer(UNLOCK, recorder().get, async ({ base, store }) => {
			store.putPage({ year: 2025, day: 3, part: 1, text: "stored-part-one", fetchedAt: UNLOCK });
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Parse.hs",
				role: "generated",
				source: "module Parse where\nparse = Input\n",
			});
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Solve.hs",
				role: "human",
				source: "module Solve where\npart1 _ = 4\n",
				edited: true,
			});
			expect((await post(base, "/api/scaffold", { year: 2025, day: 3 })).body).toEqual({ ok: true });
			expect(users.has("solve")).toBe(false);
			expect(users.get("parser")).toBe("stored-part-one");
			expect(users.get("picture")).toBe("stored-part-one");
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("part1 _ = 4");
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.edited).toBe(true);
		}, { model });
	});

	test("part 2 appends a stub onto an edited Solve.hs and adds part 2 fixtures", async () => {
		const article = `<article class="day-desc"><h2 id="part2">--- Part Two ---</h2><p>part two text</p></article>`;
		const users: string[] = [];
		let calls = 0;
		const model: ModelComplete = async ({ system, user }) => {
			calls += 1;
			users.push(user);
			if (system.includes("Stage: part2-tests")) {
				return JSON.stringify({
					fixtures: [
						{ part: 1, name: "nope", input: "9\n", expected: "1" },
						{ part: 2, name: "second", input: "2\n", expected: "0" },
					],
				});
			}
			if (system.includes("Stage: part2")) {
				return JSON.stringify({
					files: [{ path: "Solve.hs", source: "module Solve where\npart1 _ = 9\npart2 _ = 0\n" }],
				});
			}
			throw new Error("unexpected stage");
		};
		await withServer(UNLOCK, recorder().get, async ({ base, store }) => {
			expect((await post(base, "/api/scaffold/part2", { year: 2025, day: 3 })).body).toEqual({
				ok: false,
				message: "Download part 2 before adding it.",
			});
			store.putPage({ year: 2025, day: 3, part: 2, text: article, fetchedAt: UNLOCK });
			expect((await post(base, "/api/scaffold/part2", { year: 2025, day: 3 })).body).toEqual({
				ok: false,
				message: "Scaffold this day before adding part 2.",
			});
			store.putPage({ year: 2025, day: 3, part: 1, text: "stored-part-one", fetchedAt: UNLOCK });
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Parse.hs",
				role: "generated",
				source: "module Parse where\nparse = Input\n",
			});
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Solve.hs",
				role: "human",
				source: "module Solve where\npart1 _ = 4\n",
				edited: true,
			});
			store.putScaffoldFixture({ scope: "2025/3", part: 1, name: "kept", input: "1\n", expected: "4" });
			const before = await get(base, "/api/day?year=2025&day=3");
			expect(before.canAddPart2).toBe(true);
			expect(calls).toBe(0);

			expect((await post(base, "/api/scaffold/part2", { year: 2025, day: 3 })).body).toEqual({ ok: true });
			expect(calls).toBe(2);
			expect(users).toEqual([article, article]);
			expect(store.scaffoldFile("2025/3", "Solve.hs")).toMatchObject({
				source: "module Solve where\npart1 _ = 4\n\npart2 _ = 0\n",
				edited: true,
			});
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain('foreign export ccall "part2"');
			expect(store.picture("2025/3")).toBeNull();
			expect(store.scaffoldFixtures("2025/3").map((fixture) => [fixture.part, fixture.name])).toEqual([
				[1, "kept"],
				[2, "second"],
			]);
			const after = await get(base, "/api/day?year=2025&day=3");
			expect(after.canAddPart2).toBe(false);
			expect((after.scaffold as { parts: { part: number }[] }).parts.map((part) => part.part)).toEqual([1, 2]);

			expect((await post(base, "/api/scaffold/part2", { year: 2025, day: 3 })).body).toEqual({ ok: true });
			expect(calls).toBe(2);
		}, { model });
	});

	test("pointfree converts one expression and reports a refusal", async () => {
		await withServer(UNLOCK, recorder().get, async ({ base }) => {
			expect(await post(base, "/api/pointfree", {})).toEqual({
				status: 400,
				body: { ok: false, message: "An expression is required." },
			});
			expect(await post(base, "/api/pointfree", { source: "  f x = x + 1  " })).toEqual({
				status: 200,
				body: { ok: true, result: "got:  f x = x + 1  " },
			});
			expect(await post(base, "/api/pointfree", { source: "nope" })).toEqual({
				status: 200,
				body: { ok: false, message: "Pointfree could not read that expression." },
			});
		}, {
			pointfree(source) {
				if (source === "nope") return { ok: false, message: "Pointfree could not read that expression." };
				return { ok: true, result: `got:${source}` };
			},
		});
	});
});

function recorder(handler: (url: string) => Promise<HttpResponse> = async () => ({ status: 404, body: "" })): {
	calls: { url: string; headers: AdventHeaders }[];
	get: HttpGet;
} {
	const calls: { url: string; headers: AdventHeaders }[] = [];
	return {
		calls,
		get: async (url, headers) => {
			calls.push({ url, headers });
			return handler(url);
		},
	};
}

async function withServer(
	now: string,
	http: HttpGet,
	run: (ctx: { base: string; store: Store; dir: string }) => Promise<void>,
	extras: {
		compile?: BenchCompile;
		model?: ModelComplete;
		modelFromKey?: (apiKey: string) => ModelComplete;
		imagine?: ImagineImage;
		imagineFromKey?: (apiKey: string) => ImagineImage;
		pointfree?: (source: string) => { ok: true; result: string } | { ok: false; message: string };
	} = {},
): Promise<void> {
	const dir = mkdtempSync(join(tmpdir(), "aoc-workshop-"));
	const store = openStore(join(dir, databaseFileName));
	const server = createApp({
		store,
		http,
		now: () => new Date(now),
		publicDir: join(process.cwd(), "public"),
		compile: extras.compile,
		model: extras.model,
		modelFromKey: extras.modelFromKey,
		imagine: extras.imagine ?? (extras.imagineFromKey ? undefined : async () => PNG),
		imagineFromKey: extras.imagineFromKey,
		pointfree: extras.pointfree,
	});
	const running = await listen(server);
	try {
		await run({ base: running.base, store, dir });
	} finally {
		store.close();
		await running.close();
		rmSync(dir, { recursive: true, force: true });
	}
}

function listen(server: Server): Promise<{ base: string; close: () => Promise<void> }> {
	return new Promise((resolve) => {
		server.listen(0, "127.0.0.1", () => {
			const address = server.address();
			if (!address || typeof address === "string") throw new Error("no port");
			resolve({
				base: `http://127.0.0.1:${address.port}`,
				close: () =>
					new Promise((done, reject) => {
						server.close((error) => (error ? reject(error) : done()));
					}),
			});
		});
	});
}

async function post(base: string, path: string, body: unknown): Promise<{ status: number; body: Record<string, unknown> }> {
	const response = await fetch(`${base}${path}`, {
		method: "POST",
		headers: { "content-type": "application/json" },
		body: JSON.stringify(body),
	});
	return { status: response.status, body: await responseBody(response) };
}

async function responseBody(response: Response): Promise<Record<string, unknown>> {
	const type = response.headers.get("content-type") ?? "";
	if (!type.includes("text/event-stream")) return (await response.json()) as Record<string, unknown>;
	const result = parseSse(await response.text()).find((event) => event.event === "result");
	if (!result) throw new Error("The scaffold stream has no result.");
	return result.data;
}

async function stoppedStage(signal: AbortSignal | undefined, base: string, stage: string): Promise<never> {
	let aborted = signal?.aborted === true;
	signal?.addEventListener("abort", () => {
		aborted = true;
	});
	const stopped = await fetch(`${base}/api/scaffold/stop`, {
		method: "POST",
		headers: { "content-type": "application/json" },
		body: JSON.stringify({ year: 2025, day: 3, stage }),
	});
	if (!stopped.ok) throw new Error(`The ${stage} stage was not stopped.`);
	if (!aborted && !signal?.aborted) {
		await new Promise<void>((resolve, reject) => {
			const timer = setTimeout(() => reject(new Error(`The ${stage} stage was not stopped.`)), 500);
			signal?.addEventListener(
				"abort",
				() => {
					clearTimeout(timer);
					resolve();
				},
				{ once: true },
			);
		});
	}
	const error = new Error("The operation was aborted.");
	error.name = "AbortError";
	throw error;
}

function stageOf(system: string): string {
	const match = /Stage: (solve|parser|tests|picture)/.exec(system);
	if (!match?.[1]) throw new Error("The scaffold prompt has no stage.");
	return match[1];
}

function fullScaffold(): string {
	return JSON.stringify({
		files: [
			{ path: "Parse.hs", source: "module Parse where\nparse = Input\n" },
			{ path: "Solve.hs", source: "module Solve where\npart1 _ = 0\n" },
			{ path: "Draw.js", source: "export function mount() {}\n" },
		],
		fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }],
		picture: PNG,
		prompt: PROMPT,
	});
}

function parseSse(text: string): { event: string; data: Record<string, unknown> }[] {
	return text
		.replace(/\r\n/g, "\n")
		.split("\n\n")
		.filter((part) => part.trim() !== "")
		.map((part) => {
			let event = "message";
			const dataLines: string[] = [];
			for (const line of part.split("\n")) {
				if (line.startsWith("event:")) event = line.slice(6).trim();
				else if (line.startsWith("data:")) dataLines.push(line.slice(5).trimStart());
			}
			return { event, data: JSON.parse(dataLines.join("\n")) as Record<string, unknown> };
		});
}

async function waitFor(ready: () => boolean): Promise<void> {
	for (let attempt = 0; attempt < 50; attempt += 1) {
		if (ready()) return;
		await new Promise((resolve) => setTimeout(resolve, 10));
	}
	throw new Error("timed out waiting");
}

async function get(base: string, path: string): Promise<Record<string, unknown>> {
	const response = await fetch(`${base}${path}`);
	return (await response.json()) as Record<string, unknown>;
}
