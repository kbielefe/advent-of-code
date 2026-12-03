import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import {
	exportSource,
	picturePromptFrom,
	proposalForStage,
	proposalFromModel,
	appendPart2,
	part2Binding,
	saveParse,
	saveSolve,
	scaffoldPicture,
	scaffoldStages,
	writePart2Stage,
	writeScaffoldStage,
	type ScaffoldProposal,
	type ScaffoldStage,
} from "./scaffold-accept";
import type { ModelComplete } from "./scaffold-model";
import { databaseFileName, openStore, type Store } from "./store";

const PNG =
	"iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==";

const parseSource = "module Parse where\nparse = Input\n";
const solveSource = "module Solve where\npart1 _ = 0\n";

const proposal: ScaffoldProposal = {
	files: [
		{ path: "Parse.hs", source: parseSource },
		{ path: "Solve.hs", source: solveSource },
	],
	fixtures: [{ part: 1 as const, name: "example", input: "1\n", expected: "0" }],
	picture: PNG,
};

describe("scaffold accept", () => {
	test("stores solve, parser, fixtures, and the picture without drawing or appending", () => {
		withStore((store) => {
			writeScaffoldStage(store, 2025, 3, "parser", proposalForStage(JSON.stringify(proposal), "parser"));
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toBe(parseSource);
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.edited).toBe(false);
			expect(store.scaffoldFile("2025/3", "Export.hs")).toBeNull();
			expect(store.scaffoldFile("2025/3", "Solve.hs")).toBeNull();

			writeScaffoldStage(store, 2025, 3, "solve", proposalForStage(JSON.stringify(proposal), "solve"));
			expect(store.scaffoldFile("2025/3", "Solve.hs")).toMatchObject({ source: solveSource, edited: false, role: "human" });
			const exported = store.scaffoldFile("2025/3", "Export.hs")?.source ?? "";
			expect(exported).toBe(exportSource(parseSource, solveSource));
			expect(exported).toContain('foreign export ccall "part1"');
			expect(exported).not.toContain('foreign export ccall "part2"');
			expect(exported).not.toContain('foreign export ccall "answer"');
			expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();

			writeScaffoldStage(store, 2025, 3, "tests", proposalForStage(JSON.stringify(proposal), "tests"));
			writeScaffoldStage(store, 2025, 3, "picture", { files: [], fixtures: [], picture: PNG });
			expect(store.scaffoldFixtures("2025/3")).toEqual([
				{ scope: "2025/3", part: 1, name: "example", input: "1\n", expected: "0" },
			]);
			expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);

			const replaced = "module Solve where\npart1 _ = 1\npart2 _ = 2\n";
			writeScaffoldStage(store, 2025, 3, "solve", {
				files: [{ path: "Solve.hs", source: replaced }],
				fixtures: [],
				picture: null,
			});
			expect(store.scaffoldFile("2025/3", "Solve.hs")).toMatchObject({ source: replaced, edited: false });
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain('foreign export ccall "part2"');
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain("DaySolve.part2");

			const rows = "module Rows where\nparse = Rows\n";
			writeScaffoldStage(store, 2025, 3, "parser", {
				files: [{ path: "Parse.hs", source: rows }],
				fixtures: [],
				picture: null,
			});
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toBe(rows);
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain("import qualified Rows as DayParse");
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toBe(replaced);
		});
	});

	test("replaces the fixture list and leaves an edited solve or parser", () => {
		withStore((store) => {
			writeScaffoldStage(store, 2025, 3, "parser", {
				files: [{ path: "Parse.hs", source: parseSource }],
				fixtures: [],
				picture: null,
			});
			writeScaffoldStage(store, 2025, 3, "solve", {
				files: [{ path: "Solve.hs", source: solveSource }],
				fixtures: [],
				picture: null,
			});
			writeScaffoldStage(store, 2025, 3, "tests", {
				files: [{ path: "Solve.hs", source: "module Solve where\npart1 _ = 9\n" }],
				fixtures: [
					{ part: 1, name: "example", input: "1\n", expected: "0" },
					{ part: 1, name: "from 11", input: "", expected: "19", call: "rotate 11 (R 8)" },
				],
				picture: null,
			});
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toBe(solveSource);
			expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example", "from 11"]);

			writeScaffoldStage(store, 2025, 3, "tests", {
				files: [],
				fixtures: [{ part: 1, name: "only", input: "2\n", expected: "1" }],
				picture: null,
			});
			expect(store.scaffoldFixtures("2025/3")).toEqual([
				{ scope: "2025/3", part: 1, name: "only", input: "2\n", expected: "1" },
			]);

			expect(saveSolve(store, 2025, 3, solveSource)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.edited).toBe(false);
			const edited = "module Solve where\npart1 _ = 4\n";
			expect(saveSolve(store, 2025, 3, edited)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Solve.hs")).toMatchObject({ source: edited, edited: true });
			expect(saveSolve(store, 2025, 3, edited)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.edited).toBe(true);
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain('foreign export ccall "part1"');
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).not.toContain('foreign export ccall "part2"');

			writeScaffoldStage(store, 2025, 3, "solve", {
				files: [{ path: "Solve.hs", source: "module Solve where\npart1 _ = 8\n" }],
				fixtures: [],
				picture: null,
			});
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toBe(edited);

			store.putScaffoldFile({
				scope: "2025/3",
				path: "Parse.hs",
				role: "generated",
				source: "module Parse where\nhuman\n",
			});
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.edited).toBe(true);
			const beforeExport = store.scaffoldFile("2025/3", "Export.hs")?.source;
			writeScaffoldStage(store, 2025, 3, "parser", {
				files: [{ path: "Parse.hs", source: "module Parse where\nmodel\n" }],
				fixtures: [],
				picture: null,
			});
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("human");
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toBe(beforeExport);

			expect(saveParse(store, 2025, 3, "  ")).toEqual({ ok: false, message: "Parse.hs is empty." });
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("human");
			const parsed = "module DayParse where\nparse = id\n";
			expect(saveParse(store, 2025, 3, parsed)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Parse.hs")).toMatchObject({
				source: parsed,
				edited: true,
				role: "generated",
			});
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain("import qualified DayParse as DayParse");
			expect(saveParse(store, 2025, 3, parsed)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.edited).toBe(true);
			writeScaffoldStage(store, 2025, 3, "parser", {
				files: [{ path: "Parse.hs", source: "module Parse where\nmodel again\n" }],
				fixtures: [],
				picture: null,
			});
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toBe(parsed);
		});
	});

	test("saves a parser row when the day still uses per-part stubs", () => {
		withStore((store) => {
			expect(saveParse(store, 2025, 4, "module Parse where\n")).toEqual({
				ok: false,
				message: "This day has no scaffold.",
			});
			store.putParser(2025, 4, "module Parse where\nparse = id\n");
			expect(saveParse(store, 2025, 4, "module Parse where\nparse = lines\n")).toEqual({ ok: true });
			expect(store.parser(2025, 4)).toBe("module Parse where\nparse = lines\n");
		});
	});

	test("appends part2 onto an edited module and keeps part 1 fixtures", () => {
		expect(part2Binding("module Solve where\npart1 _ = 9\n\npart2 :: Input -> Int\npart2 _ = 0\n")).toBe(
			"part2 :: Input -> Int\npart2 _ = 0",
		);
		const edited = "module Solve where\npart1 _ = 4\n";
		expect(appendPart2(edited, "module Solve where\npart1 _ = 9\npart2 _ = 0\n")).toBe(
			"module Solve where\npart1 _ = 4\n\npart2 _ = 0\n",
		);
		expect(appendPart2("module Solve where\npart1 _ = 4\npart2 _ = 1\n", "part2 _ = 0\n")).toBe(
			"module Solve where\npart1 _ = 4\npart2 _ = 1\n",
		);
		expect(() => appendPart2(edited, "module Solve where\npart1 _ = 9\n")).toThrow(/no part2/);

		withStore((store) => {
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Parse.hs",
				role: "generated",
				source: parseSource,
			});
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Solve.hs",
				role: "human",
				source: edited,
				edited: true,
			});
			store.putScaffoldFixture({
				scope: "2025/3",
				part: 1,
				name: "kept",
				input: "1\n",
				expected: "4",
			});
			writePart2Stage(store, 2025, 3, "solve", {
				files: [{ path: "Solve.hs", source: "module Solve where\npart1 _ = 9\npart2 _ = 0\n" }],
				fixtures: [],
				picture: null,
			});
			expect(store.scaffoldFile("2025/3", "Solve.hs")).toMatchObject({
				source: "module Solve where\npart1 _ = 4\n\npart2 _ = 0\n",
				edited: true,
			});
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain('foreign export ccall "part2"');
			writePart2Stage(store, 2025, 3, "tests", {
				files: [],
				fixtures: [
					{ part: 1, name: "replaced", input: "9\n", expected: "1" },
					{ part: 2, name: "second", input: "2\n", expected: "0" },
				],
				picture: null,
			});
			expect(store.scaffoldFixtures("2025/3").map((fixture) => [fixture.part, fixture.name])).toEqual([
				[1, "kept"],
				[2, "second"],
			]);
			writePart2Stage(store, 2025, 3, "tests", { files: [], fixtures: [], picture: null });
			expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["kept", "second"]);
		});
	});

	test("an explicit edited flag sticks only when the source changes", () => {
		withStore((store) => {
			store.putScaffoldFile({ scope: "2025/3", path: "Solve.hs", role: "human", source: solveSource });
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.edited).toBe(false);
			store.putScaffoldFile({ scope: "2025/3", path: "Solve.hs", role: "human", source: solveSource, edited: true });
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.edited).toBe(false);
			const next = "module Solve where\npart1 _ = 3\n";
			store.putScaffoldFile({ scope: "2025/3", path: "Solve.hs", role: "human", source: next, edited: true });
			expect(store.scaffoldFile("2025/3", "Solve.hs")).toMatchObject({ source: next, edited: true });
			store.putScaffoldFile({ scope: "2025/3", path: "Solve.hs", role: "human", source: "module Solve where\npart1 _ = 5\n" });
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.edited).toBe(false);
		});
	});

	test("each stage keeps only the piece it was asked for", () => {
		const raw = JSON.stringify({
			...proposal,
			files: [...proposal.files, { path: "Draw.js", source: "export function mount() {}\n" }],
		});
		expect(proposalForStage(raw, "solve").files).toEqual([{ path: "Solve.hs", source: solveSource }]);
		expect(proposalForStage(raw, "parser").files).toEqual([{ path: "Parse.hs", source: parseSource }]);
		expect(proposalForStage(raw, "tests")).toEqual({ files: [], fixtures: proposal.fixtures, picture: null });
		expect(proposalForStage(JSON.stringify({ fixtures: [] }), "tests").fixtures).toEqual([]);
		expect(proposalFromModel(raw).files.map((file) => file.path)).toEqual(["Parse.hs", "Solve.hs"]);
		expect(picturePromptFrom(JSON.stringify({ prompt: "  A quiet courtyard.  " }))).toBe("A quiet courtyard.");
		expect(() => proposalForStage(raw, "picture")).toThrow(/returns a prompt/);
		expect(() => proposalForStage(JSON.stringify({ files: [] }), "solve")).toThrow(/no Solve\.hs/);
		expect(() => proposalForStage(JSON.stringify({ files: [{ path: "Solve.hs", source: solveSource }] }), "parser")).toThrow(
			/no Parse\.hs/,
		);
		expect(() => picturePromptFrom(JSON.stringify({ files: proposal.files }))).toThrow(/no picture prompt/);
		expect(() => proposalFromModel(JSON.stringify({ files: [] }))).toThrow(/nothing to write/);
		expect(() =>
			proposalFromModel(JSON.stringify({ files: [{ path: "Export.hs", source: "module Export where\n" }] })),
		).toThrow(/Export\.hs/);
		expect(() =>
			proposalFromModel(JSON.stringify({ files: [{ path: "Draw.js", source: "export function mount() {}\n" }] })),
		).toThrow(/nothing to write/);
	});

	test("exports part1 and part2 from those bindings", () => {
		expect(exportSource(parseSource, "module Solve where\nanswer _ = 0\n")).not.toContain('foreign export ccall "part1"');
		expect(exportSource(parseSource, solveSource)).toContain('foreign export ccall "part1"');
		expect(exportSource(parseSource, "module Solve where\npart1 _ = 0\npart2 _ = 1\n")).toContain(
			'foreign export ccall "part2"',
		);
	});

	test("keeps a call fixture and refuses a call that is not one expression", () => {
		expect(
			proposalFromModel(
				JSON.stringify({
					fixtures: [{ part: 1, name: "from 11", input: "", expected: "19", call: " rotate 11 (R 8) " }],
				}),
			).fixtures,
		).toEqual([{ part: 1, name: "from 11", input: "", expected: "19", call: "rotate 11 (R 8)" }]);
		expect(() =>
			proposalFromModel(JSON.stringify({ fixtures: [{ part: 1, name: "x", input: "", expected: "1", call: "doIt; more" }] })),
		).toThrow(/one expression/);
		expect(() =>
			proposalFromModel(JSON.stringify({ fixtures: [{ part: 1, name: "x", input: "", expected: "1", call: "answer 1" }] })),
		).toThrow(/one expression/);
	});

	test("the picture stage writes a prompt and then asks for the still", async () => {
		let seen = "";
		const complete: ModelComplete = async ({ system, user }) => {
			expect(system).toContain('Reply with `{ "prompt": "..." }`.');
			expect(user).toBe("puzzle");
			return JSON.stringify({ prompt: "  A quiet courtyard.  " });
		};
		const result = await scaffoldPicture(
			complete,
			"puzzle",
			new AbortController().signal,
			() => {},
			async ({ prompt, signal }) => {
				expect(signal?.aborted).toBe(false);
				seen = prompt;
				return PNG;
			},
		);
		expect(seen).toBe("A quiet courtyard.");
		expect(result).toEqual({
			ok: true,
			stage: "picture",
			proposal: { files: [], fixtures: [], picture: PNG },
		});
	});

	test("a picture request failure stays on that stage", async () => {
		const result = await scaffoldPicture(
			async () => JSON.stringify({ prompt: "A quiet courtyard." }),
			"puzzle",
			new AbortController().signal,
			() => {},
			async () => {
				throw new Error("The picture request failed (503).");
			},
		);
		expect(result).toEqual({
			ok: false,
			stage: "picture",
			message: "The picture request failed (503).",
			reason: "model-error",
		});
	});

	test("runs every chat on the puzzle alone, and a failure does not stop the others", async () => {
		const users: string[] = [];
		const started: string[] = [];
		let release = () => {};
		const gate = new Promise<void>((resolve) => {
			release = resolve;
		});
		let mark = () => {};
		const allStarted = new Promise<void>((resolve) => {
			mark = resolve;
		});
		const complete: ModelComplete = async ({ system, user }) => {
			const stage = stageOf(system);
			started.push(stage);
			users.push(user);
			if (started.length === 4) mark();
			await gate;
			if (stage === "parser") throw new Error("parser broke");
			if (stage === "tests") return "not json";
			return JSON.stringify({
				...proposal,
				files: [...proposal.files, { path: "Draw.js", source: "export function mount() {}\n" }],
				prompt: "A quiet courtyard.",
			});
		};
		const seen: { ok: boolean; stage: ScaffoldStage }[] = [];
		const pending = scaffoldStages(
			complete,
			"puzzle text",
			new AbortController().signal,
			() => {},
			(result) => {
				seen.push({ ok: result.ok, stage: result.stage });
			},
			undefined,
			async () => PNG,
		);
		await allStarted;
		expect(new Set(started)).toEqual(new Set(["solve", "parser", "tests", "picture"]));
		expect(users).toEqual(["puzzle text", "puzzle text", "puzzle text", "puzzle text"]);
		release();
		const finished = await pending;
		expect(finished.ok).toBe(true);
		expect(finished.proposal.files.map((file) => file.path)).toEqual(["Solve.hs"]);
		expect(finished.proposal.picture).toBe(PNG);
		expect(seen).toEqual(
			expect.arrayContaining([
				{ ok: true, stage: "solve" },
				{ ok: false, stage: "parser" },
				{ ok: false, stage: "tests" },
				{ ok: true, stage: "picture" },
			]),
		);
		expect(seen.find((item) => item.stage === "parser")).toEqual({ ok: false, stage: "parser" });
	});

	test("skips an edited solve or parser and still runs tests and picture", async () => {
		const started: string[] = [];
		const complete: ModelComplete = async ({ system, user }) => {
			started.push(stageOf(system));
			expect(user).toBe("puzzle");
			expect(user).not.toContain("previous attempt");
			return JSON.stringify({ ...proposal, prompt: "A quiet courtyard." });
		};
		const finished = await scaffoldStages(
			complete,
			"puzzle",
			new AbortController().signal,
			() => {},
			() => {},
			undefined,
			async () => PNG,
			{ solveEdited: true, parserEdited: true },
		);
		expect(started.sort()).toEqual(["picture", "tests"]);
		expect(finished.proposal.files).toEqual([]);
		expect(finished.proposal.fixtures).toEqual(proposal.fixtures);
	});

	test("a parent abort rejects the run", async () => {
		const controller = new AbortController();
		controller.abort();
		await expect(
			scaffoldStages(
				async () => {
					throw new Error("called");
				},
				"puzzle",
				controller.signal,
				() => {},
				() => {},
				undefined,
				async () => PNG,
			),
		).rejects.toThrow(/aborted/);
	});

	test("stopping one stage leaves the others running", async () => {
		const tests = new AbortController();
		tests.abort();
		const started: string[] = [];
		const results: ScaffoldStage[] = [];
		await scaffoldStages(
			async ({ system }) => {
				started.push(stageOf(system));
				return JSON.stringify({ ...proposal, prompt: "A quiet courtyard." });
			},
			"puzzle",
			new AbortController().signal,
			() => {},
			(result) => {
				if (!result.ok) results.push(result.stage);
			},
			(stage) => (stage === "tests" ? tests.signal : new AbortController().signal),
			async () => PNG,
		);
		expect(started.sort()).toEqual(["parser", "picture", "solve"]);
		expect(results).toEqual(["tests"]);
	});
});

function stageOf(system: string): string {
	const match = /Stage: (solve|parser|tests|picture)/.exec(system);
	if (!match?.[1]) throw new Error("The scaffold prompt has no stage.");
	return match[1];
}

function withStore(run: (store: Store) => void): void {
	const dir = mkdtempSync(join(tmpdir(), "aoc-scaffold-accept-"));
	const store = openStore(join(dir, databaseFileName));
	try {
		run(store);
	} finally {
		store.close();
		rmSync(dir, { recursive: true, force: true });
	}
}
