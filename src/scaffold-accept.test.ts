import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import {
	acceptScaffold,
	diffScaffold,
	exportSource,
	mergedSolve,
	picturePromptFrom,
	proposalForStage,
	proposalFromModel,
	scaffoldPicture,
	scaffoldRequestText,
	scaffoldRetry,
	type ScaffoldProposal,
} from "./scaffold-accept";
import type { ModelComplete } from "./scaffold-model";
import { databaseFileName, openStore, scaffoldScope, type Store } from "./store";

const PNG =
	"iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==";

const proposal: ScaffoldProposal = {
	files: [
		{ path: "Parse.hs", source: "module Parse where\nparse = Input\n" },
		{ path: "Solve.hs", source: "module Solve where\nanswer _ = 0\n" },
		{ path: "Draw.js", source: "export function mount() {}\n" },
	],
	fixtures: [{ part: 1 as const, name: "example", input: "1\n", expected: "0" }],
	picture: PNG,
};

describe("scaffold accept", () => {
	test("reads a fenced model response and diffs it against an empty day", () => {
		withStore((store) => {
			const parsed = proposalFromModel("```json\n" + JSON.stringify(proposal) + "\n```");
			const diff = diffScaffold(store, scaffoldScope(2025, 3), parsed);
			expect(diff.refusal).toBeNull();
			expect(diff.files.find((file) => file.path === "Parse.hs")).toMatchObject({
				action: "add",
				lines: [
					{ kind: "add", text: "module Parse where" },
					{ kind: "add", text: "parse = Input" },
				],
			});
			expect(diff.fixtures).toEqual(proposal.fixtures);
		});
	});

	test("writes generated files, a new Solve.hs, fixtures, and the picture", () => {
		withStore((store) => {
			expect(acceptScaffold(store, 2025, 3, proposal)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.edited).toBe(false);
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("answer _ = 0");
			const exported = store.scaffoldFile("2025/3", "Export.hs")?.source ?? "";
			expect(exported).toContain('foreign export ccall "parse"');
			expect(exported).toContain('foreign export ccall "answer"');
			expect(exported).not.toContain('foreign export ccall "part2"');
			expect(exported).toBe(exportSource(proposal.files[0].source, proposal.files[1].source));
			expect(store.scaffoldFixtures("2025/3")).toEqual([
				{ scope: "2025/3", part: 1, name: "example", input: "1\n", expected: "0" },
			]);
			expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);

			const againParse = "module Rows where\nparse = Rows\n";
			const again = {
				...proposal,
				files: [
					{ path: "Parse.hs" as const, source: againParse },
					{ path: "Solve.hs" as const, source: "module Solve where\nanswer _ = 1\npart2 _ = 2\n" },
					{ path: "Draw.js" as const, source: "export function mount() {}\n" },
				],
			};
			expect(acceptScaffold(store, 2025, 3, again)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Rows");
			const kept = store.scaffoldFile("2025/3", "Solve.hs")?.source ?? "";
			expect(kept).toContain("answer _ = 0");
			expect(kept).not.toContain("answer _ = 1");
			expect(kept).toContain("part2 _ = 2");
			const refreshed = store.scaffoldFile("2025/3", "Export.hs")?.source;
			expect(refreshed).toBe(exportSource(againParse, kept));
			expect(refreshed).toContain("import qualified Rows as DayParse");
			expect(refreshed).not.toBe(exported);
			expect(refreshed).toContain('foreign export ccall "part2"');
		});
	});

	test("exports part2 when that solve file defines it", () => {
		withStore((store) => {
			const solve = "module Solve where\nanswer _ = 0\npart2 _ = 1\n";
			const withPart2: ScaffoldProposal = {
				...proposal,
				files: proposal.files.map((file) => (file.path === "Solve.hs" ? { ...file, source: solve } : file)),
			};
			expect(acceptScaffold(store, 2025, 4, withPart2)).toEqual({ ok: true });
			const source = store.scaffoldFile("2025/4", "Export.hs")?.source ?? "";
			expect(source).toContain('foreign export ccall "part2"');
			expect(source).toContain("DaySolve.part2");
			expect(source).toBe(exportSource(proposal.files[0].source, solve));
		});
	});

	test("a refused accept leaves Export.hs as it was", () => {
		withStore((store) => {
			expect(acceptScaffold(store, 2025, 3, proposal)).toEqual({ ok: true });
			const before = store.scaffoldFile("2025/3", "Export.hs")?.source;
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Parse.hs",
				role: "generated",
				source: "module Parse where\nhuman\n",
			});
			const next: ScaffoldProposal = {
				...proposal,
				files: proposal.files.map((file) =>
					file.path === "Parse.hs" ? { ...file, source: "module Later where\nparse = Later\n" } : file,
				),
			};
			expect(acceptScaffold(store, 2025, 3, next).ok).toBe(false);
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toBe(before);
		});
	});

	test("refuses the whole write when a generated file was edited", () => {
		withStore((store) => {
			expect(acceptScaffold(store, 2025, 3, proposal)).toEqual({ ok: true });
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Parse.hs",
				role: "generated",
				source: "module Parse where\nhuman\n",
			});
			const picture = store.picture("2025/3")?.bytes;
			const next = {
				...proposal,
				files: proposal.files.map((file) =>
					file.path === "Parse.hs" ? { ...file, source: "module Parse where\nmodel\n" } : file,
				),
				fixtures: [{ part: 1 as const, name: "other", input: "2\n", expected: "1" }],
				picture: PNG,
			};
			const result = acceptScaffold(store, 2025, 3, next);
			expect(result).toEqual({
				ok: false,
				message: "Parse.hs has been edited, so this scaffold was not written.",
			});
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("human");
			expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example"]);
			expect(store.picture("2025/3")?.bytes.equals(picture ?? Buffer.alloc(0))).toBe(true);
			expect(diffScaffold(store, "2025/3", next).files.find((file) => file.path === "Parse.hs")?.action).toBe(
				"blocked",
			);
		});
	});

	test("accepts the user stubs before the drawing, the tests, and the picture", () => {
		withStore((store) => {
			const stubs = proposalFromModel(
				JSON.stringify({
					files: [
						{ path: "Parse.hs", source: "module Parse where\nparse = Input\n" },
						{ path: "Solve.hs", source: "module Solve where\nanswer _ = 0\n" },
					],
				}),
			);
			expect(stubs.picture).toBeNull();
			expect(stubs.fixtures).toEqual([]);
			expect(acceptScaffold(store, 2025, 3, stubs)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Input");
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("answer _ = 0");
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain('foreign export ccall "parse"');
			expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
			expect(store.scaffoldFixtures("2025/3")).toEqual([]);
			expect(store.picture("2025/3")).toBeNull();

			const tests = proposalFromModel(
				JSON.stringify({ fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }] }),
			);
			expect(acceptScaffold(store, 2025, 3, tests)).toEqual({ ok: true });
			expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example"]);
			expect(store.scaffoldFile("2025/3", "Draw.js")).toBeNull();
			expect(store.picture("2025/3")).toBeNull();

			const drawing = proposalFromModel(
				JSON.stringify({ files: [{ path: "Draw.js", source: "export function mount() {}\n" }] }),
			);
			expect(acceptScaffold(store, 2025, 3, drawing)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Draw.js")?.source).toContain("mount");
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("answer _ = 0");

			const scene = proposalFromModel(JSON.stringify({ picture: PNG }));
			expect(acceptScaffold(store, 2025, 3, scene)).toEqual({ ok: true });
			expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toContain('foreign export ccall "answer"');
		});
	});

	test("an edited drawing refuses that write and leaves the stubs", () => {
		withStore((store) => {
			expect(
				acceptScaffold(store, 2025, 3, {
					files: [
						{ path: "Parse.hs", source: "module Parse where\nparse = Input\n" },
						{ path: "Solve.hs", source: "module Solve where\nanswer _ = 0\n" },
						{ path: "Draw.js", source: "export function mount() {}\n" },
					],
					fixtures: [],
					picture: null,
				}),
			).toEqual({ ok: true });
			store.putScaffoldFile({
				scope: "2025/3",
				path: "Draw.js",
				role: "generated",
				source: "export function mount() { /* human */ }\n",
			});
			const before = store.scaffoldFile("2025/3", "Export.hs")?.source;
			const next = proposalFromModel(
				JSON.stringify({ files: [{ path: "Draw.js", source: "export function mount() { /* model */ }\n" }] }),
			);
			expect(acceptScaffold(store, 2025, 3, next)).toEqual({
				ok: false,
				message: "Draw.js has been edited, so this scaffold was not written.",
			});
			expect(store.scaffoldFile("2025/3", "Draw.js")?.source).toContain("human");
			expect(store.scaffoldFile("2025/3", "Export.hs")?.source).toBe(before);
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("answer _ = 0");
		});
	});

	test("an explicit empty fixture list is a scaffold with nothing else to write", () => {
		expect(proposalFromModel(JSON.stringify({ fixtures: [] }))).toEqual({
			files: [],
			fixtures: [],
			picture: null,
		});
		expect(() => proposalFromModel(JSON.stringify({ files: [] }))).toThrow(/nothing to write/);
		expect(() => proposalFromModel("{}")).toThrow(/nothing to write/);
	});

	test("each stage keeps only the piece it was asked for", () => {
		const raw = JSON.stringify(proposal);
		expect(proposalForStage(raw, "stubs").files.map((file) => file.path)).toEqual(["Parse.hs", "Solve.hs"]);
		expect(proposalForStage(raw, "stubs").picture).toBeNull();
		expect(proposalForStage(raw, "tests")).toEqual({
			files: [],
			fixtures: proposal.fixtures,
			picture: null,
		});
		expect(proposalForStage(JSON.stringify({ fixtures: [] }), "tests").fixtures).toEqual([]);
		expect(proposalForStage(raw, "drawing").files.map((file) => file.path)).toEqual(["Draw.js"]);
		expect(picturePromptFrom(JSON.stringify({ prompt: "  A quiet courtyard.  " }))).toBe("A quiet courtyard.");
		expect(() => proposalForStage(raw, "picture")).toThrow(/returns a prompt/);
		expect(() => proposalForStage(JSON.stringify({ files: [] }), "stubs")).toThrow(/no Parse\.hs/);
		expect(() => proposalForStage(JSON.stringify({ files: [{ path: "Parse.hs", source: "module Parse where\n" }] }), "stubs")).toThrow(
			/no Solve\.hs/,
		);
		expect(() => proposalForStage(JSON.stringify({ files: proposal.files.filter((file) => file.path !== "Draw.js") }), "drawing")).toThrow(
			/no Draw\.js/,
		);
		expect(() => picturePromptFrom(JSON.stringify({ files: proposal.files }))).toThrow(/no picture prompt/);
		expect(() => picturePromptFrom(JSON.stringify({ prompt: "  " }))).toThrow(/no picture prompt/);
	});

	test("the picture stage writes a prompt and then asks for the still", async () => {
		let seen = "";
		const complete: ModelComplete = async ({ system }) => {
			expect(system).toContain('Reply with `{ "prompt": "..." }`.');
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

	test("a retry puts the note and the rejected attempt ahead of the puzzle", () => {
		const puzzle = "part one";
		expect(scaffoldRequestText(puzzle, "  ", null)).toBe(puzzle);
		expect(scaffoldRequestText(puzzle, "", { files: [], fixtures: [] })).toBe(puzzle);
		const asked = scaffoldRequestText(puzzle, " Name the parser. ", {
			files: [{ path: "Parse.hs", source: "module Parse where\n" }],
			fixtures: [{ part: 1, name: "example", input: "1\n", expected: "0" }],
		});
		expect(asked).toContain("The previous attempt was not accepted.");
		expect(asked).toContain("What should change:\nName the parser.");
		expect(asked).toContain("----- Parse.hs\nmodule Parse where");
		expect(asked).toContain("part: 1");
		expect(asked).toContain("name: example");
		expect(asked).toContain("expected: 0");
		expect(asked).not.toContain("call:");
		const withCall = scaffoldRequestText(puzzle, "", {
			files: [],
			fixtures: [{ part: 1, name: "from 11", input: "", expected: "19", call: "rotate 11 (R 8)" }],
		});
		expect(withCall).toContain("call: rotate 11 (R 8)");
		expect(asked.endsWith("The puzzle follows.\n\npart one")).toBe(true);
		expect(asked).not.toContain(PNG);

		expect(scaffoldRetry({ feedback: "  note  " })).toEqual({ feedback: "note", previous: null });
		expect(scaffoldRetry({ feedback: "note", previous: { picture: PNG } })).toEqual({ feedback: "note", previous: null });
		expect(
			scaffoldRetry({
				previous: {
					picture: PNG,
					files: [{ path: "Parse.hs", source: "module Parse where\n" }],
				},
			}).previous?.files.map((file) => file.path),
		).toEqual(["Parse.hs"]);
		expect(() => scaffoldRetry({ feedback: 1 })).toThrow(/Feedback must be text/);
		expect(() => scaffoldRetry({ feedback: "x".repeat(4001) })).toThrow(/too long/);
		expect(() => scaffoldRetry({ previous: { files: [{ path: "Export.hs", source: "module Export where\n" }] } })).toThrow(
			/Export\.hs/,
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

	test("appends a new stub and leaves an existing binding", () => {
		const stored = "module Solve (answer) where\n\nanswer _ = 0\n";
		const proposed = "module Solve where\nanswer _ = 1\n\npasses :: Int -> Int\npasses _ = 0\n";
		const merged = mergedSolve(stored, proposed);
		expect(merged).toContain("answer _ = 0");
		expect(merged).not.toContain("answer _ = 1");
		expect(merged).toContain("module Solve (answer, passes) where");
		expect(merged).toContain("passes :: Int -> Int\npasses _ = 0\n");
		expect(mergedSolve(stored, stored)).toBe(stored);

		withStore((store) => {
			expect(acceptScaffold(store, 2025, 3, proposal)).toEqual({ ok: true });
			const next: ScaffoldProposal = {
				...proposal,
				files: proposal.files.map((file) =>
					file.path === "Solve.hs" ? { ...file, source: "module Solve where\nanswer _ = 9\npasses _ _ = 0\n" } : file,
				),
			};
			const diff = diffScaffold(store, "2025/3", next);
			expect(diff.files.find((file) => file.path === "Solve.hs")).toMatchObject({
				action: "append",
				note: "New stubs are appended. The rest of Solve.hs stays.",
			});
			expect(acceptScaffold(store, 2025, 3, next)).toEqual({ ok: true });
			const source = store.scaffoldFile("2025/3", "Solve.hs")?.source ?? "";
			expect(source).toContain("answer _ = 0");
			expect(source).not.toContain("answer _ = 9");
			expect(source).toContain("passes _ _ = 0");
		});
	});

	test("rejects a model file the app writes itself", () => {
		expect(() =>
			proposalFromModel(
				JSON.stringify({
					...proposal,
					files: [...proposal.files, { path: "Export.hs", source: "module Export where\n" }],
				}),
			),
		).toThrow(/Export\.hs/);
	});
});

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
