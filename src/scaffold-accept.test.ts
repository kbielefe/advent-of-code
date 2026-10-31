import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import { acceptScaffold, diffScaffold, proposalFromModel, type ScaffoldProposal } from "./scaffold-accept";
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
			expect(store.scaffoldFixtures("2025/3")).toEqual([
				{ scope: "2025/3", part: 1, name: "example", input: "1\n", expected: "0" },
			]);
			expect(store.picture("2025/3")?.bytes[0]).toBe(0x89);

			const again = {
				...proposal,
				files: [
					{ path: "Parse.hs" as const, source: "module Parse where\nparse = Rows\n" },
					{ path: "Solve.hs" as const, source: "module Solve where\nanswer _ = 1\n" },
					{ path: "Draw.js" as const, source: "export function mount() {}\n" },
				],
			};
			expect(acceptScaffold(store, 2025, 3, again)).toEqual({ ok: true });
			expect(store.scaffoldFile("2025/3", "Parse.hs")?.source).toContain("parse = Rows");
			expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toContain("answer _ = 0");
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
