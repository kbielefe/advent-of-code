import { existsSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { describe, expect, test } from "vitest";
import { ConsoleStdout, File, OpenFile, WASI } from "@bjorn3/browser_wasi_shim";
import { stagePrompt } from "./scaffold-accept";
import { installSample, sampleScope } from "./sample-day";
import { compileScaffold } from "./scaffold-compile";
import { databaseFileName, openStore, type Store } from "./store";

const prompt = readFileSync(new URL("./scaffold-prompt.md", import.meta.url), "utf8");

describe("scaffold prompt", () => {
	test("forbids a solution, an invented answer, and puzzle prose in committed files", () => {
		expect(prompt).toContain("Do not implement the algorithm");
		expect(prompt).toContain("Do not invent the official answer");
		expect(prompt).toContain("Do not quote puzzle prose into committed files");
	});

	test("tells the model to draw the puzzle's object, and to use the shared grid only for a field of cells", () => {
		expect(prompt).toContain('import { mountGrid } from "/grid.js"');
		expect(prompt).toContain("only when that object is a rectangular field of cells");
		expect(prompt).toContain("A list of moves written on lines is not a field of cells");
		expect(prompt).toContain("Draw that object yourself, as SVG");
		expect(prompt).toContain("Do not draw the input lines as rows of a grid");
		expect(prompt).toContain("sample.examples");
		expect(prompt).toContain("sample.official");
		expect(prompt).toContain("Ignore them");
		expect(prompt).toContain("Do not copy an example, the official input, or an expected number");
		expect(prompt).toContain("Official input");
		expect(prompt).toContain("prefers-reduced-motion");
		expect(prompt).not.toContain("When the day is a grid");
		expect(prompt).not.toContain("dummy data the workshop supplies");
	});

	test("each stage asks only for its piece", () => {
		const stubs = stagePrompt("stubs");
		expect(stubs).toContain("Stage: stubs");
		expect(stubs).toContain("Write `Parse.hs` and `Solve.hs` only.");
		expect(stubs).toContain("Do not implement the algorithm");
		expect(stubs).toContain("Do not invent the official answer");
		expect(stubs).toContain("Do not quote puzzle prose into committed files");
		expect(stubs).not.toContain("Stage: tests");
		expect(stubs).not.toContain("Stage: drawing");
		expect(stubs).not.toContain("Stage: picture");

		const tests = stagePrompt("tests");
		expect(tests).toContain("Stage: tests");
		expect(tests).toContain("An empty array is allowed when the puzzle states no example and no intermediate result.");
		expect(tests).toContain("same `fixtures` array");
		expect(tests).toContain("Add a boundary the stated rule determines");
		expect(tests).toContain('"call"');
		expect(stubs).toContain("one stub for each intermediate step");
		expect(stubs).toContain("returns that count");
		expect(stubs).toContain("keeps every binding already there");
		expect(tests).not.toContain("Stage: stubs");

		const drawing = stagePrompt("drawing");
		expect(drawing).toContain("Stage: drawing");
		expect(drawing).toContain('import { mountGrid } from "/grid.js"');
		expect(drawing).toContain("function mount(root, { sample })");
		expect(drawing).toContain("sample.examples");
		expect(drawing).toContain("sample.official");
		expect(drawing).toContain("Do not embed an input in the file.");
		expect(drawing).toContain("Do not call the solver.");
		expect(drawing).toContain("applying the stated rules so the picture can move");
		expect(drawing).toContain("Write `Draw.js` only.");
		expect(drawing).not.toContain("Stage: picture");
		expect(drawing).not.toContain("made-up frames and integers");

		const picture = stagePrompt("picture");
		expect(picture).toContain("Stage: picture");
		expect(picture).toContain("Do not write files.");
		expect(picture).not.toContain("Do not draw puzzle prose.");
		expect(picture).toContain("short text and the numbers written on them");
		expect(picture).toContain("is not blank.");
		expect(picture).toContain("The picture prompt may quote a short label, a number, or a few lines written on an object.");
		expect(picture).toContain("Do not paste a paragraph of the story as a caption.");
		expect(picture).toContain("Do not quote puzzle prose into committed files");
		expect(picture).toContain("Do not return image bytes.");
		expect(picture).toContain('Reply with `{ "prompt": "..." }`.');
		expect(picture).toContain("The frame is square.");
		expect(picture).toContain("Open with the subject");
		expect(picture).toContain("quote that short text or those numbers in the prompt");
		expect(picture).not.toContain("Stage: drawing");
		expect(picture).not.toContain("base64");
	});
});

describe("sample day", () => {
	test("stores generated modules apart from the human's module, and fixtures apart from those files", () => {
		withStore((store) => {
			installSample(store);
			const files = store.scaffoldFiles(sampleScope);
			expect(files.map((file) => [file.path, file.role])).toEqual([
				["Draw.js", "generated"],
				["Export.hs", "generated"],
				["Parse.hs", "generated"],
				["Solve.hs", "human"],
			]);
			expect(files.find((file) => file.path === "Parse.hs")?.source).toContain("parse :: String -> Input");
			expect(files.find((file) => file.path === "Solve.hs")?.source).toContain("answer :: Input -> Int");
			expect(files.find((file) => file.path === "Solve.hs")?.source).toContain("step :: Input -> Input");
			const exports = files.find((file) => file.path === "Export.hs")?.source ?? "";
			expect(exports).toContain('foreign export ccall "parse_rows"');
			expect(exports).toContain('foreign export ccall "answer"');
			expect(exports).toContain('foreign export ccall "part2"');
			expect(exports).toContain('foreign export ccall "step_rows"');

			const fixtures = store.scaffoldFixtures(sampleScope);
			expect(fixtures.map((fixture) => fixture.part)).toEqual([1, 2]);
			for (const fixture of fixtures) {
				expect(fixture.input.length).toBeGreaterThan(0);
				for (const file of files) {
					expect(file.source, file.path).not.toContain(fixture.input);
					expect(file.source, file.path).not.toContain(fixture.name);
				}
			}

			expect(() => store.putGeneratedScaffoldFile(sampleScope, "Solve.hs", "module Solve where\n")).toThrow(
				/human's file/,
			);
			expect(store.scaffoldFile(sampleScope, "Solve.hs")?.source).toContain("answer _ = 0");
			store.putGeneratedScaffoldFile(
				sampleScope,
				"Parse.hs",
				"module Parse where\nparse :: String -> Input\nparse = Input\n",
			);
			expect(store.scaffoldFile(sampleScope, "Parse.hs")?.source).toContain("parse = Input");
		});
	});

	test("mounts the stored files for the compiler and removes them afterwards", () => {
		withStore((store) => {
			installSample(store);
			let mounted = "";
			const compiled = compileScaffold(store.scaffoldFiles(sampleScope), (file) => {
				mounted = dirname(file);
				expect(mounted.startsWith(tmpdir())).toBe(true);
				for (const stored of store.scaffoldFiles(sampleScope)) {
					expect(readFileSync(join(mounted, stored.path), "utf8")).toBe(stored.source);
				}
				writeFileSync(join(mounted, "Export.wasm"), Buffer.from([0x00, 0x61, 0x73, 0x6d]));
				return { status: 0, stdout: "wrote wasm", stderr: "" };
			});
			expect(compiled.ok).toBe(true);
			if (!compiled.ok) return;
			expect(compiled.wasm.subarray(0, 4).toString("utf8")).toBe("\0asm");
			expect(existsSync(mounted)).toBe(false);
		});
	});

	test("compiles the stored sample through the Podman toolchain and exports the stubs", async () => {
		const dir = mkdtempSync(join(tmpdir(), "aoc-scaffold-db-"));
		const store = openStore(join(dir, databaseFileName));
		try {
			installSample(store);
			const compiled = compileScaffold(store.scaffoldFiles(sampleScope));
			expect(compiled.ok).toBe(true);
			if (!compiled.ok) return;
			expect(await callSample(compiled.wasm)).toEqual({
				parse_rows: 2,
				answer: 0,
				part2: 0,
				step_rows: 2,
			});
		} finally {
			store.close();
			rmSync(dir, { recursive: true, force: true });
		}
	}, 180_000);
});

type WasmApi = {
	instantiate(
		bytes: Buffer,
		imports: Record<string, Record<string, unknown>>,
	): Promise<{ instance: { exports: Record<string, unknown> } }>;
};

async function callSample(bytes: Buffer): Promise<{
	parse_rows: number;
	answer: number;
	part2: number;
	step_rows: number;
}> {
	const wasi = new WASI(
		[],
		[],
		[new OpenFile(new File([])), ConsoleStdout.lineBuffered(() => {}), ConsoleStdout.lineBuffered(() => {})],
		{ debug: false },
	);
	const wasm = (globalThis as unknown as { WebAssembly: WasmApi }).WebAssembly;
	const { instance } = await wasm.instantiate(bytes, {
		wasi_snapshot_preview1: wasi.wasiImport as unknown as Record<string, Record<string, unknown>>,
	});
	wasi.initialize(instance as unknown as Parameters<WASI["initialize"]>[0]);
	const exported = instance.exports as {
		hs_init: (argc: number, argv: number) => void;
		parse_rows: () => number;
		answer: () => number;
		part2: () => number;
		step_rows: () => number;
	};
	exported.hs_init(0, 0);
	return {
		parse_rows: exported.parse_rows(),
		answer: exported.answer(),
		part2: exported.part2(),
		step_rows: exported.step_rows(),
	};
}

function withStore(run: (store: Store) => void): void {
	const dir = mkdtempSync(join(tmpdir(), "aoc-scaffold-db-"));
	const store = openStore(join(dir, databaseFileName));
	try {
		run(store);
	} finally {
		store.close();
		rmSync(dir, { recursive: true, force: true });
	}
}
