import { readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { describe, expect, test } from "vitest";
import { compileBench } from "./bench";
import { executeBench, judgeFixture } from "../public/bench.js";
import { highlightHaskell } from "../public/highlight.js";
import { runStdin } from "../public/wasm-run.js";

const parser = `module Parse where

type Input = Int

parse :: String -> Input
parse = read
`;

const stub = `module Solve where

import Parse

answer :: Input -> Int
answer n = n + 1
`;

describe("day bench compile", () => {
	test("wraps a headerless stub and returns the compiler text when GHC fails", () => {
		let driver = "";
		const failed = compileBench("module Parse where\nparse = id\n", "answer = undefined\n", (file) => {
			driver = readFileSync(file, "utf8");
			const dir = dirname(file);
			expect(readFileSync(join(dir, "Parse.hs"), "utf8")).toContain("module Parse");
			expect(readFileSync(join(dir, "Solve.hs"), "utf8")).toContain("import Parse");
			expect(readFileSync(join(dir, "Solve.hs"), "utf8")).toContain("answer = undefined");
			return { status: 1, stdout: "", stderr: "parse error on input" };
		});
		expect(failed).toEqual({ ok: false, output: "parse error on input" });
		expect(driver).toContain("BenchParser.parse");
		expect(driver).toContain("BenchStub.answer");
		expect(driver).not.toContain("BenchStub.part2");
		expect(driver).toContain("instance Render [Char]");
	});

	test("part 2 compiles a driver that calls part2", () => {
		let driver = "";
		compileBench("module Parse where\nparse = id\n", "module Solve where\npart2 _ = 1\n", (file) => {
			driver = readFileSync(file, "utf8");
			return { status: 1, stdout: "", stderr: "stop" };
		}, "part2");
		expect(driver).toContain("BenchStub.part2");
		expect(driver).not.toContain("BenchStub.answer");
	});

	test("does not call the compiler without a parser or a stub", () => {
		const compile = () => {
			throw new Error("compiler should not run");
		};
		expect(compileBench("  ", "answer = 1\n", compile)).toEqual({ ok: false, output: "This day has no parser." });
		expect(compileBench("module Parse where\n", "  \n", compile)).toEqual({ ok: false, output: "The stub is empty." });
	});

	test("returns the wasm from one compile", () => {
		const compiled = compileBench(parser, stub, (file) => {
			writeFileSync(file.replace(/\.hs$/, ".wasm"), Buffer.from("\0asmbench"));
			return { status: 0, stdout: "wrote wasm", stderr: "" };
		});
		expect(compiled.ok).toBe(true);
		if (!compiled.ok) return;
		expect(compiled.wasm.subarray(0, 4).toString("utf8")).toBe("\0asm");
	});

	test("compiles a part with the Podman toolchain and runs the answer", async () => {
		const compiled = compileBench(parser, stub);
		expect(compiled.ok).toBe(true);
		if (!compiled.ok) return;
		const run = await runStdin(compiled.wasm, "41");
		expect(run.stderr).toBe("");
		expect(run.ok).toBe(true);
		expect(run.stdout.trimEnd()).toBe("42");
	}, 180_000);
});

describe("fixture run", () => {
	test("a crashing undefined stub is the open failure", () => {
		expect(judgeFixture("27", { ok: false, stdout: "", stderr: "Prelude.undefined\nCallStack" })).toEqual({
			actual: "undefined",
			ok: false,
			why: "The stub is still undefined.",
		});
	});

	test("a compile error runs no fixtures", async () => {
		let executions = 0;
		const result = await executeBench(
			{ fixtures: [{ name: "small", input: "1", expected: "1" }], official: "9", open: null },
			{
				async compile() {
					return { ok: false, reason: "compile", output: "nope" };
				},
				async execute() {
					executions += 1;
					return { ok: true, stdout: "1", stderr: "" };
				},
			},
		);
		expect(executions).toBe(0);
		expect(result).toMatchObject({ reason: "compile", output: "nope", answer: null });
	});

	test("a fixture failure marks every fixture and skips the official input", async () => {
		const seen: string[] = [];
		const result = await executeBench(
			{
				fixtures: [
					{ name: "small", input: "1", expected: "1" },
					{ name: "edge", input: "9", expected: "27" },
				],
				official: "OFFICIAL",
				open: "small",
			},
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					seen.push(input);
					if (input === "9") return { ok: false, stdout: "", stderr: "Prelude.undefined" };
					return { ok: true, stdout: "1", stderr: "" };
				},
			},
		);
		expect(seen).toEqual(["1", "9"]);
		expect(result.open).toBe("edge");
		expect(result.answer).toBeNull();
		expect(result.fixtures[1]).toMatchObject({ actual: "undefined", why: "The stub is still undefined." });
	});

	test("a full pass runs the cached official input once", async () => {
		const seen: string[] = [];
		const result = await executeBench(
			{ fixtures: [{ name: "small", input: "1", expected: "2" }], official: "40", open: "small" },
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					seen.push(input);
					return { ok: true, stdout: input === "40" ? "42" : "2", stderr: "" };
				},
			},
		);
		expect(seen).toEqual(["1", "40"]);
		expect(result).toMatchObject({ reason: "pass", answer: "42", open: "small" });
	});

	test("an unchecked official input is left for later", async () => {
		const seen: string[] = [];
		const result = await executeBench(
			{ fixtures: [{ name: "small", input: "1", expected: "2" }], official: "40", open: null, runOfficial: false },
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					seen.push(input);
					return { ok: true, stdout: "2", stderr: "" };
				},
			},
		);
		expect(seen).toEqual(["1"]);
		expect(result).toMatchObject({ reason: "ready", answer: null });
	});

	test("a full pass without an official input does not invent an answer", async () => {
		const seen: string[] = [];
		const result = await executeBench(
			{ fixtures: [{ name: "small", input: "1", expected: "2" }], official: null, open: null },
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					seen.push(input);
					return { ok: true, stdout: "2", stderr: "" };
				},
			},
		);
		expect(seen).toEqual(["1"]);
		expect(result).toMatchObject({ reason: "no-input", answer: null });
	});
});

describe("Haskell color", () => {
	test("colors keywords and undefined, and leaves strings and comments alone", () => {
		const colored = highlightHaskell('answer = undefined -- undefined\nwhere\n"undefined"');
		expect(colored).toContain('<span class="hole">undefined</span>');
		expect(colored).toContain('<span class="kw">where</span>');
		expect(colored).toContain('<span class="comment">-- undefined</span>');
		expect(colored).toContain('<span class="string">"undefined"</span>');
		expect(colored).not.toContain('<span class="hole">undefined</span> --');
	});
});
