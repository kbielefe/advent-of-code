import { readFileSync, writeFileSync } from "node:fs";
import { dirname, join } from "node:path";
import { describe, expect, test } from "vitest";
import { compileBench } from "./bench";
import { executeBench, fixtureStdin, judgeFixture } from "../public/bench.js";
import { highlightHaskell } from "../public/highlight.js";
import { runStdin } from "../public/wasm-run.js";

const parser = `module Parse where

type Input = Int

parse :: String -> Input
parse = read
`;

const stub = `module Solve where

import Parse

part1 :: Input -> Int
part1 n = n + 1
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
		expect(driver).toContain("putStr (render (BenchStub.part1 (BenchParser.parse source)))");
		expect(driver).not.toContain("BenchStub.part2");
		expect(driver).not.toContain("benchPick");
		expect(driver).not.toContain("benchRun");
		expect(driver).toContain("instance Render [Char]");
	});

	test("part 2 compiles a driver that calls part2", () => {
		let driver = "";
		compileBench("module Parse where\nparse = id\n", "module Solve where\npart2 _ = 1\n", (file) => {
			driver = readFileSync(file, "utf8");
			return { status: 1, stdout: "", stderr: "stop" };
		}, "part2");
		expect(driver).toContain("putStr (render (BenchStub.part2 (BenchParser.parse source)))");
		expect(driver).not.toContain("BenchStub.part1");
		expect(driver).not.toContain("benchPick");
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
		expect(result).toMatchObject({
			reason: "compile",
			output: "nope",
			answer: null,
			scratch: null,
			stdout: "",
			stderr: "nope",
		});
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
		expect(fixtureStdin({ name: "from 11", input: "", call: "rotate 11 (R 8)" })).toBe("\0call:from 11");
		expect(fixtureStdin({ name: "small", input: "1" })).toBe("1");
		expect(result.open).toBe("edge");
		expect(result.answer).toBeNull();
		expect(result.fixtures[1]).toMatchObject({ actual: "undefined", why: "The stub is still undefined." });
		expect(result.stdout).toBe("# small\n1");
		expect(result.stderr).toBe("# edge\nPrelude.undefined");
	});

	test("a call fixture is skipped and does not block the official input", async () => {
		const seen: string[] = [];
		const result = await executeBench(
			{
				fixtures: [
					{ name: "from 11", input: "NO", expected: "19", call: "rotate 11 (R 8)" },
					{ name: "small", input: "1\n", expected: "0" },
					{ name: "empty call", input: "2", expected: "0", call: "" },
				],
				official: "40",
				open: "from 11",
			},
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					seen.push(input);
					return { ok: true, stdout: input === "40" ? "42" : "0", stderr: input === "1\n" ? "note" : "" };
				},
			},
		);
		expect(seen).toEqual(["1\n", "2", "40"]);
		expect(result.fixtures.map((fixture: { name: string }) => fixture.name)).toEqual(["small", "empty call"]);
		expect(result.open).toBe("small");
		expect(result).toMatchObject({ reason: "pass", answer: "42" });
		expect(result.stdout).toBe("# small\n0\n\n# empty call\n0\n\n# Official input\n42");
		expect(result.stderr).toBe("# small\nnote");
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
		expect(result).toMatchObject({ reason: "pass", answer: "42", open: "small", stdout: "# small\n2\n\n# Official input\n42", stderr: "" });
	});

	test("the recorded time is only the official input", async () => {
		const result = await executeBench(
			{ fixtures: [{ name: "small", input: "1", expected: "2" }], official: "40", open: null },
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					return { ok: true, stdout: input === "40" ? "42" : "2", stderr: "", ms: input === "40" ? 1200 : 4 };
				},
			},
		);
		expect(result.officialMs).toBe(1200);

		const failed = await executeBench(
			{ fixtures: [{ name: "small", input: "1", expected: "2" }], official: "40", open: null },
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					if (input === "40") return { ok: false, stdout: "", stderr: "trapped", ms: 12 };
					return { ok: true, stdout: "2", stderr: "", ms: 4 };
				},
			},
		);
		expect(failed).toMatchObject({ reason: "official", answer: null, officialMs: 12 });

		const skipped = await executeBench(
			{ fixtures: [{ name: "small", input: "1", expected: "9" }], official: "40", open: null },
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute() {
					return { ok: false, stdout: "", stderr: "no", ms: 3 };
				},
			},
		);
		expect(skipped.reason).toBe("fixtures");
		expect(skipped.officialMs).toBeUndefined();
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
		expect(result).toMatchObject({ reason: "no-input", answer: null, scratch: null });
	});

	test("a selected scratch runs after a passing official", async () => {
		const seen: string[] = [];
		const result = await executeBench(
			{
				fixtures: [{ name: "small", input: "1", expected: "2" }],
				official: "40",
				open: "small",
				scratch: { name: "tiny", body: "7\n" },
			},
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					seen.push(input);
					if (input === "40") return { ok: true, stdout: "42\n", stderr: "" };
					if (input === "7\n") return { ok: true, stdout: "8\n", stderr: "" };
					return { ok: true, stdout: "2", stderr: "" };
				},
			},
		);
		expect(seen).toEqual(["1", "40", "7\n"]);
		expect(result).toMatchObject({
			reason: "pass",
			answer: "42",
			scratch: { name: "tiny", answer: "8", error: "" },
			stdout: "# small\n2\n\n# Official input\n42\n\n\n# tiny\n8\n",
			stderr: "",
		});
	});

	test("a scratch still runs when the official input is skipped", async () => {
		const seen: string[] = [];
		const result = await executeBench(
			{
				fixtures: [{ name: "small", input: "1", expected: "2" }],
				official: "40",
				open: null,
				runOfficial: false,
				scratch: { name: "tiny", body: "7" },
			},
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					seen.push(input);
					return { ok: true, stdout: input === "7" ? "9\n" : "2", stderr: "" };
				},
			},
		);
		expect(seen).toEqual(["1", "7"]);
		expect(result).toMatchObject({
			reason: "ready",
			answer: null,
			scratch: { name: "tiny", answer: "9", error: "" },
			stdout: "# small\n2\n\n# tiny\n9\n",
			stderr: "",
		});
	});

	test("a failing fixture does not run the scratch", async () => {
		const seen: string[] = [];
		const result = await executeBench(
			{
				fixtures: [{ name: "edge", input: "9", expected: "27" }],
				official: "OFFICIAL",
				open: null,
				scratch: { name: "tiny", body: "7" },
			},
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					seen.push(input);
					return { ok: false, stdout: "", stderr: "Prelude.undefined" };
				},
			},
		);
		expect(seen).toEqual(["9"]);
		expect(result.scratch).toBeNull();
		expect(result).toMatchObject({ reason: "fixtures", answer: null });
	});

	test("an absent scratch does not execute an extra time", async () => {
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
		expect(result.scratch).toBeNull();
		expect(result).toMatchObject({ reason: "pass", answer: "42" });
	});

	test("a scratch failure leaves the official answer", async () => {
		const result = await executeBench(
			{
				fixtures: [{ name: "small", input: "1", expected: "2" }],
				official: "40",
				open: null,
				scratch: { name: "tiny", body: "7" },
			},
			{
				async compile() {
					return { ok: true, wasm: "mod" };
				},
				async execute(_wasm: string, input: string) {
					if (input === "7") return { ok: false, stdout: "", stderr: "boom" };
					return { ok: true, stdout: input === "40" ? "42" : "2", stderr: "" };
				},
			},
		);
		expect(result).toMatchObject({
			reason: "pass",
			answer: "42",
			scratch: { name: "tiny", answer: null, error: "boom" },
			stdout: "# small\n2\n\n# Official input\n42",
			stderr: "# tiny\nboom",
		});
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
