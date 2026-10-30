import { readFile } from "node:fs/promises";
import { describe, expect, test } from "vitest";
import { ensureAnswerWasm } from "./answer-wasm";
import { callAnswer } from "../public/haskell.js";

describe("Haskell wasm", () => {
	test("haskell/compile writes a reactor whose answer the WASI shim can call", async () => {
		const bytes = await readFile(ensureAnswerWasm());
		expect(await callAnswer(bytes)).toBe(42);
	});
});
