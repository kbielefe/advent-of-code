import { spawnSync } from "node:child_process";
import { closeSync, existsSync, openSync, statSync, unlinkSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

const source = join(process.cwd(), "haskell/answer/Answer.hs");
const wasm = join(process.cwd(), "haskell/answer/Answer.wasm");

/** Compile Answer.hs with the repo command when the wasm artifact is missing or stale. */
export function ensureAnswerWasm(): string {
	if (fresh()) return wasm;
	const lock = join(tmpdir(), "aoc-answer-wasm.lock");
	const deadline = Date.now() + 120_000;
	let fd: number | null = null;
	while (fd === null) {
		if (fresh()) return wasm;
		try {
			fd = openSync(lock, "wx");
		} catch (error) {
			const code = error instanceof Error && "code" in error ? error.code : undefined;
			if (code !== "EEXIST") throw error;
			if (Date.now() > deadline) throw new Error("timed out waiting to compile Answer.wasm");
			spawnSync("sleep", ["0.2"]);
		}
	}
	try {
		if (!fresh()) {
			const result = spawnSync(join(process.cwd(), "haskell/compile"), [source], { encoding: "utf8" });
			if (result.status !== 0) {
				throw new Error(result.stderr || result.stdout || "haskell/compile failed");
			}
		}
	} finally {
		closeSync(fd);
		unlinkSync(lock);
	}
	return wasm;
}

function fresh(): boolean {
	if (!existsSync(wasm)) return false;
	return statSync(wasm).mtimeMs >= statSync(source).mtimeMs;
}
