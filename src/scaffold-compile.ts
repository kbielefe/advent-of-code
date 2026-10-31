import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join, relative, resolve } from "node:path";
import type { ScaffoldFile } from "./store";

export type CompileOutcome = { ok: true; wasm: Buffer } | { ok: false; output: string };

type CommandResult = { status: number | null; stdout: string; stderr: string };

/**
 * Write the stored files to a temporary directory, compile Export.hs, and remove the directory.
 * haskell/compile mounts that directory into the container and writes the wasm beside the source.
 */
export function compileScaffold(
	files: readonly ScaffoldFile[],
	compile: (file: string) => CommandResult = podmanCompile,
): CompileOutcome {
	if (files.length === 0) return { ok: false, output: "This day has no scaffold files." };
	const entry = files.find((file) => file.path === "Export.hs");
	if (!entry) return { ok: false, output: "The scaffold has no Export.hs." };

	const dir = mkdtempSync(join(tmpdir(), "aoc-scaffold-"));
	try {
		for (const file of files) {
			const path = mountedPath(dir, file.path);
			mkdirSync(dirname(path), { recursive: true });
			writeFileSync(path, file.source);
		}
		const result = compile(join(dir, entry.path));
		const output = clip(`${result.stderr}${result.stderr && result.stdout ? "\n" : ""}${result.stdout}`.trim());
		if (result.status !== 0) return { ok: false, output: output || "The compile failed." };
		try {
			const wasm = readFileSync(join(dir, "Export.wasm"));
			if (wasm.length === 0) return { ok: false, output: "The compiler wrote an empty wasm file." };
			return { ok: true, wasm };
		} catch {
			return { ok: false, output: output || "The compiler did not write a wasm file." };
		}
	} finally {
		rmSync(dir, { recursive: true, force: true });
	}
}

function mountedPath(dir: string, path: string): string {
	const full = resolve(dir, path);
	const fromRoot = relative(dir, full);
	if (fromRoot === "" || fromRoot.startsWith("..") || fromRoot.includes("..")) {
		throw new Error(`Scaffold path escapes the mount: ${path}`);
	}
	return full;
}

function podmanCompile(file: string): CommandResult {
	const result = spawnSync(join(process.cwd(), "haskell/compile"), [file], {
		encoding: "utf8",
		timeout: 180_000,
	});
	const stderr = `${result.stderr ?? ""}${result.error ? `\n${result.error.message}` : ""}`.trim();
	return { status: result.status, stdout: result.stdout ?? "", stderr };
}

function clip(text: string): string {
	if (text.length <= 20_000) return text;
	return `${text.slice(0, 20_000)}\n…`;
}
