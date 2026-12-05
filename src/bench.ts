import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";

const MODULE_NAME = /^[A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*$/;

export type BenchFile = { path: string; source: string };

export type PreparedBench =
  | { ok: true; entry: string; files: BenchFile[] }
  | { ok: false; output: string };

export type CompileOutcome = { ok: true; wasm: Buffer } | { ok: false; output: string };

export type BenchBinding = "part1" | "part2" | "answer";

export type CommandResult = { status: number | null; stdout: string; stderr: string };

/** Turn the stored parser and one stub into files haskell/compile can mount together. */
export function prepareBench(
  parser: string,
  stub: string,
  binding: BenchBinding = "part1",
  calls: string[] = [],
): PreparedBench {
  if (!isBenchBinding(binding)) return { ok: false, output: "The bench binding is part1, part2, or answer." };
  if (parser.trim() === "") return { ok: false, output: "This day has no parser." };
  if (stub.trim() === "") return { ok: false, output: "The stub is empty." };

  const parserModule = ensureModule(parser, "Parse");
  if (!parserModule.ok) return parserModule;
  const stubModule = ensureModule(stub, "Solve", parserModule.name);
  if (!stubModule.ok) return stubModule;
  if (parserModule.name === "Main" || stubModule.name === "Main") {
    return { ok: false, output: "The parser and the stub cannot be module Main." };
  }
  if (parserModule.name === stubModule.name) {
    return { ok: false, output: "The parser and the stub must be different modules." };
  }

  return {
    ok: true,
    entry: "Main.hs",
    files: [
      { path: modulePath(parserModule.name), source: parserModule.source },
      { path: modulePath(stubModule.name), source: stubModule.source },
      {
        path: "Main.hs",
        source:
          calls.length > 0
            ? switchedDriver(parserModule.name, stubModule.name, binding, calls)
            : driverSource(parserModule.name, stubModule.name, binding),
      },
    ],
  };
}

/**
 * Compile one part. No foreign export, so haskell/compile links a WASI command.
 * The browser runs that command once per input.
 */
export function compileBench(
  parser: string,
  stub: string,
  compile?: (file: string) => CommandResult,
  binding: BenchBinding = "part1",
  calls: string[] = [],
): CompileOutcome {
  const run = compile ?? podmanCompile;
  const prepared = prepareBench(parser, stub, binding, calls);
  if (!prepared.ok) return prepared;

  const dir = mkdtempSync(join(tmpdir(), "aoc-bench-"));
  try {
    for (const file of prepared.files) {
      const path = join(dir, file.path);
      mkdirSync(dirname(path), { recursive: true });
      writeFileSync(path, file.source);
    }
    const entry = join(dir, prepared.entry);
    const result = run(entry);
    const output = clip(`${result.stderr}${result.stderr && result.stdout ? "\n" : ""}${result.stdout}`.trim());
    if (result.status !== 0) return { ok: false, output: output || "The compile failed." };
    try {
      const wasm = readFileSync(entry.replace(/\.hs$/, ".wasm"));
      if (wasm.length === 0) return { ok: false, output: "The compiler wrote an empty wasm file." };
      return { ok: true, wasm };
    } catch {
      return { ok: false, output: output || "The compiler did not write a wasm file." };
    }
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

export function driverSource(parserModule: string, stubModule: string, binding: BenchBinding = "part1"): string {
  if (!isBenchBinding(binding)) throw new Error("The bench binding is part1, part2, or answer.");
  return `{-# LANGUAGE FlexibleInstances #-}
module Main where

import qualified ${parserModule} as BenchParser
import qualified ${stubModule} as BenchStub

class Render a where
  render :: a -> String

instance Render Int where
  render = show

instance Render Integer where
  render = show

instance Render Bool where
  render = show

-- A String answer is copied as itself. show would add quotes.
instance Render [Char] where
  render = id

main :: IO ()
main = do
  source <- getContents
  putStr (render (BenchStub.${binding} (BenchParser.parse source)))
`;
}

/**
 * One wasm for the part and for helper calls.
 * Stdin is `part` plus the input, or the call's index alone.
 * A helper result is `show`.
 */
export function switchedDriver(
  parserModule: string,
  stubModule: string,
  binding: BenchBinding = "part1",
  calls: string[] = [],
): string {
  if (!isBenchBinding(binding)) throw new Error("The bench binding is part1, part2, or answer.");
  const arms = calls
    .map((call, index) => `    "${index}" -> putStr (show (${qualifyCall(call)}))`)
    .join("\n");
  return `{-# LANGUAGE FlexibleInstances #-}
module Main where

import qualified ${parserModule} as BenchParser
import qualified ${stubModule} as BenchStub

class Render a where
  render :: a -> String

instance Render Int where
  render = show

instance Render Integer where
  render = show

instance Render Bool where
  render = show

-- A String answer is copied as itself. show would add quotes.
instance Render [Char] where
  render = id

main :: IO ()
main = do
  which <- getLine
  case which of
    "part" -> do
      source <- getContents
      putStr (render (BenchStub.${binding} (BenchParser.parse source)))
${arms}
    other -> fail ("unknown case " <> other)
`;
}

function qualifyCall(call: string): string {
  return call.replace(/^([a-z_][A-Za-z0-9_']*)/, "BenchStub.$1");
}

function isBenchBinding(binding: string): binding is BenchBinding {
  return binding === "part1" || binding === "part2" || binding === "answer";
}

function ensureModule(
  source: string,
  fallback: string,
  importName?: string,
): { ok: true; name: string; source: string } | { ok: false; output: string } {
  const header = source.match(/^\s*module\s+(\S+)/m);
  const declared = moduleName(source);
  if (header && !declared) return { ok: false, output: `The module name is not usable: ${header[1]}` };
  if (declared) return { ok: true, name: declared, source: source.endsWith("\n") ? source : `${source}\n` };
  const imported = importName ? `import ${importName}\n` : "";
  const body = source.endsWith("\n") ? source : `${source}\n`;
  return { ok: true, name: fallback, source: `module ${fallback} where\n${imported}${body}` };
}

function moduleName(source: string): string | null {
  const match = source.match(/^\s*module\s+([A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*)\b/m);
  const name = match?.[1];
  if (!name || !MODULE_NAME.test(name)) return null;
  return name;
}

function modulePath(name: string): string {
  return `${name.replaceAll(".", "/")}.hs`;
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
