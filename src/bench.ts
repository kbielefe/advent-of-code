import { spawnSync } from "node:child_process";
import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { dirname, join } from "node:path";
import { isFixtureExpression } from "./scaffold-accept";

const MODULE_NAME = /^[A-Z][A-Za-z0-9_']*(?:\.[A-Z][A-Za-z0-9_']*)*$/;

export type BenchFile = { path: string; source: string };

export type PreparedBench =
  | { ok: true; entry: string; files: BenchFile[] }
  | { ok: false; output: string };

export type CompileOutcome = { ok: true; wasm: Buffer } | { ok: false; output: string };

export type BenchBinding = "answer" | "part2";

/** One intermediate fixture. The driver evaluates `call` when stdin names it. */
export type BenchCall = { name: string; call: string };

type CommandResult = { status: number | null; stdout: string; stderr: string };

/** Turn the stored parser and one stub into files haskell/compile can mount together. */
export function prepareBench(
  parser: string,
  stub: string,
  binding: BenchBinding = "answer",
  calls: BenchCall[] = [],
): PreparedBench {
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
  if (calls.some((item) => !isFixtureExpression(item.call))) {
    return { ok: false, output: "A fixture call must be one expression." };
  }

  return {
    ok: true,
    entry: "Main.hs",
    files: [
      { path: modulePath(parserModule.name), source: parserModule.source },
      { path: modulePath(stubModule.name), source: stubModule.source },
      { path: "Main.hs", source: driverSource(parserModule.name, stubModule.name, binding, calls) },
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
  binding: BenchBinding = "answer",
  calls: BenchCall[] = [],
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

export function driverSource(
  parserModule: string,
  stubModule: string,
  binding: BenchBinding = "answer",
  calls: BenchCall[] = [],
): string {
  const open = calls.length === 0 ? "" : `import ${parserModule}\nimport ${stubModule}\n`;
  const body =
    calls.length === 0
      ? `putStr (render (BenchStub.${binding} (BenchParser.parse source)))`
      : "putStr (benchRun source)";
  const pick = calls.length === 0 ? "" : `\n${callDriver(binding, calls)}`;
  return `{-# LANGUAGE FlexibleInstances #-}
module Main where

import qualified ${parserModule} as BenchParser
import qualified ${stubModule} as BenchStub
${open}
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
  ${body}
${pick}`;
}

/** Dispatch for a call fixture. Stdin is a NUL, then "call:", then the fixture name. */
function callDriver(binding: BenchBinding, calls: BenchCall[]): string {
  const equations = calls
    .map((item) => `benchPick ${haskellString(item.name)} = render ((${item.call}))`)
    .join("\n");
  return `-- A call fixture starts with a NUL, then "call:", then its name. Anything else is the puzzle text.
benchRun :: String -> String
benchRun ('\\NUL':'c':'a':'l':'l':':':rest) = benchPick (takeWhile (/= '\\n') rest)
benchRun source = render (BenchStub.${binding} (BenchParser.parse source))

benchPick :: String -> String
${equations}
benchPick other = other
`;
}

function haskellString(value: string): string {
  let out = '"';
  for (const char of value) {
    if (char === "\\") out += "\\\\";
    else if (char === '"') out += '\\"';
    else out += char;
  }
  return `${out}"`;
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
