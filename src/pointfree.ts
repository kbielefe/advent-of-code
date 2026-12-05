import { readFileSync } from "node:fs";
import { spawnSync } from "node:child_process";
import { join } from "node:path";

const MAX_QUERY = 4_000;

export type PointfreeResult = { ok: true; result: string } | { ok: false; message: string };

/** One line for the pointfree CLI. Blank and oversized input are refused. */
export function pointfreeQuery(source: string): { ok: true; query: string } | { ok: false; message: string } {
  const query = source.replace(/\s+/g, " ").trim();
  if (query === "") return { ok: false, message: "An expression is required." };
  if (Buffer.byteLength(query) > MAX_QUERY) return { ok: false, message: "That expression is too long." };
  return { ok: true, query };
}

/** Run the native pointfree binary in the pinned GHC image. */
export function runPointfree(source: string): PointfreeResult {
  const prepared = pointfreeQuery(source);
  if (!prepared.ok) return prepared;
  const revision = readFileSync(join(process.cwd(), "haskell/toolchain/REVISION"), "utf8").split("\n")[0]?.trim() ?? "";
  if (!/^[0-9a-f]{40}$/.test(revision)) return { ok: false, message: "The toolchain revision is missing." };
  const result = spawnSync(
    "podman",
    ["run", "--rm", "--network=none", "-i", `localhost/aoc-ghc-wasm:${revision}`, "/usr/local/bin/pointfree", "--stdin"],
    { input: `${prepared.query}\n`, encoding: "utf8", timeout: 20_000 },
  );
  if (result.error && "code" in result.error && result.error.code === "ETIMEDOUT") {
    return { ok: false, message: "Pointfree took too long." };
  }
  const stdout = (result.stdout ?? "").trim();
  const stderr = (result.stderr ?? "").trim();
  if (result.status === 0 && stdout !== "") return { ok: true, result: stdout };
  if (/not found|no such file|executable file not found/i.test(`${stderr}\n${stdout}`)) {
    return { ok: false, message: "Pointfree is not in the image. Rebuild it with haskell/toolchain/build.sh." };
  }
  const message = stderr || stdout || "Pointfree could not read that expression.";
  return { ok: false, message: message.length > 500 ? `${message.slice(0, 500)}…` : message };
}
