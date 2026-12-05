import { mkdirSync, readFileSync, watch, writeFileSync, type FSWatcher } from "node:fs";
import { dirname, join } from "node:path";

export type DayFileName = "Solve.hs" | "Parse.hs";

export type DayFileChange = { year: number; day: number; file: DayFileName };

const QUIET_MS = 800;
const quietUntil = new Map<string, number>();

/** `haskell/days/<year>/<day>/<file>` under the workshop root. */
export function sourcePath(root: string, year: number, day: number, file: DayFileName): string {
  return join(root, String(year), String(day), file);
}

export function readSource(path: string): string | null {
  try {
    return readFileSync(path, "utf8");
  } catch {
    return null;
  }
}

/**
 * Write a file the watcher should ignore.
 * A same-byte write does not touch the file.
 */
export function writeDaySource(path: string, source: string): void {
  const current = readSource(path);
  if (current === source) return;
  quietUntil.set(path, Date.now() + QUIET_MS);
  mkdirSync(dirname(path), { recursive: true });
  writeFileSync(path, source);
}

export function isQuietWrite(path: string): boolean {
  return Date.now() < (quietUntil.get(path) ?? 0);
}

export function watchDayFiles(root: string, onChange: (change: DayFileChange) => void): FSWatcher {
  mkdirSync(root, { recursive: true });
  return watch(root, { recursive: true }, (_event, filename) => {
    if (!filename) return;
    const normalized = filename.split(/[/\\]/).join("/");
    const match = /^(\d+)\/(\d+)\/(Solve\.hs|Parse\.hs)$/.exec(normalized);
    if (!match?.[1] || !match[2] || !match[3]) return;
    onChange({ year: Number(match[1]), day: Number(match[2]), file: match[3] as DayFileName });
  });
}
