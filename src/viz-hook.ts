import { existsSync } from "node:fs";
import { join, normalize, sep } from "node:path";
import { fileURLToPath } from "node:url";

/** Hand-written modules live here. The scaffold does not create them. */
export const defaultVizDir = fileURLToPath(new URL("../viz/", import.meta.url));

/** `2026/2.js` inside the viz directory. */
export function vizModuleName(year: number, day: number): string | null {
  if (!Number.isInteger(year) || !Number.isInteger(day) || year < 0 || day < 1 || day > 25) return null;
  return `${year}/${day}.js`;
}

/**
 * URL the workshop serves when `viz/<year>/<day>.js` exists.
 * Missing files, and paths that leave the viz directory, are null.
 */
export function visualizationUrl(year: number, day: number, vizDir = defaultVizDir): string | null {
  const name = vizModuleName(year, day);
  if (!name) return null;
  const root = normalize(vizDir);
  const file = normalize(join(vizDir, name));
  const prefix = root.endsWith(sep) ? root : root + sep;
  if (file !== root && !file.startsWith(prefix)) return null;
  if (!existsSync(file)) return null;
  return `/viz/${name}`;
}

/** Path of that module inside the published site, or null when the file is absent. */
export function publishedVizPath(year: number, day: number, vizDir = defaultVizDir): string | null {
  if (!visualizationUrl(year, day, vizDir)) return null;
  return `${year}/${day}/viz.js`;
}
