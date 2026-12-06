import { mkdirSync, readdirSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { dirname, join, resolve } from "node:path";
import { fileURLToPath } from "node:url";
import { compileBench, type BenchBinding, type CompileOutcome } from "./bench";
import { partArticle } from "./puzzle-html";
import { openStore, type Picture, type Store } from "./store";
import { defaultVizDir, publishedVizPath, vizModuleName } from "./viz-hook";

/** A pasted or chosen input longer than this is refused on the page. */
export const INPUT_LIMIT = 1_000_000;

const PRIVATE_LINE = 40;

export type PublishedPart = { part: 1 | 2; binding: BenchBinding };

export type PublishedDay = {
  year: number;
  day: number;
  title: string;
  parts: PublishedPart[];
  parser: string;
  solve: string;
  picture: Picture | null;
};

export type CatalogDay = {
  year: number;
  day: number;
  title: string;
  parts: (1 | 2)[];
  picture: string | null;
  /** Published path of a hand-written visualization, or null when that day has none. */
  viz: string | null;
};

export type Catalog = { days: CatalogDay[] };

type CompilePart = (parser: string, solve: string, binding: BenchBinding) => CompileOutcome;

type BuiltFile = { path: string; bytes: Buffer; text: string | null };

/**
 * Days that have a parser, a solver, and at least one of part 1 or part 2.
 * Part 1 calls `part1`, or `answer` when that older binding is the only one.
 * `sample` is not a calendar day.
 */
export function publishableDays(store: Store): PublishedDay[] {
  const days: PublishedDay[] = [];
  for (const scope of store.scaffoldScopes()) {
    const when = calendarScope(scope);
    if (!when) continue;
    const solve = store.scaffoldFile(scope, "Solve.hs")?.source;
    const parser = store.scaffoldFile(scope, "Parse.hs")?.source;
    if (!solve || !parser) continue;
    const parts = runnableParts(solve);
    if (parts.length === 0) continue;
    const page = store.page(when.year, when.day, 1);
    const article = page ? partArticle(page.text, 1) : null;
    days.push({
      ...when,
      title: puzzleTitle(article ?? page?.text ?? null),
      parts,
      parser,
      solve,
      picture: store.picture(scope),
    });
  }
  days.sort((left, right) => left.year - right.year || left.day - right.day);
  return days;
}

/** The name after "Day N:" in the part 1 article. Part 2's heading is not a day name. */
export function puzzleTitle(html: string | null | undefined): string {
  if (typeof html !== "string") return "";
  const match = /<h2\b[^>]*>([\s\S]*?)<\/h2>/i.exec(html);
  if (!match?.[1]) return "";
  const text = decodeTitle(match[1].replace(/<[^>]+>/g, " ")).replace(/\s+/g, " ").trim();
  const named = /Day\s+\d+\s*:\s*(.+)$/i.exec(text.replace(/^---\s*/, "").replace(/\s*---$/, "").trim());
  if (!named?.[1]) return "";
  return named[1].replace(/\s*---$/, "").trim();
}

export function runnableParts(solve: string): PublishedPart[] {
  const parts: PublishedPart[] = [];
  if (hasBinding(solve, "part1")) parts.push({ part: 1, binding: "part1" });
  else if (hasBinding(solve, "answer")) parts.push({ part: 1, binding: "answer" });
  if (hasBinding(solve, "part2")) parts.push({ part: 2, binding: "part2" });
  return parts;
}

/**
 * Lines and inputs that must not appear in the published tree.
 * A day's puzzle title, and a "Day N:" heading, are not in this list.
 */
export function privateSnippets(store: Store, titles: readonly string[]): string[] {
  const snippets: string[] = [];
  for (const page of store.listPages()) {
    for (const line of pageLines(page.text, titles)) snippets.push(line);
  }
  for (const body of [...store.inputBodies(), ...store.fixtureInputs()]) {
    const trimmed = body.trim();
    if (trimmed.length > PRIVATE_LINE) snippets.push(trimmed);
  }
  const session = store.sessionId();
  const key = store.apiKey();
  if (session && session.length >= 8) snippets.push(session);
  if (key && key.length >= 8) snippets.push(key);
  return snippets;
}

/** The first private snippet inside text, or null when the file is clear. */
export function quotedPrivateText(text: string, snippets: readonly string[]): string | null {
  for (const snippet of snippets) {
    if (snippet.length > PRIVATE_LINE && text.includes(snippet)) return snippet;
  }
  return null;
}

export function publishSite(options: {
  store: Store;
  outDir: string;
  siteDir: string;
  sharedDir: string;
  wasiDir: string;
  compile?: CompilePart;
  /** Directory of hand-written `viz/<year>/<day>.js` modules. */
  vizDir?: string;
}): Catalog {
  const outDir = resolve(options.outDir);
  if (outDir === "/" || outDir === resolve(".")) {
    throw new Error("Refusing to replace that directory.");
  }
  const compile = options.compile ?? ((parser, solve, binding) => compileBench(parser, solve, undefined, binding));
  const vizDir = options.vizDir ?? defaultVizDir;
  const days = publishableDays(options.store);
  const titles = days.map((day) => day.title).filter((title) => title.length > 0);
  const snippets = privateSnippets(options.store, titles);
  const built: BuiltFile[] = [];
  const catalog: Catalog = { days: [] };

  for (const day of days) {
    const folder = `${day.year}/${day.day}`;
    const pictureName = day.picture ? pictureFileName(day.picture.mediaType) : null;
    const vizName = vizModuleName(day.year, day.day);
    const vizPath = publishedVizPath(day.year, day.day, vizDir);
    catalog.days.push({
      year: day.year,
      day: day.day,
      title: day.title,
      parts: day.parts.map((part) => part.part),
      picture: pictureName ? `${folder}/${pictureName}` : null,
      viz: vizPath,
    });
    built.push(textFile(`${folder}/Solve.hs`, day.solve));
    built.push(textFile(`${folder}/Parse.hs`, day.parser));
    if (vizName && vizPath) built.push(textFile(vizPath, readFileSync(join(vizDir, vizName), "utf8")));
    if (day.picture && pictureName) {
      built.push({ path: `${folder}/${pictureName}`, bytes: day.picture.bytes, text: null });
    }
  }

  built.push(textFile("catalog.json", `${JSON.stringify(catalog, null, 2)}\n`));
  for (const name of ["index.html", "site.css"] as const) {
    built.push(textFile(name, readFileSync(join(options.siteDir, name), "utf8")));
  }
  const siteModule = readFileSync(join(options.siteDir, "site.js"), "utf8").replaceAll("../public/", "./");
  built.push(textFile("site.js", siteModule));
  for (const name of ["app.css", "snow.js", "favicon.svg", "highlight.js", "wasm-run.js", "duration.js"] as const) {
    built.push(bytesFile(name, readFileSync(join(options.sharedDir, name))));
  }
  for (const name of readdirSync(options.wasiDir)) {
    if (!name.endsWith(".js")) continue;
    built.push(bytesFile(join("wasi", name), readFileSync(join(options.wasiDir, name))));
  }
  const wasiRoot = dirname(options.wasiDir);
  for (const name of ["LICENSE-MIT", "LICENSE-APACHE"] as const) {
    try {
      built.push(bytesFile(join("wasi", name), readFileSync(join(wasiRoot, name))));
    } catch {
      // A test double of the shim has no license files.
    }
  }
  built.push({ path: ".nojekyll", bytes: Buffer.alloc(0), text: "" });

  for (const file of built) {
    if (file.text === null) continue;
    if (quotedPrivateText(file.text, snippets)) {
      throw new Error("Refused to publish. A file quotes a stored puzzle page, input, or example.");
    }
  }

  for (const day of days) {
    const folder = `${day.year}/${day.day}`;
    for (const part of day.parts) {
      const compiled = compile(day.parser, day.solve, part.binding);
      if (!compiled.ok) throw new Error(compiled.output);
      built.push({ path: `${folder}/part${part.part}.wasm`, bytes: compiled.wasm, text: null });
    }
  }

  rmSync(outDir, { recursive: true, force: true });
  mkdirSync(outDir, { recursive: true });
  for (const file of built) {
    const path = join(outDir, file.path);
    mkdirSync(dirname(path), { recursive: true });
    writeFileSync(path, file.bytes);
  }
  return catalog;
}

/** The browser module, with the workshop imports pointed at the files copied beside it. */
export function publishedSiteModule(source: string): string {
  return source.replaceAll("../public/", "./");
}

function textFile(path: string, text: string): BuiltFile {
  const source = text.endsWith("\n") || path.endsWith(".json") || path.endsWith(".html") || path.endsWith(".js") || path.endsWith(".css")
    ? text
    : `${text}\n`;
  return { path, bytes: Buffer.from(source), text: source };
}

function bytesFile(path: string, bytes: Buffer): BuiltFile {
  const text = path.endsWith(".wasm") || path.endsWith(".jpg") || path.endsWith(".png") ? null : bytes.toString("utf8");
  return { path, bytes, text };
}

function pictureFileName(mediaType: Picture["mediaType"]): string {
  return mediaType === "image/jpeg" ? "picture.jpg" : "picture.png";
}

function calendarScope(scope: string): { year: number; day: number } | null {
  const match = /^(\d{4})\/([1-9]\d*)$/.exec(scope);
  if (!match?.[1] || !match[2]) return null;
  return { year: Number(match[1]), day: Number(match[2]) };
}

function hasBinding(source: string, name: "part1" | "part2" | "answer"): boolean {
  return new RegExp(`^${name}(?:\\s+\\S+)*\\s*(?:::|=)`, "m").test(source);
}

function pageLines(html: string, titles: readonly string[]): string[] {
  const text = decodeTitle(
    html
      .replace(/<script\b[^>]*>[\s\S]*?<\/script>/gi, "\n")
      .replace(/<style\b[^>]*>[\s\S]*?<\/style>/gi, "\n")
      .replace(/<\/(?:p|div|li|h1|h2|h3|article|pre|tr)>/gi, "\n")
      .replace(/<br\s*\/?>/gi, "\n")
      .replace(/<[^>]+>/g, " "),
  );
  const allowed = new Set(titles.filter((title) => title.length > 0));
  const lines: string[] = [];
  for (const raw of text.split(/\r?\n/)) {
    const line = raw.replace(/\s+/g, " ").trim();
    if (line.length <= PRIVATE_LINE) continue;
    if (allowed.has(line)) continue;
    if (/^(?:---\s*)?Day\s+\d+\s*:/i.test(line)) continue;
    lines.push(line);
  }
  return lines;
}

function decodeTitle(value: string): string {
  return value
    .replace(/&nbsp;/gi, " ")
    .replace(/&quot;/gi, '"')
    .replace(/&#39;|&apos;/gi, "'")
    .replace(/&lt;/gi, "<")
    .replace(/&gt;/gi, ">")
    .replace(/&amp;/gi, "&");
}

export function main(): void {
  const root = resolve(dirname(fileURLToPath(import.meta.url)), "..");
  const store = openStore(join(root, "advent.db"));
  try {
    const catalog = publishSite({
      store,
      outDir: join(root, "docs"),
      siteDir: join(root, "site"),
      sharedDir: join(root, "public"),
      wasiDir: join(root, "node_modules/@bjorn3/browser_wasi_shim/dist"),
    });
    for (const day of catalog.days) {
      process.stdout.write(`Published ${day.year}/${day.day} (${day.parts.length} parts).\n`);
    }
  } finally {
    store.close();
  }
}

