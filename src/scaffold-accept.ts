import { readFileSync } from "node:fs";
import { partArticle } from "./puzzle-html";
import {
  scaffoldScope,
  type Part,
  type Store,
} from "./store";

export const scaffoldPrompt = readFileSync(new URL("./scaffold-prompt.md", import.meta.url), "utf8");

const PROPOSAL_PATHS = ["Parse.hs", "Solve.hs", "Draw.js"] as const;
export type ProposalPath = (typeof PROPOSAL_PATHS)[number];

export type ScaffoldProposal = {
  files: { path: ProposalPath; source: string }[];
  fixtures: { part: Part; name: string; input: string; expected: string }[];
  /** Base64 PNG, without a data-URL prefix. Null when this proposal has no picture. */
  picture: string | null;
};

export type DiffLine = { kind: "same" | "add" | "del"; text: string };

export type FileDiff = {
  path: ProposalPath;
  action: "add" | "replace" | "same" | "keep" | "blocked";
  note: string | null;
  lines: DiffLine[];
};

export type ScaffoldDiff = {
  files: FileDiff[];
  fixtures: ScaffoldProposal["fixtures"];
  refusal: string | null;
};

/**
 * The user message is the extracted day article for each stored part.
 * A page with no day-desc article is sent as stored. Part 2 follows part 1 when it is stored.
 */
export function puzzleText(part1: string, part2: string | null): string {
  const first = partArticle(part1, 1) ?? part1;
  if (part2 === null) return first;
  return `${first}\n\n${partArticle(part2, 2) ?? part2}`;
}

export function proposalFromModel(text: string): ScaffoldProposal {
  const fenced = /```(?:json)?\s*([\s\S]*?)```/.exec(text);
  const raw = fenced ? fenced[1] : text;
  const start = raw.indexOf("{");
  const end = raw.lastIndexOf("}");
  if (start < 0 || end < start) throw new Error("The model did not return a scaffold.");
  try {
    return proposalFromClient(JSON.parse(raw.slice(start, end + 1)) as unknown);
  } catch (error) {
    if (error instanceof SyntaxError) throw new Error("The model did not return a scaffold.");
    throw error;
  }
}

export function proposalFromClient(value: unknown): ScaffoldProposal {
  if (typeof value !== "object" || value === null) throw new Error("The model did not return a scaffold.");
  const record = value as Record<string, unknown>;
  if (record.files !== undefined && !Array.isArray(record.files)) throw new Error("The scaffold has no files.");
  const files = (Array.isArray(record.files) ? record.files : []).map(asFile);
  const seen = new Set<string>();
  for (const file of files) {
    if (seen.has(file.path)) throw new Error(`${file.path} is listed twice.`);
    seen.add(file.path);
  }
  if (record.fixtures !== undefined && !Array.isArray(record.fixtures)) throw new Error("The scaffold has no fixtures.");
  const fixtures = (Array.isArray(record.fixtures) ? record.fixtures : []).map(asFixture);
  const names = new Set<string>();
  for (const fixture of fixtures) {
    const key = `${fixture.part}\n${fixture.name}`;
    if (names.has(key)) throw new Error(`Fixture ${fixture.name} is listed twice.`);
    names.add(key);
  }
  let picture: string | null = null;
  if (record.picture !== undefined && record.picture !== null && record.picture !== "") {
    if (typeof record.picture !== "string") throw new Error("The picture must be a PNG.");
    picture = pngBytes(record.picture).toString("base64");
  }
  if (files.length === 0 && fixtures.length === 0 && picture === null) {
    throw new Error("The scaffold has nothing to write.");
  }
  return { files, fixtures, picture };
}

export function diffScaffold(store: Store, scope: string, proposal: ScaffoldProposal): ScaffoldDiff {
  const blocked = blockedPaths(store, scope, proposal);
  const files: FileDiff[] = [];
  for (const path of PROPOSAL_PATHS) {
    const next = proposal.files.find((file) => file.path === path);
    const stored = store.scaffoldFile(scope, path);
    if (!next && !stored) continue;
    if (!next) continue;
    if (path === "Solve.hs" && stored && stored.source !== next.source) {
      files.push({
        path,
        action: "keep",
        note: "Solve.hs is the human's file and is left as it is.",
        lines: [],
      });
      continue;
    }
    if (!stored) {
      files.push({ path, action: "add", note: null, lines: lineDiff("", next.source) });
      continue;
    }
    if (stored.source === next.source) {
      files.push({ path, action: "same", note: "Unchanged.", lines: [] });
      continue;
    }
    files.push({
      path,
      action: blocked.includes(path) ? "blocked" : "replace",
      note: null,
      lines: lineDiff(stored.source, next.source),
    });
  }
  return { files, fixtures: proposal.fixtures, refusal: editedRefusal(blocked) };
}

export function acceptScaffold(
  store: Store,
  year: number,
  day: number,
  proposal: ScaffoldProposal,
): { ok: true } | { ok: false; message: string } {
  const scope = scaffoldScope(year, day);
  try {
    store.transaction(() => {
      const diff = diffScaffold(store, scope, proposal);
      if (diff.refusal) throw new Refusal(diff.refusal);
      for (const file of proposal.files) {
        if (file.path === "Solve.hs") {
          if (store.scaffoldFile(scope, "Solve.hs") === null) {
            store.putScaffoldFile({ scope, path: "Solve.hs", role: "human", source: file.source });
          }
          continue;
        }
        const stored = store.scaffoldFile(scope, file.path);
        if (stored?.source === file.source) continue;
        store.putGeneratedScaffoldFile(scope, file.path, file.source);
      }
      for (const fixture of proposal.fixtures) {
        store.putScaffoldFixture({ scope, ...fixture });
      }
      if (proposal.picture !== null) store.putPicture(scope, pngBytes(proposal.picture));
      const proposedParse = proposal.files.find((file) => file.path === "Parse.hs");
      const proposedSolve = proposal.files.find((file) => file.path === "Solve.hs");
      const parseSource = proposedParse?.source ?? store.scaffoldFile(scope, "Parse.hs")?.source ?? null;
      const shouldExport = proposedParse !== undefined || (proposedSolve !== undefined && parseSource !== null);
      if (shouldExport) {
        if (parseSource === null) throw new Error("The scaffold has no Parse.hs.");
        const storedSolve = store.scaffoldFile(scope, "Solve.hs")?.source ?? proposedSolve?.source ?? null;
        store.putGeneratedScaffoldFile(scope, "Export.hs", exportSource(parseSource, storedSolve));
      }
    });
  } catch (error) {
    if (error instanceof Refusal) return { ok: false, message: error.message };
    throw error;
  }
  return { ok: true };
}

export function pngBytes(picture: string): Buffer {
  const trimmed = picture.trim().replace(/^data:image\/png;base64,/i, "").replace(/\s/g, "");
  if (!/^[A-Za-z0-9+/]+={0,2}$/.test(trimmed)) throw new Error("The picture must be a PNG.");
  const bytes = Buffer.from(trimmed, "base64");
  if (bytes.length < 8 || bytes[0] !== 0x89 || bytes.toString("ascii", 1, 4) !== "PNG") {
    throw new Error("The picture must be a PNG.");
  }
  if (bytes.length > 512 * 1024) throw new Error("The picture is too large.");
  return bytes;
}

class Refusal extends Error {
  constructor(message: string) {
    super(message);
    this.name = "Refusal";
  }
}

function blockedPaths(store: Store, scope: string, proposal: ScaffoldProposal): ProposalPath[] {
  const blocked: ProposalPath[] = [];
  for (const path of ["Parse.hs", "Draw.js"] as const) {
    const next = proposal.files.find((file) => file.path === path);
    if (!next) continue;
    const stored = store.scaffoldFile(scope, path);
    if (stored?.edited && stored.source !== next.source) blocked.push(path);
  }
  return blocked;
}

function editedRefusal(paths: string[]): string | null {
  if (paths.length === 0) return null;
  const listed = paths.length === 1 ? paths[0] : `${paths.slice(0, -1).join(", ")} and ${paths.at(-1)}`;
  const verb = paths.length === 1 ? "has" : "have";
  return `${listed} ${verb} been edited, so this scaffold was not written.`;
}

const SIMPLE_MODULE = /^[A-Za-z][A-Za-z0-9_]*$/;

/** Export.hs for the parser and the Solve.hs that will be stored. The model does not write this file. */
export function exportSource(parseSource: string, solveSource: string | null): string {
  const parseModule = moduleImportName(parseSource, "Parse");
  const lines = [
    "{-# LANGUAGE ForeignFunctionInterface #-}",
    "{-# LANGUAGE FlexibleInstances #-}",
    "",
    "module Export where",
    "",
    `import qualified ${parseModule} as DayParse`,
  ];
  if (solveSource !== null) {
    lines.push(`import qualified ${moduleImportName(solveSource, "Solve")} as DaySolve`);
  }
  lines.push(
    "import Foreign.C.String (CString, newCString, peekCString)",
    "",
    "class Render a where",
    "  render :: a -> String",
    "",
    "instance Render Int where",
    "  render = show",
    "",
    "instance Render Integer where",
    "  render = show",
    "",
    "instance Render Bool where",
    "  render = show",
    "",
    "-- A String answer is copied as itself. show would add quotes.",
    "instance Render [Char] where",
    "  render = id",
    "",
    'foreign export ccall "parse" parseExport :: CString -> IO ()',
    "",
    "parseExport :: CString -> IO ()",
    "parseExport cstr = do",
    "  source <- peekCString cstr",
    "  seq (DayParse.parse source) (pure ())",
  );
  if (solveSource !== null) {
    for (const part of ["answer", "part2"] as const) {
      if (!hasPartBinding(solveSource, part)) continue;
      lines.push(
        "",
        `foreign export ccall "${part}" ${part}Export :: CString -> IO CString`,
        "",
        `${part}Export :: CString -> IO CString`,
        `${part}Export cstr = do`,
        "  source <- peekCString cstr",
        `  newCString (render (DaySolve.${part} (DayParse.parse source)))`,
      );
    }
  }
  return `${lines.join("\n")}\n`;
}

function moduleImportName(source: string, fallback: string): string {
  const declared = /^\s*module\s+([^\s(]+)/m.exec(source)?.[1];
  if (!declared || !SIMPLE_MODULE.test(declared)) return fallback;
  return declared;
}

function hasPartBinding(source: string, name: "answer" | "part2"): boolean {
  // Arguments are allowed: `answer _ = 0` is a binding, not only `answer =` or `answer ::`.
  return new RegExp(`^${name}(?:\\s+\\S+)*\\s*(?:::|=)`, "m").test(source);
}

function asFile(value: unknown): { path: ProposalPath; source: string } {
  if (typeof value !== "object" || value === null) throw new Error("The model did not return a scaffold.");
  const record = value as Record<string, unknown>;
  if (record.path === "Export.hs") throw new Error("The app writes Export.hs.");
  if (!isProposalPath(record.path)) throw new Error("Scaffold files are Parse.hs, Solve.hs, and Draw.js.");
  if (typeof record.source !== "string" || record.source.length === 0) {
    throw new Error(`${record.path} is empty.`);
  }
  return { path: record.path, source: record.source };
}

function asFixture(value: unknown): ScaffoldProposal["fixtures"][number] {
  if (typeof value !== "object" || value === null) throw new Error("The model did not return a scaffold.");
  const record = value as Record<string, unknown>;
  if (record.part !== 1 && record.part !== 2) throw new Error("A fixture part must be 1 or 2.");
  if (typeof record.name !== "string" || record.name.length === 0) throw new Error("A fixture needs a name.");
  if (typeof record.input !== "string") throw new Error(`Fixture ${record.name} needs an input.`);
  if (typeof record.expected !== "string") throw new Error(`Fixture ${record.name} needs an expected value.`);
  return { part: record.part, name: record.name, input: record.input, expected: record.expected };
}

function isProposalPath(path: unknown): path is ProposalPath {
  return path === "Parse.hs" || path === "Solve.hs" || path === "Draw.js";
}

function lineDiff(before: string, after: string): DiffLine[] {
  const older = linesOf(before);
  const newer = linesOf(after);
  if (older.length * newer.length > 400_000) {
    return [
      ...older.map((text) => ({ kind: "del" as const, text })),
      ...newer.map((text) => ({ kind: "add" as const, text })),
    ];
  }
  const next = Array.from({ length: older.length + 1 }, () => new Array<number>(newer.length + 1).fill(0));
  for (let row = older.length - 1; row >= 0; row -= 1) {
    for (let col = newer.length - 1; col >= 0; col -= 1) {
      next[row][col] =
        older[row] === newer[col] ? next[row + 1][col + 1] + 1 : Math.max(next[row + 1][col], next[row][col + 1]);
    }
  }
  const lines: DiffLine[] = [];
  let row = 0;
  let col = 0;
  while (row < older.length && col < newer.length) {
    if (older[row] === newer[col]) {
      lines.push({ kind: "same", text: older[row] });
      row += 1;
      col += 1;
    } else if (next[row + 1][col] >= next[row][col + 1]) {
      lines.push({ kind: "del", text: older[row] });
      row += 1;
    } else {
      lines.push({ kind: "add", text: newer[col] });
      col += 1;
    }
  }
  while (row < older.length) {
    lines.push({ kind: "del", text: older[row] });
    row += 1;
  }
  while (col < newer.length) {
    lines.push({ kind: "add", text: newer[col] });
    col += 1;
  }
  return lines;
}

function linesOf(source: string): string[] {
  if (source === "") return [];
  const lines = source.split("\n");
  if (lines.at(-1) === "") lines.pop();
  return lines;
}
