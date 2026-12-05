import { readFileSync } from "node:fs";
import { partArticle } from "./puzzle-html";
import type { ImagineImage, ModelComplete, ModelProgress } from "./scaffold-model";
import {
  PICTURE_LIMIT,
  pictureMedia,
  scaffoldScope,
  type Part,
  type Store,
} from "./store";

export const scaffoldPrompt = readFileSync(new URL("./scaffold-prompt.md", import.meta.url), "utf8");

const PROPOSAL_PATHS = ["Parse.hs", "Solve.hs"] as const;
export type ProposalPath = (typeof PROPOSAL_PATHS)[number];

export type ScaffoldProposal = {
  files: { path: ProposalPath; source: string }[];
  fixtures: { part: Part; name: string; input: string; expected: string; call?: string }[];
  /** Base64 PNG or JPEG, without a data-URL prefix. Null when this proposal has no picture. */
  picture: string | null;
};

/** The four chats. None of them waits on another. */
export type ScaffoldStage = "solve" | "parser" | "tests" | "picture";

export type StageUpdate = ModelProgress & { stage: ScaffoldStage };

export type StageResult =
  | { ok: true; stage: ScaffoldStage; proposal: ScaffoldProposal }
  | { ok: false; stage: ScaffoldStage; message: string; reason: "model-error" | "unparsed" | "stopped" };

export type ScaffoldRun = { ok: true; proposal: ScaffoldProposal };

/** Skip a chat whose stored file has been edited. Tests and picture always run. */
export type ScaffoldChats = {
  solveEdited?: boolean;
  parserEdited?: boolean;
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

/** The shared instructions plus the one stage this chat is writing. */
export function stagePrompt(stage: ScaffoldStage): string {
  return promptSection(`## Stage: ${stage}`, `The scaffold prompt has no ${stage} stage.`);
}

/** Part 2 after an existing scaffold: a stub to append, or part 2 fixtures. The stage id stays solve or tests. */
export function part2StagePrompt(stage: "solve" | "tests"): string {
  const heading = stage === "solve" ? "## Stage: part2" : "## Stage: part2-tests";
  return promptSection(heading, `The scaffold prompt has no ${heading} stage.`);
}

function promptSection(heading: string, missing: string): string {
  const start = scaffoldPrompt.indexOf(heading);
  if (start < 0) throw new Error(missing);
  const shared = scaffoldPrompt.slice(0, scaffoldPrompt.search(/^## Stage: /m)).trimEnd();
  const rest = scaffoldPrompt.slice(start + heading.length);
  const next = rest.search(/^## Stage: /m);
  const body = (next < 0 ? rest : rest.slice(0, next)).trim();
  return `${shared}\n\n${body}\n`;
}

/**
 * Solve, parser, tests, and picture start together.
 * A failure in one is reported through onStage. The others still finish.
 * The parent signal aborts every chat. A stage signal stops that chat.
 * The picture chat writes a prompt. `imagine` then requests the still.
 * The user text is the puzzle alone.
 */
export async function scaffoldStages(
  complete: ModelComplete,
  puzzle: string,
  signal: AbortSignal,
  onUpdate: (update: StageUpdate) => void,
  onStage: (result: StageResult) => void,
  stageSignal?: (stage: ScaffoldStage) => AbortSignal,
  imagine?: ImagineImage,
  options: ScaffoldChats = {},
): Promise<ScaffoldRun> {
  if (signal.aborted) throw abortError();
  const forStage = (stage: ScaffoldStage) => stageSignal?.(stage) ?? signal;
  const jobs: Promise<StageResult>[] = [];
  const start = (stage: ScaffoldStage) => {
    jobs.push(runStage(complete, stage, puzzle, signal, forStage(stage), onUpdate, onStage, imagine));
  };
  if (!options.solveEdited) start("solve");
  if (!options.parserEdited) start("parser");
  start("tests");
  start("picture");

  const settled = await Promise.allSettled(jobs);
  if (signal.aborted) throw abortError();

  let proposal: ScaffoldProposal = { files: [], fixtures: [], picture: null };
  for (const item of settled) {
    if (item.status === "rejected") {
      if (isAbort(item.reason)) throw item.reason instanceof Error ? item.reason : abortError();
      continue;
    }
    if (item.value.ok) proposal = mergeProposals(proposal, item.value.proposal);
  }
  return { ok: true, proposal };
}

/**
 * Part 2 on a day that already has Solve.hs.
 * The solve chat appends `part2`. The tests chat writes part 2 fixtures.
 * Parser and picture stay as they are.
 */
export async function scaffoldPart2(
  complete: ModelComplete,
  puzzle: string,
  signal: AbortSignal,
  onUpdate: (update: StageUpdate) => void,
  onStage: (result: StageResult) => void,
  stageSignal: ((stage: ScaffoldStage) => AbortSignal) | undefined,
  which: { solve: boolean; tests: boolean },
): Promise<ScaffoldRun> {
  if (signal.aborted) throw abortError();
  const forStage = (stage: ScaffoldStage) => stageSignal?.(stage) ?? signal;
  const jobs: Promise<StageResult>[] = [];
  if (which.solve) {
    jobs.push(
      runStage(complete, "solve", puzzle, signal, forStage("solve"), onUpdate, onStage, undefined, part2StagePrompt("solve")),
    );
  }
  if (which.tests) {
    jobs.push(
      runStage(complete, "tests", puzzle, signal, forStage("tests"), onUpdate, onStage, undefined, part2StagePrompt("tests")),
    );
  }
  const settled = await Promise.allSettled(jobs);
  if (signal.aborted) throw abortError();

  let proposal: ScaffoldProposal = { files: [], fixtures: [], picture: null };
  for (const item of settled) {
    if (item.status === "rejected") {
      if (isAbort(item.reason)) throw item.reason instanceof Error ? item.reason : abortError();
      continue;
    }
    if (item.value.ok) proposal = mergeProposals(proposal, item.value.proposal);
  }
  return { ok: true, proposal };
}

export function proposalFromModel(text: string): ScaffoldProposal {
  return proposalFromClient(modelRecord(text));
}

/** Keep the one piece this stage was asked for. A full reply still yields only that piece. */
export function proposalForStage(text: string, stage: ScaffoldStage): ScaffoldProposal {
  const record = modelRecord(text);
  if (stage === "solve") {
    const wanted = listed(record.files).filter((file) => isFileRecord(file) && file.path === "Solve.hs");
    if (wanted.length === 0) throw new Error("The scaffold has no Solve.hs.");
    const proposal = proposalFromClient({ files: wanted });
    const solve = proposal.files.find((file) => file.path === "Solve.hs");
    if (!solve) throw new Error("The scaffold has no Solve.hs.");
    return { files: [solve], fixtures: [], picture: null };
  }
  if (stage === "parser") {
    const wanted = listed(record.files).filter((file) => isFileRecord(file) && file.path === "Parse.hs");
    if (wanted.length === 0) throw new Error("The scaffold has no Parse.hs.");
    const proposal = proposalFromClient({ files: wanted });
    const parse = proposal.files.find((file) => file.path === "Parse.hs");
    if (!parse) throw new Error("The scaffold has no Parse.hs.");
    return { files: [parse], fixtures: [], picture: null };
  }
  if (stage === "tests") {
    if (!Array.isArray(record.fixtures)) throw new Error("The scaffold has no fixtures.");
    const proposal = proposalFromClient({ fixtures: record.fixtures });
    return { files: [], fixtures: proposal.fixtures, picture: null };
  }
  throw new Error("The picture stage returns a prompt.");
}

/** The still prompt from a picture chat. The image request uses this text. */
export function picturePromptFrom(text: string): string {
  const prompt = modelRecord(text).prompt;
  if (typeof prompt !== "string" || prompt.trim() === "") {
    throw new Error("The scaffold has no picture prompt.");
  }
  return prompt.trim();
}

export function proposalFromClient(value: unknown): ScaffoldProposal {
  if (typeof value !== "object" || value === null) throw new Error("The model did not return a scaffold.");
  const record = value as Record<string, unknown>;
  if (record.files !== undefined && !Array.isArray(record.files)) throw new Error("The scaffold has no files.");
  const files = listed(record.files).flatMap((value) => (isDrawFile(value) ? [] : [asFile(value)]));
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
    if (typeof record.picture !== "string") throw new Error("The picture must be an image.");
    picture = imageBytes(record.picture).toString("base64");
  }
  const fixturesGiven = Array.isArray(record.fixtures);
  if (files.length === 0 && !fixturesGiven && picture === null) {
    throw new Error("The scaffold has nothing to write.");
  }
  return { files, fixtures, picture };
}

/**
 * Store the piece this stage returned. Solve and parser do not wait for the other chats.
 * An edited Solve.hs or Parse.hs is left as it is. Tests replace the fixture list.
 */
export function writeScaffoldStage(
  store: Store,
  year: number,
  day: number,
  stage: ScaffoldStage,
  proposal: ScaffoldProposal,
): void {
  const scope = scaffoldScope(year, day);
  store.transaction(() => {
    if (stage === "solve") {
      if (writeSolve(store, scope, proposal)) rewriteExport(store, scope);
      return;
    }
    if (stage === "parser") {
      if (writeParse(store, scope, proposal)) rewriteExport(store, scope);
      return;
    }
    if (stage === "tests") {
      store.replaceScaffoldFixtures(scope, fullExamples(proposal.fixtures));
      return;
    }
    if (proposal.picture === null) throw new Error("The picture was not stored.");
    store.putPicture(scope, imageBytes(proposal.picture));
  });
}

/** The human's edit of Solve.hs. Export.hs is rewritten from the stored parser. */
export function saveSolve(
  store: Store,
  year: number,
  day: number,
  source: string,
): { ok: true } | { ok: false; message: string } {
  if (source.trim() === "") return { ok: false, message: "Solve.hs is empty." };
  const scope = scaffoldScope(year, day);
  const existing = store.scaffoldFile(scope, "Solve.hs");
  const parseSource = store.scaffoldFile(scope, "Parse.hs")?.source ?? null;
  if (!existing && parseSource === null) return { ok: false, message: "This day has no scaffold." };
  const changed = existing === null || existing.source !== source;
  store.transaction(() => {
    store.putScaffoldFile({
      scope,
      path: "Solve.hs",
      role: "human",
      source,
      ...(changed ? { edited: true } : {}),
    });
    if (parseSource !== null) {
      store.putGeneratedScaffoldFile(scope, "Export.hs", exportSource(parseSource, source));
    }
  });
  return { ok: true };
}

/** The human's edit of Parse.hs. Export.hs is rewritten from the stored Solve.hs. */
export function saveParse(
  store: Store,
  year: number,
  day: number,
  source: string,
): { ok: true } | { ok: false; message: string } {
  if (source.trim() === "") return { ok: false, message: "Parse.hs is empty." };
  const scope = scaffoldScope(year, day);
  const existing = store.scaffoldFile(scope, "Parse.hs");
  if (existing) {
    const changed = existing.source !== source;
    store.transaction(() => {
      store.putScaffoldFile({
        scope,
        path: "Parse.hs",
        role: "generated",
        source,
        ...(changed ? { edited: true } : {}),
      });
      rewriteExport(store, scope);
    });
    return { ok: true };
  }
  if (store.parser(year, day) === null) return { ok: false, message: "This day has no scaffold." };
  store.putParser(year, day, source);
  return { ok: true };
}

/** Parts the stored Solve.hs defines. Part 1 is present whenever the module has text. */
export function solveParts(source: string): Part[] {
  const parts: Part[] = [];
  if (source.trim() !== "") parts.push(1);
  if (hasPartBinding(source, "part2")) parts.push(2);
  return parts;
}

/** PNG or JPEG bytes from a base64 still. A 1k medium image has to fit. */
export function imageBytes(picture: string): Buffer {
  const trimmed = picture.trim().replace(/^data:image\/(?:png|jpe?g);base64,/i, "").replace(/\s/g, "");
  if (!/^[A-Za-z0-9+/]+={0,2}$/.test(trimmed)) throw new Error("The picture must be an image.");
  const bytes = Buffer.from(trimmed, "base64");
  if (pictureMedia(bytes) === null) throw new Error("The picture must be an image.");
  if (bytes.length > PICTURE_LIMIT) throw new Error("The picture is too large.");
  return bytes;
}

async function runStage(
  complete: ModelComplete,
  stage: ScaffoldStage,
  user: string,
  parent: AbortSignal,
  signal: AbortSignal,
  onUpdate: (update: StageUpdate) => void,
  onStage: (result: StageResult) => void,
  imagine?: ImagineImage,
  system?: string,
): Promise<StageResult> {
  if (parent.aborted) throw abortError();
  if (signal.aborted) return stopped(stage, onStage);
  if (stage === "picture" && !imagine) {
    const result: StageResult = { ok: false, stage, message: "The picture request failed.", reason: "model-error" };
    onStage(result);
    return result;
  }
  let raw: string;
  try {
    raw = await complete({ system: system ?? stagePrompt(stage), user, signal }, (progress) => {
      onUpdate({ ...progress, stage });
    });
  } catch (error) {
    return failedStage(error, stage, parent, signal, onStage, "model-error");
  }
  if (stage === "picture") return finishPicture(raw, parent, signal, onStage, imagine);
  try {
    const proposal = proposalForStage(raw, stage);
    const result: StageResult = { ok: true, stage, proposal };
    onStage(result);
    return result;
  } catch (error) {
    return failedStage(error, stage, parent, signal, onStage, "unparsed");
  }
}

/** The picture chat has finished. Ask for the still, then keep those bytes. */
async function finishPicture(
  raw: string,
  parent: AbortSignal,
  signal: AbortSignal,
  onStage: (result: StageResult) => void,
  imagine: ImagineImage | undefined,
): Promise<StageResult> {
  let prompt: string;
  try {
    prompt = picturePromptFrom(raw);
  } catch (error) {
    return failedStage(error, "picture", parent, signal, onStage, "unparsed");
  }
  if (signal.aborted) return stopped("picture", onStage);
  let encoded: string;
  try {
    encoded = await imagine!({ prompt, signal });
  } catch (error) {
    return failedStage(error, "picture", parent, signal, onStage, "model-error");
  }
  try {
    const proposal = proposalFromClient({ picture: encoded });
    if (proposal.picture === null) throw new Error("The picture request failed.");
    const result: StageResult = { ok: true, stage: "picture", proposal };
    onStage(result);
    return result;
  } catch (error) {
    return failedStage(error, "picture", parent, signal, onStage, "model-error");
  }
}

function failedStage(
  error: unknown,
  stage: ScaffoldStage,
  parent: AbortSignal,
  signal: AbortSignal,
  onStage: (result: StageResult) => void,
  reason: "model-error" | "unparsed",
): StageResult {
  if (parent.aborted) throw error instanceof Error ? error : abortError();
  if (signal.aborted) return stopped(stage, onStage);
  if (isAbort(error)) throw error instanceof Error ? error : abortError();
  const fallback = reason === "unparsed" ? "The model did not return a scaffold." : "The model request failed.";
  const message = error instanceof Error ? error.message : fallback;
  const result: StageResult = { ok: false, stage, message, reason };
  onStage(result);
  return result;
}

/** One chat the user stopped. The other stages keep going. */
function stopped(stage: ScaffoldStage, onStage: (result: StageResult) => void): StageResult {
  const result: StageResult = { ok: false, stage, message: "Stopped.", reason: "stopped" };
  onStage(result);
  return result;
}

/** One picture chat, then the image request. The caller stores a successful still. */
export async function scaffoldPicture(
  complete: ModelComplete,
  puzzle: string,
  signal: AbortSignal,
  onUpdate: (update: StageUpdate) => void,
  imagine?: ImagineImage,
): Promise<StageResult> {
  return runStage(complete, "picture", puzzle, signal, signal, onUpdate, () => {}, imagine);
}

function mergeProposals(current: ScaffoldProposal, next: ScaffoldProposal): ScaffoldProposal {
  const files = [...current.files];
  for (const file of next.files) {
    const index = files.findIndex((item) => item.path === file.path);
    if (index >= 0) files[index] = file;
    else files.push(file);
  }
  return {
    files,
    fixtures: next.fixtures.length > 0 ? next.fixtures : current.fixtures,
    picture: next.picture ?? current.picture,
  };
}

/**
 * Append `part2` onto the stored Solve.hs, or replace part 2 fixtures.
 * An edited part 1 stays. Part 1 fixtures stay. An empty part 2 fixture list leaves stored rows as they are.
 */
export function writePart2Stage(
  store: Store,
  year: number,
  day: number,
  stage: ScaffoldStage,
  proposal: ScaffoldProposal,
): void {
  if (stage !== "solve" && stage !== "tests") throw new Error("Part 2 adds a stub and fixtures.");
  const scope = scaffoldScope(year, day);
  store.transaction(() => {
    if (stage === "solve") {
      const existing = store.scaffoldFile(scope, "Solve.hs");
      if (!existing) throw new Error("This day has no scaffold.");
      const next = proposal.files.find((file) => file.path === "Solve.hs");
      if (!next) throw new Error("The scaffold has no Solve.hs.");
      const source = appendPart2(existing.source, next.source);
      if (source === existing.source) return;
      store.putScaffoldFile({
        scope,
        path: "Solve.hs",
        role: "human",
        source,
        edited: existing.edited === true,
      });
      rewriteExport(store, scope);
      return;
    }
    const part2 = fullExamples(proposal.fixtures.filter((fixture) => fixture.part === 2));
    if (part2.length === 0) return;
    const kept = store
      .scaffoldFixtures(scope)
      .filter((fixture) => fixture.part !== 2)
      .map(({ part, name, input, expected, call }) => ({ part, name, input, expected, ...(call ? { call } : {}) }));
    store.replaceScaffoldFixtures(scope, [...kept, ...part2]);
  });
}

/** The `part2` binding from a model reply, including a full module that also contains `part1`. */
export function part2Binding(source: string): string | null {
  const lines = source.replace(/\r\n/g, "\n").split("\n");
  const start = lines.findIndex((line) => /^part2\b/.test(line));
  if (start < 0) return null;
  let end = start + 1;
  while (end < lines.length) {
    const line = lines[end] ?? "";
    if (line.trim() === "" || /^\s/.test(line) || /^part2\b/.test(line)) {
      end += 1;
      continue;
    }
    break;
  }
  while (end > start && (lines[end - 1] ?? "").trim() === "") end -= 1;
  const binding = lines.slice(start, end).join("\n");
  if (!/^part2\b/m.test(binding) || !/(?:::|=)/.test(binding)) return null;
  return binding;
}

/** `part2` appended under the existing module. A module that already binds `part2` is unchanged. */
export function appendPart2(existing: string, addition: string): string {
  if (hasPartBinding(existing, "part2")) return existing;
  const binding = part2Binding(addition);
  if (binding === null) throw new Error("The scaffold has no part2.");
  const base = existing.endsWith("\n") ? existing.replace(/\n+$/, "\n") : `${existing}\n`;
  return `${base}\n${binding}\n`;
}

function writeSolve(store: Store, scope: string, proposal: ScaffoldProposal): boolean {
  const next = proposal.files.find((file) => file.path === "Solve.hs");
  if (!next) throw new Error("The scaffold has no Solve.hs.");
  const existing = store.scaffoldFile(scope, "Solve.hs");
  if (existing?.edited) return false;
  if (existing?.source === next.source) return true;
  store.putScaffoldFile({ scope, path: "Solve.hs", role: "human", source: next.source });
  return true;
}

function writeParse(store: Store, scope: string, proposal: ScaffoldProposal): boolean {
  const next = proposal.files.find((file) => file.path === "Parse.hs");
  if (!next) throw new Error("The scaffold has no Parse.hs.");
  const existing = store.scaffoldFile(scope, "Parse.hs");
  if (existing?.edited) return false;
  if (existing?.source === next.source) return true;
  store.putGeneratedScaffoldFile(scope, "Parse.hs", next.source);
  return true;
}

function rewriteExport(store: Store, scope: string): void {
  const parse = store.scaffoldFile(scope, "Parse.hs");
  const solve = store.scaffoldFile(scope, "Solve.hs");
  if (!parse || !solve) return;
  const source = exportSource(parse.source, solve.source);
  if (store.scaffoldFile(scope, "Export.hs")?.source === source) return;
  store.putGeneratedScaffoldFile(scope, "Export.hs", source);
}

function modelRecord(text: string): Record<string, unknown> {
  const fenced = /```(?:json)?\s*([\s\S]*?)```/.exec(text);
  const raw = fenced ? fenced[1] : text;
  const start = raw.indexOf("{");
  const end = raw.lastIndexOf("}");
  if (start < 0 || end < start) throw new Error("The model did not return a scaffold.");
  let value: unknown;
  try {
    value = JSON.parse(raw.slice(start, end + 1)) as unknown;
  } catch (error) {
    if (error instanceof SyntaxError) throw new Error("The model did not return a scaffold.");
    throw error;
  }
  if (typeof value !== "object" || value === null || Array.isArray(value)) {
    throw new Error("The model did not return a scaffold.");
  }
  return value as Record<string, unknown>;
}

function listed(value: unknown): unknown[] {
  return Array.isArray(value) ? value : [];
}

function isFileRecord(value: unknown): value is { path: unknown } {
  return typeof value === "object" && value !== null && "path" in value;
}

function isDrawFile(value: unknown): boolean {
  return isFileRecord(value) && value.path === "Draw.js";
}

function abortError(): Error {
  return new DOMException("The operation was aborted.", "AbortError");
}

function isAbort(error: unknown): boolean {
  return error instanceof Error && error.name === "AbortError";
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
    for (const part of ["part1", "part2"] as const) {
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

function hasPartBinding(source: string, name: "part1" | "part2"): boolean {
  // Arguments are allowed: `part1 _ = 0` is a binding, not only `part1 =` or `part1 ::`.
  return new RegExp(`^${name}(?:\\s+\\S+)*\\s*(?:::|=)`, "m").test(source);
}

function asFile(value: unknown): { path: ProposalPath; source: string } {
  if (typeof value !== "object" || value === null) throw new Error("The model did not return a scaffold.");
  const record = value as Record<string, unknown>;
  if (record.path === "Export.hs") throw new Error("The app writes Export.hs.");
  if (!isProposalPath(record.path)) throw new Error("Scaffold files are Parse.hs and Solve.hs.");
  if (typeof record.source !== "string" || record.source.length === 0) {
    throw new Error(`${record.path} is empty.`);
  }
  return { path: record.path, source: record.source };
}

function fullExamples<T extends { call?: string }>(fixtures: T[]): T[] {
  return fixtures.filter((fixture) => !fixture.call);
}

const CALL_LIMIT = 400;

/**
 * One Haskell expression for an intermediate stub.
 * Empty means this fixture is a full example. Anything else is refused.
 */
export function fixtureExpression(value: unknown): string | null {
  if (value === undefined || value === null) return null;
  if (typeof value !== "string") throw new Error("A fixture call must be one expression.");
  const call = value.trim();
  if (call === "") return null;
  if (call.length > CALL_LIMIT || !isFixtureExpression(call)) {
    throw new Error("A fixture call must be one expression.");
  }
  return call;
}

/** A call the bench can compile: one expression, with no statement break. */
export function isFixtureExpression(call: string): boolean {
  if (call.length === 0 || call.length > CALL_LIMIT) return false;
  if (/[\n\r;]/.test(call)) return false;
  if (call.includes("--") || call.includes("{-")) return false;
  if (/\b(import|foreign|unsafe|answer|part2)\b/.test(call)) return false;
  return true;
}

function asFixture(value: unknown): ScaffoldProposal["fixtures"][number] {
  if (typeof value !== "object" || value === null) throw new Error("The model did not return a scaffold.");
  const record = value as Record<string, unknown>;
  if (record.part !== 1 && record.part !== 2) throw new Error("A fixture part must be 1 or 2.");
  if (typeof record.name !== "string" || record.name.length === 0) throw new Error("A fixture needs a name.");
  if (typeof record.input !== "string") throw new Error(`Fixture ${record.name} needs an input.`);
  if (typeof record.expected !== "string") throw new Error(`Fixture ${record.name} needs an expected value.`);
  const call = fixtureExpression(record.call);
  if (call && /[\0\n\r]/.test(record.name)) throw new Error("A fixture name cannot include a line break.");
  return {
    part: record.part,
    name: record.name,
    input: record.input,
    expected: record.expected,
    ...(call ? { call } : {}),
  };
}

function isProposalPath(path: unknown): path is ProposalPath {
  return path === "Parse.hs" || path === "Solve.hs";
}
