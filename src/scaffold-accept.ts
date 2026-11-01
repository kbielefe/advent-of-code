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

const PROPOSAL_PATHS = ["Parse.hs", "Solve.hs", "Draw.js"] as const;
export type ProposalPath = (typeof PROPOSAL_PATHS)[number];

export type ScaffoldProposal = {
  files: { path: ProposalPath; source: string }[];
  fixtures: { part: Part; name: string; input: string; expected: string; call?: string }[];
  /** Base64 PNG or JPEG, without a data-URL prefix. Null when this proposal has no picture. */
  picture: string | null;
};

/** Stubs first, then tests and the drawing together, then the picture. */
export type ScaffoldStage = "stubs" | "tests" | "drawing" | "picture";

export type StageUpdate = ModelProgress & { stage: ScaffoldStage };

export type StageResult =
  | { ok: true; stage: ScaffoldStage; proposal: ScaffoldProposal }
  | { ok: false; stage: ScaffoldStage; message: string; reason: "model-error" | "unparsed" | "stopped" };

export type ScaffoldRun =
  | { ok: true; proposal: ScaffoldProposal }
  | { ok: false; message: string; reason: "model-error" | "unparsed" | "stopped" };

export type DiffLine = { kind: "same" | "add" | "del"; text: string };

export type FileDiff = {
  path: ProposalPath;
  action: "add" | "replace" | "same" | "keep" | "blocked" | "append";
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

const FEEDBACK_LIMIT = 4000;

export type PreviousAttempt = {
  files: ScaffoldProposal["files"];
  fixtures: ScaffoldProposal["fixtures"];
};

/**
 * The model sees the puzzle alone unless this attempt was sent back.
 * Feedback and the rejected files and fixtures go ahead of the puzzle. The picture does not.
 */
export function scaffoldRequestText(puzzle: string, feedback: string, previous: PreviousAttempt | null): string {
  const note = feedback.trim();
  const files = previous?.files ?? [];
  const fixtures = previous?.fixtures ?? [];
  if (note === "" && files.length === 0 && fixtures.length === 0) return puzzle;
  const blocks = ["The previous attempt was not accepted."];
  if (note !== "") blocks.push(`What should change:\n${note}`);
  if (files.length > 0 || fixtures.length > 0) {
    const pieces = [
      ...files.map((file) => `----- ${file.path}\n${file.source}`),
      ...fixtures.map((fixture) => {
        const call = fixture.call ? `\ncall: ${fixture.call}` : "";
        return `----- fixture\npart: ${fixture.part}\nname: ${fixture.name}\ninput:\n${fixture.input}\nexpected: ${fixture.expected}${call}`;
      }),
    ];
    blocks.push(`Previous attempt:\n${pieces.join("\n\n")}`);
  }
  blocks.push("The puzzle follows.");
  blocks.push(puzzle);
  return blocks.join("\n\n");
}

/** Feedback and the rejected attempt from a scaffold retry. A picture on that attempt is dropped. */
export function scaffoldRetry(body: unknown): { feedback: string; previous: PreviousAttempt | null } {
  if (typeof body !== "object" || body === null) return { feedback: "", previous: null };
  const record = body as Record<string, unknown>;
  if (record.feedback !== undefined && typeof record.feedback !== "string") throw new Error("Feedback must be text.");
  const feedback = typeof record.feedback === "string" ? record.feedback.trim() : "";
  if (feedback.length > FEEDBACK_LIMIT) throw new Error("The feedback is too long.");
  const raw = record.previous;
  if (raw === undefined || raw === null) return { feedback, previous: null };
  if (typeof raw !== "object" || Array.isArray(raw)) throw new Error("The previous attempt is not a scaffold.");
  const attempt = { ...(raw as Record<string, unknown>) };
  delete attempt.picture;
  if (attempt.files !== undefined && !Array.isArray(attempt.files)) throw new Error("The scaffold has no files.");
  if (attempt.fixtures !== undefined && !Array.isArray(attempt.fixtures)) throw new Error("The scaffold has no fixtures.");
  const files = Array.isArray(attempt.files) ? attempt.files : [];
  const fixtures = Array.isArray(attempt.fixtures) ? attempt.fixtures : [];
  if (files.length === 0 && fixtures.length === 0) return { feedback, previous: null };
  const proposal = proposalFromClient({ files, fixtures });
  return { feedback, previous: { files: proposal.files, fixtures: proposal.fixtures } };
}

/** The shared instructions plus the one stage this chat is writing. */
export function stagePrompt(stage: ScaffoldStage): string {
  const heading = `## Stage: ${stage}`;
  const start = scaffoldPrompt.indexOf(heading);
  if (start < 0) throw new Error(`The scaffold prompt has no ${stage} stage.`);
  const shared = scaffoldPrompt.slice(0, scaffoldPrompt.search(/^## Stage: /m)).trimEnd();
  const rest = scaffoldPrompt.slice(start + heading.length);
  const next = rest.search(/^## Stage: /m);
  const body = (next < 0 ? rest : rest.slice(0, next)).trim();
  return `${shared}\n\n${body}\n`;
}

/**
 * Stubs, then the fixture chat and the drawing chat together, then the picture.
 * A stub failure stops the run. A later failure is reported and the other chats still finish.
 * The picture waits until the fixture chat and the drawing chat have both settled.
 * The picture chat writes a prompt. `imagine` then requests the still.
 * `stageSignal`, when set, aborts one chat. The parent signal still aborts every chat.
 */
export async function scaffoldStages(
  complete: ModelComplete,
  puzzle: string,
  signal: AbortSignal,
  onUpdate: (update: StageUpdate) => void,
  onStage: (result: StageResult) => void,
  stageSignal?: (stage: ScaffoldStage) => AbortSignal,
  imagine?: ImagineImage,
  stored = "",
): Promise<ScaffoldRun> {
  const forStage = (stage: ScaffoldStage) => stageSignal?.(stage) ?? signal;
  const stubsUser = stored === "" ? puzzle : `${stored}\n\n${puzzle}`;
  const stubs = await runStage(complete, "stubs", stubsUser, signal, forStage("stubs"), onUpdate, onStage);
  if (!stubs.ok) return { ok: false, message: stubs.message, reason: stubs.reason };

  const withStubs = stubContext(puzzle, stubs.proposal);
  const settled = await Promise.allSettled([
    runStage(complete, "tests", withStubs, signal, forStage("tests"), onUpdate, onStage),
    runStage(complete, "drawing", withStubs, signal, forStage("drawing"), onUpdate, onStage),
  ]);
  if (signal.aborted) throw abortError();

  let proposal = stubs.proposal;
  for (const item of settled) {
    if (item.status === "rejected") {
      if (signal.aborted || isAbort(item.reason)) throw item.reason instanceof Error ? item.reason : abortError();
      continue;
    }
    if (item.value.ok) proposal = mergeProposals(proposal, item.value.proposal);
  }

  const picture = await runStage(complete, "picture", puzzle, signal, forStage("picture"), onUpdate, onStage, imagine);
  if (picture.ok) proposal = mergeProposals(proposal, picture.proposal);
  return { ok: true, proposal };
}

export function proposalFromModel(text: string): ScaffoldProposal {
  return proposalFromClient(modelRecord(text));
}

/** Keep the one piece this stage was asked for. A full reply still yields only that piece. */
export function proposalForStage(text: string, stage: ScaffoldStage): ScaffoldProposal {
  const record = modelRecord(text);
  if (stage === "stubs") {
    const listed = Array.isArray(record.files) ? record.files : [];
    const wanted = listed.filter(
      (file) => isFileRecord(file) && (file.path === "Parse.hs" || file.path === "Solve.hs"),
    );
    if (!wanted.some((file) => isFileRecord(file) && file.path === "Parse.hs")) {
      throw new Error("The scaffold has no Parse.hs.");
    }
    if (!wanted.some((file) => isFileRecord(file) && file.path === "Solve.hs")) {
      throw new Error("The scaffold has no Solve.hs.");
    }
    const proposal = proposalFromClient({ files: wanted });
    const parse = proposal.files.find((file) => file.path === "Parse.hs");
    const solve = proposal.files.find((file) => file.path === "Solve.hs");
    if (!parse) throw new Error("The scaffold has no Parse.hs.");
    if (!solve) throw new Error("The scaffold has no Solve.hs.");
    return { files: [parse, solve], fixtures: [], picture: null };
  }
  if (stage === "tests") {
    if (!Array.isArray(record.fixtures)) throw new Error("The scaffold has no fixtures.");
    const proposal = proposalFromClient({ fixtures: record.fixtures });
    return { files: [], fixtures: proposal.fixtures, picture: null };
  }
  if (stage === "drawing") {
    const files = Array.isArray(record.files)
      ? record.files.filter((file) => isFileRecord(file) && file.path === "Draw.js")
      : [];
    if (files.length === 0) throw new Error("The scaffold has no Draw.js.");
    const proposal = proposalFromClient({ files });
    const draw = proposal.files.find((file) => file.path === "Draw.js");
    if (!draw) throw new Error("The scaffold has no Draw.js.");
    return { files: [draw], fixtures: [], picture: null };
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
    if (typeof record.picture !== "string") throw new Error("The picture must be an image.");
    picture = imageBytes(record.picture).toString("base64");
  }
  const fixturesGiven = Array.isArray(record.fixtures);
  if (files.length === 0 && !fixturesGiven && picture === null) {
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
    if (path === "Solve.hs" && stored) {
      const merged = mergedSolve(stored.source, next.source);
      if (merged === stored.source) {
        files.push({
          path,
          action: stored.source === next.source ? "same" : "keep",
          note: stored.source === next.source ? "Unchanged." : "Solve.hs is the human's file and is left as it is.",
          lines: [],
        });
      } else {
        files.push({
          path,
          action: "append",
          note: "New stubs are appended. The rest of Solve.hs stays.",
          lines: lineDiff(stored.source, merged),
        });
      }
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
          const existing = store.scaffoldFile(scope, "Solve.hs");
          const source = existing === null ? file.source : mergedSolve(existing.source, file.source);
          if (existing === null || source !== existing.source) {
            store.putScaffoldFile({ scope, path: "Solve.hs", role: "human", source });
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
      if (proposal.picture !== null) store.putPicture(scope, imageBytes(proposal.picture));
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
  store.transaction(() => {
    store.putScaffoldFile({ scope, path: "Solve.hs", role: "human", source });
    if (parseSource !== null) {
      store.putGeneratedScaffoldFile(scope, "Export.hs", exportSource(parseSource, source));
    }
  });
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
    raw = await complete({ system: stagePrompt(stage), user, signal }, (progress) => {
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

function stubContext(puzzle: string, stubs: ScaffoldProposal): string {
  const blocks = (["Parse.hs", "Solve.hs"] as const).flatMap((path) => {
    const file = stubs.files.find((item) => item.path === path);
    return file ? [`----- ${path}\n${file.source}`] : [];
  });
  return `${puzzle}\n\n${blocks.join("\n\n")}`;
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

function isFileRecord(value: unknown): value is { path: unknown } {
  return typeof value === "object" && value !== null && "path" in value;
}

function abortError(): Error {
  return new DOMException("The operation was aborted.", "AbortError");
}

function isAbort(error: unknown): boolean {
  return error instanceof Error && error.name === "AbortError";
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

const BINDING_LINE = /^([A-Za-z][A-Za-z0-9_']*)\b/;
const SKIP_BINDING = /^(?:module|import|data|type|newtype|class|instance|infix|infixl|infixr)\b|^\{-#/;

/** Top-level names in a Haskell module. Imports and declarations of types are not bindings. */
function bindingNames(source: string): Set<string> {
  const names = new Set<string>();
  for (const line of source.split("\n")) {
    if (SKIP_BINDING.test(line) || line.startsWith("--") || line.startsWith(" ") || line.startsWith("\t")) continue;
    const named = BINDING_LINE.exec(line);
    if (named) names.add(named[1]);
  }
  return names;
}

/** Binding blocks in `proposed` whose names are not already in `stored`. */
export function appendedStubs(stored: string, proposed: string): string {
  const have = bindingNames(stored);
  const blocks: string[] = [];
  let lines: string[] = [];
  let name: string | null = null;
  const flush = () => {
    if (name && !have.has(name)) {
      const text = lines.join("\n").trim();
      if (text !== "") blocks.push(text);
    }
    lines = [];
    name = null;
  };
  for (const line of proposed.split("\n")) {
    if (SKIP_BINDING.test(line)) {
      flush();
      continue;
    }
    const named = BINDING_LINE.exec(line);
    if (named && !line.startsWith(" ") && !line.startsWith("\t") && !line.startsWith("--")) {
      if (name !== named[1]) flush();
      name = named[1];
      lines.push(line);
      continue;
    }
    if (name) lines.push(line);
  }
  flush();
  return blocks.join("\n\n");
}

function extendExportList(source: string, names: Set<string>): string {
  if (names.size === 0) return source;
  return source.replace(
    /^(\s*module\s+[A-Za-z][A-Za-z0-9_'.]*\s*)\(([^)]*)\)/m,
    (match, head: string, list: string) => {
      const present = new Set(
        list
          .split(",")
          .map((item) => item.trim())
          .filter((item) => item !== ""),
      );
      const adding = [...names].filter((binding) => !present.has(binding));
      if (adding.length === 0) return match;
      const body = list.trim().replace(/,\s*$/, "");
      const prefix = body === "" ? "" : `${body}, `;
      return `${head}(${prefix}${adding.join(", ")})`;
    },
  );
}

/**
 * The human's Solve.hs plus stubs the proposal introduces.
 * A binding that is already there is left as it is.
 */
export function mergedSolve(stored: string, proposed: string): string {
  const extra = appendedStubs(stored, proposed);
  if (extra === "") return stored;
  const withExports = extendExportList(stored, bindingNames(extra));
  const base = withExports.endsWith("\n") ? withExports : `${withExports}\n`;
  return `${base}\n${extra.endsWith("\n") ? extra : `${extra}\n`}`;
}

/** Files already stored, shown to the stubs chat ahead of the puzzle. Empty when this day has none. */
export function storedStubText(parseSource: string | null, solveSource: string | null): string {
  const blocks: string[] = [];
  if (parseSource) blocks.push(`----- Parse.hs\n${parseSource}`);
  if (solveSource) blocks.push(`----- Solve.hs\n${solveSource}`);
  if (blocks.length === 0) return "";
  return `The day already has these files. Keep every Solve.hs binding that is already here, and add a stub for each new step.\n\n${blocks.join("\n\n")}`;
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
