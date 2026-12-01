import { SpanStatusCode, type Attributes } from "@opentelemetry/api";
import { createServer, type IncomingMessage, type Server, type ServerResponse } from "node:http";
import { readFile } from "node:fs/promises";
import { extname, join, normalize, sep } from "node:path";
import { fileURLToPath } from "node:url";
import { compileBench, prepareBench, type BenchCall } from "./bench";
import { nextRequestWait, nodeTransport, PuzzleClient, unlocksAt, type DownloadResult, type HttpGet } from "./download";
import { adjacent, defaultDay, isEventDay } from "./events";
import {
  acceptScaffold,
  diffScaffold,
  proposalFromClient,
  puzzleText,
  saveSolve,
  scaffoldPicture,
  scaffoldRequestText,
  scaffoldRetry,
  scaffoldStages,
  solveParts,
  storedStubText,
  type ScaffoldProposal,
  type ScaffoldStage,
} from "./scaffold-accept";
import { xaiImagine, xaiModel, type ImagineImage, type ModelComplete } from "./scaffold-model";
import { recordGuess } from "./guess-http";
import { partArticle } from "./puzzle-html";
import { listScratches, removeScratch, saveScratch } from "./scratch-http";
import { scaffoldScope, type Guess, type Part, type Store } from "./store";
import { withSpan } from "./telemetry";

const MAX_BODY = 4096;
const MAX_SOURCE = 1_000_000;
const MAX_SCAFFOLD = 4_000_000;

const STATIC: Record<string, string> = {
  "/": "index.html",
  "/index.html": "index.html",
  "/app.css": "app.css",
  "/app.js": "app.js",
  "/haskell": "haskell.html",
  "/haskell.html": "haskell.html",
  "/haskell.js": "haskell.js",
  "/bench.js": "bench.js",
  "/guesses.js": "guesses.js",
  "/highlight.js": "highlight.js",
  "/scratch.js": "scratch.js",
  "/wasm-run.js": "wasm-run.js",
  "/snow.js": "snow.js",
  "/favicon.svg": "favicon.svg",
  "/grid": "grid.html",
  "/grid.html": "grid.html",
  "/grid.js": "grid.js",
  "/grid-demo.js": "grid-demo.js",
  "/scenario-placeholder.jpg": "scenario-placeholder.jpg",
};

const TYPES: Record<string, string> = {
  ".html": "text/html; charset=utf-8",
  ".css": "text/css; charset=utf-8",
  ".js": "text/javascript; charset=utf-8",
  ".wasm": "application/wasm",
  ".svg": "image/svg+xml",
  ".jpg": "image/jpeg",
};

export type DayState = {
  year: number;
  day: number;
  now: string;
  unlocksAt: string;
  locked: boolean;
  part1: string | null;
  part2: string | null;
  /** Sanitized day article, or null when the stored page has no day-desc article. */
  part1Html: string | null;
  part2Html: string | null;
  input: string | null;
  scratches: { name: string; body: string }[];
  guesses: Guess[];
  picture: string | null;
  scaffold: ScaffoldView | null;
  canDownloadPart1: boolean;
  canDownloadPart2: boolean;
  canDownloadInput: boolean;
  prev: { year: number; day: number } | null;
  next: { year: number; day: number } | null;
  throttle: { remainingMs: number; retryAt: string; timeLeft: string } | null;
};

export type ScaffoldView = {
  parser: string;
  parts: { part: Part; stub: string }[];
  fixtures: { part: Part; name: string; input: string; expected: string; call?: string }[];
  /** The whole Solve.hs module when the day is stored as scaffold files. Null for the older per-part stubs. */
  solve: string | null;
  /** Stored Draw.js, or null when this day has no visualization yet. */
  drawing: string | null;
};

export type BenchCompile = (input: {
  parser: string;
  stub: string;
  binding?: "answer" | "part2";
  calls?: BenchCall[];
}) => Promise<{ ok: true; wasm: Buffer } | { ok: false; output: string }>;

export type AppOptions = {
  store: Store;
  http?: HttpGet;
  now?: () => Date;
  publicDir?: string;
  compile?: BenchCompile;
  /** Injected model. When set, the stored xAI key is not read. */
  model?: ModelComplete;
  /** Used when `model` is omitted and a key is stored. Built per scaffold request. */
  modelFromKey?: (apiKey: string) => ModelComplete;
  /** Injected image request. When set, the stored xAI key is not read for the still. */
  imagine?: ImagineImage;
  /** Used when `imagine` is omitted and a key is stored. Built per picture request. */
  imagineFromKey?: (apiKey: string) => ImagineImage;
};

export function createApp(options: AppOptions): Server {
  const now = options.now ?? (() => new Date());
  const client = new PuzzleClient(options.store, options.http ?? nodeTransport(), now);
  const publicDir = options.publicDir ?? fileURLToPath(new URL("../public/", import.meta.url));
  const wasiDir = fileURLToPath(new URL("../node_modules/@bjorn3/browser_wasi_shim/dist/", import.meta.url));
  const answerWasm = fileURLToPath(new URL("../haskell/answer/Answer.wasm", import.meta.url));
  const compile =
    options.compile ??
    (async (input: { parser: string; stub: string; binding?: "answer" | "part2"; calls?: BenchCall[] }) =>
      compileBench(input.parser, input.stub, undefined, input.binding ?? "answer", input.calls ?? []));
  const modelFromKey = options.modelFromKey ?? ((apiKey: string) => xaiModel({ apiKey, model: process.env.XAI_MODEL }));
  const imagineFromKey = options.imagineFromKey ?? ((apiKey: string) => xaiImagine({ apiKey }));
  let compiling = false;
  const liveStops = new Map<string, Map<ScaffoldStage, AbortController>>();

  return createServer((req, res) => {
    void handle(req, res, options.store, client, now, publicDir, wasiDir, answerWasm, compile, options.model, modelFromKey, options.imagine, imagineFromKey, gate, liveStops).catch((error: unknown) => {
      const message = error instanceof Error ? error.message : "The request failed.";
      sendJson(res, 400, { ok: false, message });
    });
  });

  function gate(): { taken: boolean; release: () => void } {
    if (compiling) return { taken: false, release: () => {} };
    compiling = true;
    return {
      taken: true,
      release: () => {
        compiling = false;
      },
    };
  }
}

async function handle(
  req: IncomingMessage,
  res: ServerResponse,
  store: Store,
  client: PuzzleClient,
  now: () => Date,
  publicDir: string,
  wasiDir: string,
  answerWasm: string,
  compile: BenchCompile,
  model: ModelComplete | undefined,
  modelFromKey: (apiKey: string) => ModelComplete,
  imagine: ImagineImage | undefined,
  imagineFromKey: (apiKey: string) => ImagineImage,
  gate: () => { taken: boolean; release: () => void },
  liveStops: Map<string, Map<ScaffoldStage, AbortController>>,
): Promise<void> {
  const url = new URL(req.url ?? "/", "http://127.0.0.1");
  if (req.method === "GET" && url.pathname === "/api/day") {
    sendJson(res, 200, dayState(store, now(), queryDay(url, now())));
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/stub") {
    const body = await readJson(req, MAX_SOURCE);
    const when = bodyDay(body);
    const part = field(body, "part");
    const source = field(body, "source");
    if (part !== 1 && part !== 2) throw new Error("part must be 1 or 2");
    if (typeof source !== "string") throw new Error("The stub must be text.");
    if (store.stub(when.year, when.day, part) === null) {
      sendJson(res, 400, { ok: false, message: "This day has no scaffold." });
      return;
    }
    store.putStub(when.year, when.day, part, source);
    sendJson(res, 200, { ok: true });
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/run") {
    const held = gate();
    if (!held.taken) {
      sendJson(res, 200, { ok: false, reason: "busy" });
      await readJson(req, MAX_SOURCE).catch(() => undefined);
      return;
    }
    try {
      const body = await readJson(req, MAX_SOURCE);
      const when = bodyDay(body);
      const part = field(body, "part");
      if (part !== 1 && part !== 2) throw new Error("part must be 1 or 2");
      const scope = scaffoldScope(when.year, when.day);
      const solveFile = store.scaffoldFile(scope, "Solve.hs");
      let parser: string;
      let source: string;
      let binding: "answer" | "part2" = "answer";
      if (solveFile) {
        const posted = field(body, "source");
        if (typeof posted !== "string") throw new Error("Solve.hs must be text.");
        const saved = saveSolve(store, when.year, when.day, posted);
        if (!saved.ok) {
          sendJson(res, 200, { ok: false, reason: "compile", output: saved.message });
          return;
        }
        parser = store.scaffoldFile(scope, "Parse.hs")?.source ?? "";
        source = posted;
        binding = part === 2 ? "part2" : "answer";
      } else {
        const posted = field(body, "stub");
        if (typeof posted !== "string") throw new Error("The stub must be text.");
        if (store.stub(when.year, when.day, part) === null) {
          sendJson(res, 400, { ok: false, message: "This day has no scaffold." });
          return;
        }
        store.putStub(when.year, when.day, part, posted);
        parser = store.parser(when.year, when.day) ?? "";
        source = posted;
      }
      const calls = solveFile ? benchCalls(store, scope, part) : [];
      const prepared = prepareBench(parser, source, binding, calls);
      if (!prepared.ok) {
        sendJson(res, 200, { ok: false, reason: "compile", output: prepared.output });
        return;
      }
      const compiled = await compile({ parser, stub: source, binding, calls });
      if (!compiled.ok) {
        sendJson(res, 200, { ok: false, reason: "compile", output: compiled.output });
        return;
      }
      sendJson(res, 200, { ok: true, wasm: compiled.wasm.toString("base64") });
    } finally {
      held.release();
    }
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold") {
    const body = await readJson(req, MAX_SOURCE);
    const retry = scaffoldRetry(body);
    await serveScaffold(res, store, bodyDay(body), now(), model, modelFromKey, imagine, imagineFromKey, retry, liveStops);
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold/picture") {
    const body = await readJson(req);
    await servePicture(res, store, bodyDay(body), now(), model, modelFromKey, imagine, imagineFromKey);
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold/stop") {
    const body = await readJson(req);
    const when = bodyDay(body);
    const stage = field(body, "stage");
    if (!isScaffoldStage(stage)) throw new Error("That stage cannot be stopped.");
    liveStops.get(scaffoldScope(when.year, when.day))?.get(stage)?.abort();
    sendJson(res, 200, { ok: true });
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold/solve") {
    const body = await readJson(req, MAX_SOURCE);
    const when = bodyDay(body);
    const source = field(body, "source");
    if (typeof source !== "string") throw new Error("Solve.hs must be text.");
    sendJson(res, 200, saveSolve(store, when.year, when.day, source));
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold/accept") {
    const body = await readJson(req, MAX_SCAFFOLD);
    const when = bodyDay(body);
    let proposal: ScaffoldProposal;
    try {
      proposal = proposalFromClient(field(body, "proposal"));
    } catch (error) {
      const message = error instanceof Error ? error.message : "The model did not return a scaffold.";
      sendJson(res, 200, { ok: false, message });
      return;
    }
    sendJson(res, 200, await accept(store, when.year, when.day, proposal));
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/session") {
    const body = await readJson(req);
    const sessionId = field(body, "sessionId");
    if (typeof sessionId !== "string") {
      sendJson(res, 400, { ok: false, message: "session id must be the hex value of the session cookie" });
      return;
    }
    store.setSessionId(sessionId);
    sendJson(res, 200, { ok: true });
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/guess") {
    const body = await readJson(req);
    const when = bodyDay(body);
    const part = field(body, "part");
    if (part !== 1 && part !== 2) throw new Error("part must be 1 or 2");
    const answer = field(body, "answer");
    const verdict = field(body, "verdict");
    if (typeof answer !== "string") throw new Error("An answer must be text.");
    if (typeof verdict !== "string") throw new Error("A verdict must be correct, incorrect, high, or low.");
    sendJson(
      res,
      200,
      recordGuess(store, now().toISOString(), { year: when.year, day: when.day, part, answer, verdict }),
    );
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scratch") {
    const body = await readJson(req, MAX_SOURCE);
    const when = bodyDay(body);
    sendJson(
      res,
      200,
      saveScratch(store, { year: when.year, day: when.day, name: field(body, "name"), body: field(body, "body") }),
    );
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scratch/remove") {
    const body = await readJson(req);
    const when = bodyDay(body);
    sendJson(res, 200, removeScratch(store, { year: when.year, day: when.day, name: field(body, "name") }));
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/xai-key") {
    const body = await readJson(req);
    const apiKey = field(body, "apiKey");
    if (typeof apiKey !== "string") {
      sendJson(res, 400, { ok: false, message: "The xAI key was refused." });
      return;
    }
    store.setApiKey(apiKey);
    sendJson(res, 200, { ok: true });
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/download") {
    const body = await readJson(req);
    const when = bodyDay(body);
    const target = field(body, "target");
    if (!isEventDay(when.year, when.day)) {
      sendJson(res, 400, { ok: false, message: "That day is not in a listed event." });
      return;
    }
    const result = await download(client, when.year, when.day, target, field(body, "part"));
    sendJson(res, 200, result);
    return;
  }
  if (req.method === "GET" && url.pathname.startsWith("/wasi/")) {
    const name = url.pathname.slice("/wasi/".length);
    if (!/^[a-z0-9_]+\.js$/.test(name)) {
      sendJson(res, 404, { ok: false, message: "Not found." });
      return;
    }
    await sendFile(res, wasiDir, name);
    return;
  }
  if (req.method === "GET" && url.pathname === "/answer.wasm") {
    await sendFile(res, answerWasm, "");
    return;
  }
  if (req.method === "GET" && STATIC[url.pathname]) {
    await sendFile(res, publicDir, STATIC[url.pathname]);
    return;
  }
  sendJson(res, 404, { ok: false, message: "Not found." });
}

export function dayState(store: Store, now: Date, when: { year: number; day: number }): DayState {
  if (!isEventDay(when.year, when.day)) {
    throw new Error("That day is not in a listed event.");
  }
  const opensAt = unlocksAt(when.year, when.day);
  const locked = now.getTime() < Date.parse(opensAt);
  const part1 = store.page(when.year, when.day, 1)?.text ?? null;
  const part2 = store.page(when.year, when.day, 2)?.text ?? null;
  const input = store.inputs(when.year, when.day).find((row) => row.kind === "official")?.body ?? null;
  const picture = store.picture(scaffoldScope(when.year, when.day));
  return {
    year: when.year,
    day: when.day,
    now: now.toISOString(),
    unlocksAt: opensAt,
    locked,
    part1,
    part2,
    part1Html: part1 === null ? null : partArticle(part1, 1),
    part2Html: part2 === null ? null : partArticle(part2, 2),
    input,
    scratches: listScratches(store, when.year, when.day),
    guesses: [...store.guesses(when.year, when.day, 1), ...store.guesses(when.year, when.day, 2)],
    picture: picture ? picture.bytes.toString("base64") : null,
    scaffold: scaffoldView(store, when.year, when.day),
    canDownloadPart1: !locked && part1 === null,
    canDownloadPart2: !locked && part1 !== null && part2 === null,
    canDownloadInput: !locked && input === null,
    prev: adjacent(when.year, when.day, -1),
    next: adjacent(when.year, when.day, 1),
    throttle: nextRequestWait(store.retryAt(), now),
  };
}

async function download(
  client: PuzzleClient,
  year: number,
  day: number,
  target: unknown,
  part: unknown,
): Promise<DownloadResult> {
  const attributes: Attributes = {
    "aoc.year": year,
    "aoc.day": day,
    "download.target": target === "page" || target === "input" ? target : "unknown",
  };
  if (part === 1 || part === 2) attributes["download.part"] = part;
  return withSpan("download", attributes, async (span) => {
    let result: DownloadResult;
    if (target === "input") result = await client.downloadInput(year, day);
    else if (target === "page") {
      if (part !== 1 && part !== 2) throw new Error("part must be 1 or 2");
      result = await client.downloadPage(year, day, part);
    } else {
      throw new Error("target must be page or input");
    }
    span.setAttribute("download.outcome", result.ok ? "ok" : result.reason);
    if (!result.ok && result.reason === "http") span.setAttribute("http.response.status_code", result.status);
    return result;
  });
}

async function accept(
  store: Store,
  year: number,
  day: number,
  proposal: ScaffoldProposal,
): Promise<{ ok: true } | { ok: false; message: string }> {
  return withSpan("scaffold.accept", { "aoc.year": year, "aoc.day": day }, async (span) => {
    const result = acceptScaffold(store, year, day, proposal);
    span.setAttribute("scaffold.outcome", result.ok ? "written" : "refused");
    return result;
  });
}

function queryDay(url: URL, now: Date): { year: number; day: number } {
  const year = url.searchParams.get("year");
  const day = url.searchParams.get("day");
  if (year === null && day === null) return defaultDay(now);
  return parseDay(year, day);
}

function bodyDay(body: unknown): { year: number; day: number } {
  return parseDay(field(body, "year"), field(body, "day"));
}

function parseDay(year: unknown, day: unknown): { year: number; day: number } {
  const parsedYear = typeof year === "number" ? year : Number(year);
  const parsedDay = typeof day === "number" ? day : Number(day);
  if (!isEventDay(parsedYear, parsedDay)) throw new Error("That day is not in a listed event.");
  return { year: parsedYear, day: parsedDay };
}

function field(body: unknown, key: string): unknown {
  if (typeof body !== "object" || body === null || !(key in body)) return undefined;
  return (body as Record<string, unknown>)[key];
}

async function serveScaffold(
  res: ServerResponse,
  store: Store,
  when: { year: number; day: number },
  now: Date,
  model: ModelComplete | undefined,
  modelFromKey: (apiKey: string) => ModelComplete,
  imagine: ImagineImage | undefined,
  imagineFromKey: (apiKey: string) => ImagineImage,
  retry: ReturnType<typeof scaffoldRetry>,
  liveStops: Map<string, Map<ScaffoldStage, AbortController>>,
): Promise<void> {
  await withSpan("scaffold", { "aoc.year": when.year, "aoc.day": when.day }, async (span) => {
    const finish = (outcome: string, message?: string) => {
      span.setAttribute("scaffold.outcome", outcome);
      if (message) span.setStatus({ code: SpanStatusCode.ERROR, message });
    };
    if (now.getTime() < Date.parse(unlocksAt(when.year, when.day))) {
      finish("locked");
      sendJson(res, 200, { ok: false, message: "This day is still locked." });
      return;
    }
    const part1 = store.page(when.year, when.day, 1)?.text ?? null;
    if (part1 === null) {
      finish("no-page");
      sendJson(res, 200, { ok: false, message: "Download the page before scaffolding." });
      return;
    }
    const complete = scaffoldModel(store, model, modelFromKey);
    if (!complete) {
      finish("no-key");
      sendJson(res, 200, { ok: false, reason: "no-key", message: "The xAI key is not set." });
      return;
    }
    const pictureOf = scaffoldImagine(store, imagine, imagineFromKey);
    const part2 = store.page(when.year, when.day, 2)?.text ?? null;
    span.setAttribute("scaffold.part2", part2 !== null);
    const client = new AbortController();
    const write = startScaffoldStream(res, client);
    res.on("close", () => {
      if (!res.writableEnded) client.abort();
    });
    const scope = scaffoldScope(when.year, when.day);
    const stops = beginStageStops(liveStops, scope);
    try {
      const finished = await scaffoldStages(
        complete,
        scaffoldRequestText(puzzleText(part1, part2), retry.feedback, retry.previous),
        client.signal,
        (progress) => {
          write("update", progress);
        },
        (stage) => {
          if (!stage.ok) {
            write("stage", { ok: false, stage: stage.stage, message: stage.message });
            return;
          }
          if (stage.stage === "picture" && !storePicture(store, when.year, when.day, stage.proposal.picture)) {
            write("stage", { ok: false, stage: "picture", message: "The picture was not stored." });
            return;
          }
          write("stage", {
            ok: true,
            stage: stage.stage,
            proposal: stage.proposal,
            diff: diffScaffold(store, scope, stage.proposal),
          });
        },
        (stage) => stops.signal(stage, client.signal),
        pictureOf,
        storedStubText(
          store.scaffoldFile(scope, "Parse.hs")?.source ?? null,
          store.scaffoldFile(scope, "Solve.hs")?.source ?? null,
        ),
      );
      if (!finished.ok) {
        finish(finished.reason, finished.reason === "stopped" ? undefined : finished.message);
        write("result", { ok: false, message: finished.message });
        endStream(res);
        return;
      }
      finish("proposed");
      span.setAttribute("scaffold.file_count", finished.proposal.files.length);
      span.setAttribute("scaffold.fixture_count", finished.proposal.fixtures.length);
      write("result", {
        ok: true,
        proposal: finished.proposal,
        diff: diffScaffold(store, scope, finished.proposal),
      });
      endStream(res);
    } catch (error) {
      if (client.signal.aborted || res.writableEnded) {
        finish("client-closed");
        endStream(res);
        return;
      }
      const message = error instanceof Error ? error.message : "The model request failed.";
      finish("model-error", message);
      write("result", { ok: false, message });
      endStream(res);
    } finally {
      stops.close();
    }
  });
}

function isScaffoldStage(value: unknown): value is ScaffoldStage {
  return value === "stubs" || value === "tests" || value === "drawing" || value === "picture";
}

/** One abort controller per stage of this request. A later request for the same day replaces the map. */
function beginStageStops(live: Map<string, Map<ScaffoldStage, AbortController>>, scope: string): {
  signal: (stage: ScaffoldStage, parent: AbortSignal) => AbortSignal;
  close: () => void;
} {
  const stages = new Map<ScaffoldStage, AbortController>();
  live.set(scope, stages);
  return {
    signal(stage, parent) {
      const local = new AbortController();
      stages.set(stage, local);
      return AbortSignal.any([parent, local.signal]);
    },
    close() {
      if (live.get(scope) === stages) live.delete(scope);
    },
  };
}

async function servePicture(
  res: ServerResponse,
  store: Store,
  when: { year: number; day: number },
  now: Date,
  model: ModelComplete | undefined,
  modelFromKey: (apiKey: string) => ModelComplete,
  imagine: ImagineImage | undefined,
  imagineFromKey: (apiKey: string) => ImagineImage,
): Promise<void> {
  await withSpan("scaffold.picture", { "aoc.year": when.year, "aoc.day": when.day }, async (span) => {
    const finish = (outcome: string, message?: string) => {
      span.setAttribute("scaffold.outcome", outcome);
      if (message) span.setStatus({ code: SpanStatusCode.ERROR, message });
    };
    if (now.getTime() < Date.parse(unlocksAt(when.year, when.day))) {
      finish("locked");
      sendJson(res, 200, { ok: false, message: "This day is still locked." });
      return;
    }
    const part1 = store.page(when.year, when.day, 1)?.text ?? null;
    if (part1 === null) {
      finish("no-page");
      sendJson(res, 200, { ok: false, message: "Download the page before scaffolding." });
      return;
    }
    const complete = scaffoldModel(store, model, modelFromKey);
    if (!complete) {
      finish("no-key");
      sendJson(res, 200, { ok: false, reason: "no-key", message: "The xAI key is not set." });
      return;
    }
    const pictureOf = scaffoldImagine(store, imagine, imagineFromKey);
    const part2 = store.page(when.year, when.day, 2)?.text ?? null;
    const client = new AbortController();
    const write = startScaffoldStream(res, client);
    res.on("close", () => {
      if (!res.writableEnded) client.abort();
    });
    try {
      const finished = await scaffoldPicture(
        complete,
        puzzleText(part1, part2),
        client.signal,
        (progress) => {
          write("update", progress);
        },
        pictureOf,
      );
      if (!finished.ok) {
        finish(finished.reason, finished.message);
        write("result", { ok: false, message: finished.message });
        endStream(res);
        return;
      }
      if (!storePicture(store, when.year, when.day, finished.proposal.picture)) {
        finish("refused", "The picture was not stored.");
        write("result", { ok: false, message: "The picture was not stored." });
        endStream(res);
        return;
      }
      finish("stored");
      write("result", { ok: true, picture: finished.proposal.picture });
      endStream(res);
    } catch (error) {
      if (client.signal.aborted || res.writableEnded) {
        finish("client-closed");
        endStream(res);
        return;
      }
      const message = error instanceof Error ? error.message : "The model request failed.";
      finish("model-error", message);
      write("result", { ok: false, message });
      endStream(res);
    }
  });
}

/** Store one generated still. Other scaffold files stay as they are. */
function storePicture(store: Store, year: number, day: number, picture: string | null): boolean {
  if (picture === null || picture.trim() === "") return false;
  const stored = acceptScaffold(store, year, day, { files: [], fixtures: [], picture });
  return stored.ok;
}

function endStream(res: ServerResponse): void {
  if (res.writableEnded || res.destroyed) return;
  try {
    res.end();
  } catch {
    // The browser already went away.
  }
}

function startScaffoldStream(res: ServerResponse, client: AbortController): (event: string, data: unknown) => void {
  res.writeHead(200, {
    "content-type": "text/event-stream; charset=utf-8",
    "cache-control": "no-cache, no-transform",
    "x-accel-buffering": "no",
    "x-content-type-options": "nosniff",
  });
  res.socket?.setNoDelay(true);
  return (event, data) => {
    if (res.writableEnded || res.destroyed) return;
    try {
      res.write(`event: ${event}\ndata: ${JSON.stringify(data)}\n\n`);
    } catch {
      client.abort();
    }
  };
}

function scaffoldModel(
  store: Store,
  model: ModelComplete | undefined,
  modelFromKey: (apiKey: string) => ModelComplete,
): ModelComplete | undefined {
  if (model) return model;
  const apiKey = store.apiKey();
  if (apiKey === null) return undefined;
  return modelFromKey(apiKey);
}

function scaffoldImagine(
  store: Store,
  imagine: ImagineImage | undefined,
  imagineFromKey: (apiKey: string) => ImagineImage,
): ImagineImage | undefined {
  if (imagine) return imagine;
  const apiKey = store.apiKey();
  if (apiKey === null) return undefined;
  return imagineFromKey(apiKey);
}

function benchCalls(store: Store, scope: string, part: Part): BenchCall[] {
  const calls: BenchCall[] = [];
  for (const fixture of store.scaffoldFixtures(scope)) {
    if (fixture.part === part && fixture.call) calls.push({ name: fixture.name, call: fixture.call });
  }
  return calls;
}

function scaffoldView(store: Store, year: number, day: number): ScaffoldView | null {
  const scope = scaffoldScope(year, day);
  const parse = store.scaffoldFile(scope, "Parse.hs");
  const solve = store.scaffoldFile(scope, "Solve.hs");
  if (parse || solve) {
    const source = solve?.source ?? "";
    const listed = solveParts(source);
    const parts = (listed.length > 0 ? listed : [1 as const]).map((part) => ({ part, stub: source }));
    return {
      parser: parse?.source ?? "",
      solve: source,
      drawing: store.scaffoldFile(scope, "Draw.js")?.source ?? null,
      parts,
      fixtures: store.scaffoldFixtures(scope).map((fixture) => ({
        part: fixture.part,
        name: fixture.name,
        input: fixture.input,
        expected: fixture.expected,
        ...(fixture.call ? { call: fixture.call } : {}),
      })),
    };
  }
  const parts = store.stubs(year, day).map((stub) => ({ part: stub.part, stub: stub.source }));
  if (parts.length === 0) return null;
  return {
    parser: store.parser(year, day) ?? "",
    solve: null,
    drawing: null,
    parts,
    fixtures: store.fixtures(year, day).map((fixture) => ({
      part: fixture.part,
      name: fixture.name,
      input: fixture.input,
      expected: fixture.expected,
    })),
  };
}

async function readJson(req: IncomingMessage, limit = MAX_BODY): Promise<unknown> {
  const chunks: Buffer[] = [];
  let size = 0;
  for await (const chunk of req) {
    const buffer = Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk);
    size += buffer.length;
    if (size > limit) throw new Error("The request body is too large.");
    chunks.push(buffer);
  }
  const text = Buffer.concat(chunks).toString("utf8");
  if (text.trim() === "") return {};
  try {
    return JSON.parse(text) as unknown;
  } catch {
    throw new Error("The request body is not JSON.");
  }
}

async function sendFile(res: ServerResponse, publicDir: string, name: string): Promise<void> {
  const root = normalize(publicDir);
  const file = name === "" ? root : normalize(join(publicDir, name));
  if (file !== root && !file.startsWith(root.endsWith(sep) ? root : root + sep)) {
    sendJson(res, 404, { ok: false, message: "Not found." });
    return;
  }
  let body: Buffer;
  try {
    body = await readFile(file);
  } catch (error) {
    const code = error instanceof Error && "code" in error ? error.code : undefined;
    if (code === "ENOENT") {
      sendJson(res, 404, { ok: false, message: "Not found." });
      return;
    }
    throw error;
  }
  res.writeHead(200, {
    "content-type": TYPES[extname(file)] ?? "application/octet-stream",
    "cache-control": "no-store",
    "x-content-type-options": "nosniff",
  });
  res.end(body);
}

function sendJson(res: ServerResponse, status: number, body: unknown): void {
  const payload = JSON.stringify(body);
  res.writeHead(status, {
    "content-type": "application/json; charset=utf-8",
    "cache-control": "no-store",
    "content-length": Buffer.byteLength(payload),
    "x-content-type-options": "nosniff",
  });
  res.end(payload);
}
