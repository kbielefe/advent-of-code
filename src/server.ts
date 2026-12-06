import { SpanStatusCode, type Attributes } from "@opentelemetry/api";
import { createServer, type IncomingMessage, type Server, type ServerResponse } from "node:http";
import { readFile } from "node:fs/promises";
import { extname, join, normalize, sep } from "node:path";
import { fileURLToPath } from "node:url";
import { compileBench, prepareBench } from "./bench";
import { isQuietWrite, readSource, sourcePath, watchDayFiles, writeDaySource, type DayFileName } from "./day-files";
import { helperCalls } from "./helper-tests";
import { isFixtureExpression, saveParse, saveSolve } from "./scaffold-accept";
import { nextRequestWait, nodeTransport, PuzzleClient, unlocksAt, type DownloadResult, type HttpGet } from "./download";
import { adjacent, defaultDay, isEventDay } from "./events";
import { runStdin } from "../public/wasm-run.js";
import {
  puzzleText,
  scaffoldPart2,
  scaffoldPicture,
  scaffoldStages,
  solveParts,
  writePart2Stage,
  writeScaffoldStage,
  type ScaffoldStage,
} from "./scaffold-accept";
import { xaiImagine, xaiModel, type ImagineImage, type ModelComplete } from "./scaffold-model";
import { recordGuess } from "./guess-http";
import { runPointfree, type PointfreeResult } from "./pointfree";
import { partArticle } from "./puzzle-html";
import { listScratches, removeScratch, saveScratch } from "./scratch-http";
import { scaffoldScope, type Guess, type Part, type Store } from "./store";
import { withSpan } from "./telemetry";
import { defaultVizDir, visualizationUrl } from "./viz-hook";

const MAX_BODY = 4096;
const MAX_SOURCE = 1_000_000;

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
  "/tally.js": "tally.js",
  "/highlight.js": "highlight.js",
  "/scratch.js": "scratch.js",
  "/wasm-run.js": "wasm-run.js",
  "/duration.js": "duration.js",
  "/snow.js": "snow.js",
  "/favicon.svg": "favicon.svg",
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
  /** Part 2 is stored, and Solve.hs still needs a part2 binding or part 2 fixtures. */
  canAddPart2: boolean;
  prev: { year: number; day: number } | null;
  next: { year: number; day: number } | null;
  throttle: { remainingMs: number; retryAt: string; timeLeft: string } | null;
  /** Workshop URL of a hand-written visualization, or null when that day has none. */
  visualization: string | null;
};

export type ScaffoldView = {
  parser: string;
  parts: { part: Part; stub: string }[];
  fixtures: { part: Part; name: string; input: string; expected: string; call?: string }[];
  /** The whole Solve.hs module when the day is stored as scaffold files. Null for the older per-part stubs. */
  solve: string | null;
};

export type BenchCompile = (input: {
  parser: string;
  stub: string;
  binding?: "part1" | "part2";
  calls?: string[];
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
  /** Directory of hand-written `viz/<year>/<day>.js` modules. */
  vizDir?: string;
  /** Directory of `year/day/Solve.hs` and `Parse.hs`. When set, those files are the editor. */
  daysRoot?: string;
  /** Converts one expression. Tests inject this. The default runs pointfree in the image. */
  pointfree?: (source: string) => Promise<PointfreeResult> | PointfreeResult;
};

export function createApp(options: AppOptions): Server {
  const now = options.now ?? (() => new Date());
  const client = new PuzzleClient(options.store, options.http ?? nodeTransport(), now);
  const publicDir = options.publicDir ?? fileURLToPath(new URL("../public/", import.meta.url));
  const wasiDir = fileURLToPath(new URL("../node_modules/@bjorn3/browser_wasi_shim/dist/", import.meta.url));
  const answerWasm = fileURLToPath(new URL("../haskell/answer/Answer.wasm", import.meta.url));
  const vizDir = options.vizDir ?? defaultVizDir;
  const compile: BenchCompile =
    options.compile ??
    (async (input) => compileBench(input.parser, input.stub, undefined, input.binding ?? "part1", input.calls ?? []));
  const modelFromKey = options.modelFromKey ?? ((apiKey: string) => xaiModel({ apiKey, model: process.env.XAI_MODEL }));
  const imagineFromKey = options.imagineFromKey ?? ((apiKey: string) => xaiImagine({ apiKey }));
  let compiling = false;
  const liveStops = new Map<string, Map<ScaffoldStage, AbortController>>();
  const daysRoot = options.daysRoot ?? null;
  const pointfree = options.pointfree ?? runPointfree;
  const watchers = new Set<ServerResponse>();
  const publishWatch = (event: { year: number; day: number; file: DayFileName; empty?: boolean }) => {
    const data = `data: ${JSON.stringify(event)}\n\n`;
    for (const watcher of watchers) watcher.write(data);
  };
  const openWatch = (req: IncomingMessage, res: ServerResponse) => {
    res.writeHead(200, {
      "content-type": "text/event-stream",
      "cache-control": "no-cache",
      connection: "keep-alive",
    });
    res.write(": ok\n\n");
    watchers.add(res);
    req.on("close", () => watchers.delete(res));
  };
  if (daysRoot) {
    materializeDays(options.store, daysRoot);
    const timers = new Map<string, ReturnType<typeof setTimeout>>();
    watchDayFiles(daysRoot, (change) => {
      const path = sourcePath(daysRoot, change.year, change.day, change.file);
      if (isQuietWrite(path)) return;
      const key = `${change.year}/${change.day}/${change.file}`;
      const pending = timers.get(key);
      if (pending) clearTimeout(pending);
      timers.set(
        key,
        setTimeout(() => {
          timers.delete(key);
          const source = readSource(path);
          const empty = source === null || source.trim() === "";
          if (!empty && source !== null) adoptDayFile(options.store, change.year, change.day, change.file, source);
          publishWatch({ ...change, empty });
        }, 300),
      );
    });
  }

  return createServer((req, res) => {
    void handle(req, res, options.store, client, now, publicDir, wasiDir, answerWasm, vizDir, compile, options.model, modelFromKey, options.imagine, imagineFromKey, gate, liveStops, daysRoot, openWatch, pointfree).catch((error: unknown) => {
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
  vizDir: string,
  compile: BenchCompile,
  model: ModelComplete | undefined,
  modelFromKey: (apiKey: string) => ModelComplete,
  imagine: ImagineImage | undefined,
  imagineFromKey: (apiKey: string) => ImagineImage,
  gate: () => { taken: boolean; release: () => void },
  liveStops: Map<string, Map<ScaffoldStage, AbortController>>,
  daysRoot: string | null,
  openWatch: (req: IncomingMessage, res: ServerResponse) => void,
  pointfree: (source: string) => Promise<PointfreeResult> | PointfreeResult,
): Promise<void> {
  const url = new URL(req.url ?? "/", "http://127.0.0.1");
  if (req.method === "GET" && url.pathname === "/api/watch") {
    openWatch(req, res);
    return;
  }
  if (req.method === "GET" && url.pathname === "/api/day") {
    sendJson(res, 200, dayState(store, now(), queryDay(url, now()), vizDir));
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
      const binding = part === 2 ? "part2" : "part1";
      if (solveFile) {
        const posted = field(body, "source");
        const diskSolve = daysRoot ? readSource(sourcePath(daysRoot, when.year, when.day, "Solve.hs")) : null;
        source = diskSolve !== null ? diskSolve : typeof posted === "string" ? posted : solveFile.source;
        if (source !== solveFile.source) {
          const saved = saveSolve(store, when.year, when.day, source);
          if (!saved.ok) {
            sendJson(res, 200, { ok: false, reason: "compile", output: saved.message });
            return;
          }
        }
        const postedParser = field(body, "parser");
        const diskParser = daysRoot ? readSource(sourcePath(daysRoot, when.year, when.day, "Parse.hs")) : null;
        const storedParser = store.scaffoldFile(scope, "Parse.hs")?.source ?? "";
        if (diskParser !== null) parser = diskParser;
        else if (typeof postedParser === "string") parser = postedParser;
        else parser = storedParser;
        if (parser !== storedParser) {
          const savedParser = saveParse(store, when.year, when.day, parser);
          if (!savedParser.ok) {
            sendJson(res, 200, { ok: false, reason: "compile", output: savedParser.message });
            return;
          }
        }
      } else {
        const posted = field(body, "stub");
        if (typeof posted !== "string") throw new Error("The stub must be text.");
        if (store.stub(when.year, when.day, part) === null) {
          sendJson(res, 400, { ok: false, message: "This day has no scaffold." });
          return;
        }
        store.putStub(when.year, when.day, part, posted);
        const postedParser = field(body, "parser");
        if (typeof postedParser === "string") {
          const savedParser = saveParse(store, when.year, when.day, postedParser);
          if (!savedParser.ok) {
            sendJson(res, 200, { ok: false, reason: "compile", output: savedParser.message });
            return;
          }
        }
        parser = store.parser(when.year, when.day) ?? "";
        source = posted;
      }
      const calls = readCalls(body);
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
  if (req.method === "POST" && url.pathname === "/api/pointfree") {
    const body = await readJson(req, 16_384);
    const source = field(body, "source");
    if (typeof source !== "string") throw new Error("An expression is required.");
    sendJson(res, 200, await pointfree(source));
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/helpers") {
    const held = gate();
    if (!held.taken) {
      sendJson(res, 200, { ok: false, reason: "busy" });
      await readJson(req).catch(() => undefined);
      return;
    }
    try {
      const body = await readJson(req);
      const when = bodyDay(body);
      const part = field(body, "part");
      if (part !== 1 && part !== 2) throw new Error("part must be 1 or 2");
      sendJson(res, 200, await populateHelpers(store, compile, daysRoot, when.year, when.day, part));
    } finally {
      held.release();
    }
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold") {
    const body = await readJson(req, MAX_SOURCE);
    await serveScaffold(res, store, bodyDay(body), now(), model, modelFromKey, imagine, imagineFromKey, liveStops, daysRoot);
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold/picture") {
    const body = await readJson(req);
    await servePicture(res, store, bodyDay(body), now(), model, modelFromKey, imagine, imagineFromKey);
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold/part2") {
    const body = await readJson(req);
    await servePart2(res, store, bodyDay(body), now(), model, modelFromKey, liveStops, daysRoot);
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
    const saved = saveSolve(store, when.year, when.day, source);
    if (saved.ok) mirrorDay(store, daysRoot, when.year, when.day);
    sendJson(res, 200, saved);
    return;
  }
  if (req.method === "POST" && url.pathname === "/api/scaffold/parse") {
    const body = await readJson(req, MAX_SOURCE);
    const when = bodyDay(body);
    const source = field(body, "source");
    if (typeof source !== "string") throw new Error("Parse.hs must be text.");
    const saved = saveParse(store, when.year, when.day, source);
    if (saved.ok) mirrorDay(store, daysRoot, when.year, when.day);
    sendJson(res, 200, saved);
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
  const vizName = vizRequestName(url.pathname);
  if (req.method === "GET" && vizName) {
    await sendFile(res, vizDir, vizName);
    return;
  }
  if (req.method === "GET" && STATIC[url.pathname]) {
    await sendFile(res, publicDir, STATIC[url.pathname]);
    return;
  }
  sendJson(res, 404, { ok: false, message: "Not found." });
}

export function dayState(store: Store, now: Date, when: { year: number; day: number }, vizDir = defaultVizDir): DayState {
  if (!isEventDay(when.year, when.day)) {
    throw new Error("That day is not in a listed event.");
  }
  const opensAt = unlocksAt(when.year, when.day);
  const locked = now.getTime() < Date.parse(opensAt);
  const part1 = store.page(when.year, when.day, 1)?.text ?? null;
  const part2 = store.page(when.year, when.day, 2)?.text ?? null;
  const input = store.inputs(when.year, when.day).find((row) => row.kind === "official")?.body ?? null;
  const picture = store.picture(scaffoldScope(when.year, when.day));
  const scaffold = scaffoldView(store, when.year, when.day);
  const solveSource = scaffold?.solve ?? "";
  const listed = solveSource.trim() === "" ? [] : solveParts(solveSource);
  const part2Article = part2 === null ? null : partArticle(part2, 2);
  const hasPart2Fixture = scaffold?.fixtures.some((fixture) => fixture.part === 2) ?? false;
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
    scaffold,
    canDownloadPart1: !locked && part1 === null,
    canDownloadPart2: !locked && part1 !== null && part2 === null,
    canDownloadInput: !locked && input === null,
    canAddPart2: !locked && part2Article !== null && listed.includes(1) && (!listed.includes(2) || !hasPart2Fixture),
    prev: adjacent(when.year, when.day, -1),
    next: adjacent(when.year, when.day, 1),
    throttle: nextRequestWait(store.retryAt(), now),
    visualization: visualizationUrl(when.year, when.day, vizDir),
  };
}

/** `2026/2.js` for `/viz/2026/2.js`. Anything else is not a visualization. */
export function vizRequestName(pathname: string): string | null {
  const match = /^\/viz\/(\d{4})\/(\d{1,2})\.js$/.exec(pathname);
  if (!match) return null;
  const year = Number(match[1]);
  const day = Number(match[2]);
  if (day < 1 || day > 25) return null;
  return `${year}/${day}.js`;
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
  liveStops: Map<string, Map<ScaffoldStage, AbortController>>,
  daysRoot: string | null,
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
        puzzleText(part1, part2),
        client.signal,
        (progress) => {
          write("update", progress);
        },
        (stage) => {
          if (!stage.ok) {
            write("stage", { ok: false, stage: stage.stage, message: stage.message });
            return;
          }
          try {
            writeScaffoldStage(store, when.year, when.day, stage.stage, stage.proposal);
            mirrorDay(store, daysRoot, when.year, when.day);
          } catch (error) {
            const message = error instanceof Error ? error.message : "The scaffold was not stored.";
            write("stage", { ok: false, stage: stage.stage, message });
            return;
          }
          if (stage.stage === "picture") {
            write("stage", { ok: true, stage: stage.stage, picture: stage.proposal.picture });
            return;
          }
          write("stage", { ok: true, stage: stage.stage });
        },
        (stage) => stops.signal(stage, client.signal),
        pictureOf,
        {
          solveEdited: store.scaffoldFile(scope, "Solve.hs")?.edited === true,
          parserEdited: store.scaffoldFile(scope, "Parse.hs")?.edited === true,
        },
      );
      finish("stored");
      span.setAttribute("scaffold.file_count", finished.proposal.files.length);
      span.setAttribute("scaffold.fixture_count", finished.proposal.fixtures.length);
      write("result", { ok: true });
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

/** Append part2 and part 2 fixtures. Parser, picture, and part 1 stay. */
async function servePart2(
  res: ServerResponse,
  store: Store,
  when: { year: number; day: number },
  now: Date,
  model: ModelComplete | undefined,
  modelFromKey: (apiKey: string) => ModelComplete,
  liveStops: Map<string, Map<ScaffoldStage, AbortController>>,
  daysRoot: string | null,
): Promise<void> {
  await withSpan("scaffold.part2", { "aoc.year": when.year, "aoc.day": when.day }, async (span) => {
    const finish = (outcome: string, message?: string) => {
      span.setAttribute("scaffold.outcome", outcome);
      if (message) span.setStatus({ code: SpanStatusCode.ERROR, message });
    };
    if (now.getTime() < Date.parse(unlocksAt(when.year, when.day))) {
      finish("locked");
      sendJson(res, 200, { ok: false, message: "This day is still locked." });
      return;
    }
    const part2 = store.page(when.year, when.day, 2)?.text ?? null;
    const article = part2 === null ? null : partArticle(part2, 2);
    if (part2 === null) {
      finish("no-page");
      sendJson(res, 200, { ok: false, message: "Download part 2 before adding it." });
      return;
    }
    if (article === null) {
      finish("no-part2");
      sendJson(res, 200, { ok: false, message: "The stored page has no part 2." });
      return;
    }
    const scope = scaffoldScope(when.year, when.day);
    const solve = store.scaffoldFile(scope, "Solve.hs");
    if (!solve || solve.source.trim() === "") {
      finish("no-scaffold");
      sendJson(res, 200, { ok: false, message: "Scaffold this day before adding part 2." });
      return;
    }
    const needsSolve = !solveParts(solve.source).includes(2);
    const needsTests = !store.scaffoldFixtures(scope).some((fixture) => fixture.part === 2);
    if (!needsSolve && !needsTests) {
      finish("stored");
      sendJson(res, 200, { ok: true });
      return;
    }
    const complete = scaffoldModel(store, model, modelFromKey);
    if (!complete) {
      finish("no-key");
      sendJson(res, 200, { ok: false, reason: "no-key", message: "The xAI key is not set." });
      return;
    }
    const client = new AbortController();
    const write = startScaffoldStream(res, client);
    res.on("close", () => {
      if (!res.writableEnded) client.abort();
    });
    const stops = beginStageStops(liveStops, scope);
    try {
      await scaffoldPart2(
        complete,
        article,
        client.signal,
        (progress) => {
          write("update", progress);
        },
        (stage) => {
          if (!stage.ok) {
            write("stage", { ok: false, stage: stage.stage, message: stage.message });
            return;
          }
          try {
            writePart2Stage(store, when.year, when.day, stage.stage, stage.proposal);
            mirrorDay(store, daysRoot, when.year, when.day);
          } catch (error) {
            const message = error instanceof Error ? error.message : "The scaffold was not stored.";
            write("stage", { ok: false, stage: stage.stage, message });
            return;
          }
          write("stage", { ok: true, stage: stage.stage });
        },
        (stage) => stops.signal(stage, client.signal),
        { solve: needsSolve, tests: true },
      );
      finish("stored");
      write("result", { ok: true });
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
  return value === "solve" || value === "parser" || value === "tests" || value === "picture";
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
      try {
        writeScaffoldStage(store, when.year, when.day, "picture", finished.proposal);
      } catch (error) {
        const message = error instanceof Error ? error.message : "The picture was not stored.";
        finish("refused", message);
        write("result", { ok: false, message });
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

function readCalls(body: unknown): string[] {
  const value = field(body, "calls");
  if (value === undefined) return [];
  if (!Array.isArray(value)) throw new Error("A fixture call must be one expression.");
  return value.map((call) => {
    if (!isFixtureExpression(typeof call === "string" ? call : "")) throw new Error("A fixture call must be one expression.");
    return call;
  });
}

function mirrorDay(store: Store, daysRoot: string | null, year: number, day: number): void {
  if (!daysRoot) return;
  const scope = scaffoldScope(year, day);
  for (const file of ["Solve.hs", "Parse.hs"] as const) {
    const stored = store.scaffoldFile(scope, file);
    if (!stored) continue;
    writeDaySource(sourcePath(daysRoot, year, day, file), stored.source);
  }
}

function materializeDays(store: Store, daysRoot: string): void {
  for (const scope of store.scaffoldScopes()) {
    const match = /^(\d+)\/(\d+)$/.exec(scope);
    if (!match?.[1] || !match[2]) continue;
    const year = Number(match[1]);
    const day = Number(match[2]);
    for (const file of ["Solve.hs", "Parse.hs"] as const) {
      const path = sourcePath(daysRoot, year, day, file);
      const disk = readSource(path);
      const stored = store.scaffoldFile(scope, file);
      if (disk === null) {
        if (stored) writeDaySource(path, stored.source);
        continue;
      }
      if (stored && disk !== stored.source) adoptDayFile(store, year, day, file, disk);
    }
  }
}

function adoptDayFile(store: Store, year: number, day: number, file: DayFileName, source: string): void {
  if (file === "Solve.hs") saveSolve(store, year, day, source);
  else saveParse(store, year, day, source);
}

function daySource(store: Store, daysRoot: string | null, year: number, day: number, file: DayFileName): string | null {
  if (daysRoot) {
    const disk = readSource(sourcePath(daysRoot, year, day, file));
    if (disk !== null) return disk;
  }
  return store.scaffoldFile(scaffoldScope(year, day), file)?.source ?? null;
}

async function populateHelpers(
  store: Store,
  compile: BenchCompile,
  daysRoot: string | null,
  year: number,
  day: number,
  part: Part,
): Promise<
  | { ok: true; added: { name: string; call: string; expected: string }[]; skipped: { call: string; message: string }[] }
  | { ok: false; reason?: string; message?: string; output?: string }
> {
  const scope = scaffoldScope(year, day);
  const solve = daySource(store, daysRoot, year, day, "Solve.hs");
  const parser = daySource(store, daysRoot, year, day, "Parse.hs");
  if (!solve || !parser) return { ok: false, message: "This day has no scaffold." };
  const existing = store.scaffoldFixtures(scope).filter((fixture) => fixture.part === part);
  const planned = helperCalls(
    solve,
    [parser],
    existing.map((fixture) => fixture.call ?? "").filter((call) => call !== ""),
  );
  if (planned.length === 0) return { ok: true, added: [], skipped: [] };
  const binding = part === 2 ? "part2" : "part1";
  const usable = await compileCallable(compile, parser, solve, binding, planned.map((item) => item.call));
  if (!usable.ok) return { ok: false, reason: "compile", output: usable.output };
  const names = new Set(existing.map((fixture) => fixture.name));
  const added: { name: string; call: string; expected: string }[] = [];
  const skipped: { call: string; message: string }[] = [...usable.skipped];
  for (let index = 0; index < usable.calls.length; index += 1) {
    const call = usable.calls[index] ?? "";
    const run = await runStdin(usable.wasm, `${index}\n`);
    if (!run.ok) {
      skipped.push({ call, message: run.stderr.trim() || "The helper did not run." });
      continue;
    }
    let name = call;
    while (names.has(name)) name = `${name} again`;
    names.add(name);
    const expected = run.stdout.trimEnd();
    store.putScaffoldFixture({ scope, part, name, input: "", expected, call });
    added.push({ name, call, expected });
  }
  return { ok: true, added, skipped };
}

async function compileCallable(
  compile: BenchCompile,
  parser: string,
  solve: string,
  binding: "part1" | "part2",
  calls: string[],
): Promise<
  | { ok: true; wasm: Buffer; calls: string[]; skipped: { call: string; message: string }[] }
  | { ok: false; output: string }
> {
  const batch = await compile({ parser, stub: solve, binding, calls });
  if (batch.ok) return { ok: true, wasm: batch.wasm, calls, skipped: [] };
  if (calls.length === 1) return { ok: false, output: batch.output };
  const kept: string[] = [];
  const skipped: { call: string; message: string }[] = [];
  for (const call of calls) {
    const one = await compile({ parser, stub: solve, binding, calls: [call] });
    if (one.ok) kept.push(call);
    else skipped.push({ call, message: one.output });
  }
  if (kept.length === 0) return { ok: false, output: batch.output };
  const again = await compile({ parser, stub: solve, binding, calls: kept });
  if (!again.ok) return { ok: false, output: again.output };
  return { ok: true, wasm: again.wasm, calls: kept, skipped };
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
