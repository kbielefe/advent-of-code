import { createServer, type IncomingMessage, type Server, type ServerResponse } from "node:http";
import { readFile } from "node:fs/promises";
import { extname, join, normalize, sep } from "node:path";
import { fileURLToPath } from "node:url";
import { nextRequestWait, nodeTransport, PuzzleClient, unlocksAt, type DownloadResult, type HttpGet } from "./download";
import { adjacent, defaultDay, isEventDay } from "./events";
import { type Store } from "./store";

const MAX_BODY = 4096;

const STATIC: Record<string, string> = {
  "/": "index.html",
  "/index.html": "index.html",
  "/app.css": "app.css",
  "/app.js": "app.js",
  "/haskell": "haskell.html",
  "/haskell.html": "haskell.html",
  "/haskell.js": "haskell.js",
  "/snow.js": "snow.js",
  "/grid": "grid.html",
  "/grid.html": "grid.html",
  "/grid.js": "grid.js",
  "/grid-demo.js": "grid-demo.js",
};

const TYPES: Record<string, string> = {
  ".html": "text/html; charset=utf-8",
  ".css": "text/css; charset=utf-8",
  ".js": "text/javascript; charset=utf-8",
  ".wasm": "application/wasm",
};

export type DayState = {
  year: number;
  day: number;
  now: string;
  unlocksAt: string;
  locked: boolean;
  part1: string | null;
  part2: string | null;
  input: string | null;
  canDownloadPart1: boolean;
  canDownloadPart2: boolean;
  canDownloadInput: boolean;
  prev: { year: number; day: number } | null;
  next: { year: number; day: number } | null;
  throttle: { remainingMs: number; retryAt: string; timeLeft: string } | null;
};

export type AppOptions = {
  store: Store;
  http?: HttpGet;
  now?: () => Date;
  publicDir?: string;
};

export function createApp(options: AppOptions): Server {
  const now = options.now ?? (() => new Date());
  const client = new PuzzleClient(options.store, options.http ?? nodeTransport(), now);
  const publicDir = options.publicDir ?? fileURLToPath(new URL("../public/", import.meta.url));
  const wasiDir = fileURLToPath(new URL("../node_modules/@bjorn3/browser_wasi_shim/dist/", import.meta.url));
  const answerWasm = fileURLToPath(new URL("../haskell/answer/Answer.wasm", import.meta.url));

  return createServer((req, res) => {
    void handle(req, res, options.store, client, now, publicDir, wasiDir, answerWasm).catch((error: unknown) => {
      const message = error instanceof Error ? error.message : "The request failed.";
      sendJson(res, 400, { ok: false, message });
    });
  });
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
): Promise<void> {
  const url = new URL(req.url ?? "/", "http://127.0.0.1");
  if (req.method === "GET" && url.pathname === "/api/day") {
    sendJson(res, 200, dayState(store, now(), queryDay(url, now())));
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
  return {
    year: when.year,
    day: when.day,
    now: now.toISOString(),
    unlocksAt: opensAt,
    locked,
    part1,
    part2,
    input,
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
  if (target === "input") return client.downloadInput(year, day);
  if (target === "page") {
    if (part !== 1 && part !== 2) throw new Error("part must be 1 or 2");
    return client.downloadPage(year, day, part);
  }
  throw new Error("target must be page or input");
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

async function readJson(req: IncomingMessage): Promise<unknown> {
  const chunks: Buffer[] = [];
  let size = 0;
  for await (const chunk of req) {
    const buffer = Buffer.isBuffer(chunk) ? chunk : Buffer.from(chunk);
    size += buffer.length;
    if (size > MAX_BODY) throw new Error("The request body is too large.");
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
