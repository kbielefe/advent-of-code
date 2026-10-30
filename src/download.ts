import { type Part, type Store } from "./store";

/** Names Karl and this tool. adventofcode.com asks for both. */
export const USER_AGENT =
  "advent-of-code (https://github.com/kbielefe/advent-of-code) by Karl Bielefeldt <karl.bielefeldt@gmail.com>";

/**
 * No local timer between requests. A 429 or a rate-limit header can name a wait.
 * Nothing is retried by itself. The 15-minute figure belongs to the leaderboard API, which this client does not call.
 */
export type HttpResponse = {
  status: number;
  body: string;
  headers?: Record<string, string>;
};

export type AdventHeaders = {
  userAgent: string;
  cookie: string;
};

/** GET only. The client never asks this function to follow a redirect or use another method. */
export type HttpGet = (url: string, headers: AdventHeaders) => Promise<HttpResponse>;

export type FetchLike = (
  url: string,
  init: {
    method: "GET";
    redirect: "manual";
    headers: { "User-Agent": string; Cookie: string };
  },
) => Promise<{ status: number; text(): Promise<string>; headers?: { get(name: string): string | null } }>;

export type DownloadResult =
  | { ok: true; text: string }
  | { ok: false; reason: "locked"; unlocksAt: string }
  | { ok: false; reason: "cached" }
  | { ok: false; reason: "part-2-needs-part-1" }
  | { ok: false; reason: "no-session" }
  | { ok: false; reason: "throttled"; remainingMs: number; retryAt: string; timeLeft: string }
  | { ok: false; reason: "http"; status: number }
  | { ok: false; reason: "network"; message: string };

export class RequestNotAllowed extends Error {
  constructor(message: string) {
    super(message);
    this.name = "RequestNotAllowed";
  }
}

type Target = { kind: "page"; part: Part } | { kind: "input" };

const PAGE_PATH = /^\/([1-9]\d*)\/day\/([1-9]\d*)$/;
const INPUT_PATH = /^\/([1-9]\d*)\/day\/([1-9]\d*)\/input$/;

/**
 * The only allowed calls are GET https://adventofcode.com/YEAR/day/DAY
 * and GET https://adventofcode.com/YEAR/day/DAY/input.
 */
export function assertAllowedRequest(method: string, url: string): void {
  if (method !== "GET") throw new RequestNotAllowed(`refused method ${method}`);

  let parsed: URL;
  try {
    parsed = new URL(url);
  } catch {
    throw new RequestNotAllowed(`refused URL ${url}`);
  }

  if (parsed.protocol !== "https:" || parsed.hostname !== "adventofcode.com") {
    throw new RequestNotAllowed(`refused host ${parsed.protocol}//${parsed.host}`);
  }
  if (parsed.port !== "" || parsed.username !== "" || parsed.password !== "" || parsed.search !== "" || parsed.hash !== "") {
    throw new RequestNotAllowed(`refused URL ${url}`);
  }
  const match = PAGE_PATH.exec(parsed.pathname) ?? INPUT_PATH.exec(parsed.pathname);
  if (!match) throw new RequestNotAllowed(`refused path ${parsed.pathname}`);
  const year = Number(match[1]);
  const day = Number(match[2]);
  if (year < 2015 || day > 31) throw new RequestNotAllowed(`refused path ${parsed.pathname}`);
}

export function puzzleUrl(year: number, day: number, target: "page" | "input"): string {
  assertPuzzleDay(year, day);
  const path = target === "page" ? `/${year}/day/${day}` : `/${year}/day/${day}/input`;
  const url = `https://adventofcode.com${path}`;
  assertAllowedRequest("GET", url);
  return url;
}

/** Production transport. Redirects are not followed, so a 3xx cannot wander off the two allowed paths. */
export function nodeTransport(fetchImpl: FetchLike = globalThis.fetch): HttpGet {
  return async (url, headers) => {
    assertAllowedRequest("GET", url);
    const response = await fetchImpl(url, {
      method: "GET",
      redirect: "manual",
      headers: {
        "User-Agent": headers.userAgent,
        Cookie: headers.cookie,
      },
    });
    return { status: response.status, body: await response.text(), headers: rateLimitHeaders(response.headers) };
  };
}

export class PuzzleClient {
  constructor(
    private readonly store: Store,
    private readonly http: HttpGet,
    private readonly now: () => Date = () => new Date(),
  ) {}

  /** Human action: GET the puzzle page once for this part. */
  async downloadPage(year: number, day: number, part: Part): Promise<DownloadResult> {
    assertPart(part);
    return this.download(year, day, { kind: "page", part });
  }

  /** Human action: GET the official input once. */
  downloadInput(year: number, day: number): Promise<DownloadResult> {
    return this.download(year, day, { kind: "input" });
  }

  private async download(year: number, day: number, target: Target): Promise<DownloadResult> {
    const ready = this.prepare(year, day, target);
    if ("ok" in ready) return ready;

    assertAllowedRequest("GET", ready.url);
    const fetchedAt = this.now().toISOString();
    this.store.setLastRequestAt(fetchedAt);

    let response: HttpResponse;
    try {
      response = await this.http(ready.url, {
        userAgent: USER_AGENT,
        cookie: `session=${ready.sessionId}`,
      });
    } catch (error) {
      const message = error instanceof Error ? error.message : "request failed";
      return { ok: false, reason: "network", message };
    }

    if (response.status !== 200) {
      this.rememberServerWait(response.headers);
      const limited = this.throttle();
      if (limited) return limited;
      return { ok: false, reason: "http", status: response.status };
    }

    this.store.clearRetryAt();
    if (target.kind === "page") {
      this.store.putPage({ year, day, part: target.part, text: response.body, fetchedAt });
    } else {
      this.store.putOfficialInput(year, day, response.body);
    }
    return { ok: true, text: response.body };
  }

  private prepare(year: number, day: number, target: Target): DownloadResult | { url: string; sessionId: string } {
    assertPuzzleDay(year, day);

    if (this.alreadyHave(year, day, target)) return { ok: false, reason: "cached" };

    const opensAt = unlocksAt(year, day);
    if (this.now().getTime() < Date.parse(opensAt)) {
      return { ok: false, reason: "locked", unlocksAt: opensAt };
    }

    if (target.kind === "page" && target.part === 2 && this.store.page(year, day, 1) === null) {
      return { ok: false, reason: "part-2-needs-part-1" };
    }

    // A click inside the floor must not ask for a cookie, because no request will be sent.
    const limited = this.throttle();
    if (limited) return limited;

    const sessionId = this.store.sessionId();
    if (sessionId === null) return { ok: false, reason: "no-session" };

    return { url: puzzleUrl(year, day, target.kind), sessionId };
  }

  private alreadyHave(year: number, day: number, target: Target): boolean {
    if (target.kind === "page") return this.store.page(year, day, target.part) !== null;
    return this.store.inputs(year, day).some((input) => input.kind === "official");
  }

  /** Keep the later deadline. A second 429 must not shorten a wait the server already asked for. */
  private rememberServerWait(headers: Record<string, string> | undefined): void {
    const retryAt = serverRetryAt(headers, this.now());
    if (retryAt === null) return;
    const existing = this.store.retryAt();
    if (existing !== null && Date.parse(existing) > Date.parse(retryAt)) return;
    this.store.setRetryAt(retryAt);
  }

  private throttle(): DownloadResult | null {
    const wait = nextRequestWait(this.store.retryAt(), this.now());
    if (!wait) return null;
    return { ok: false, reason: "throttled", ...wait };
  }
}

/** Wait only until the instant the server named. A past instant is not a wait. */
export function nextRequestWait(
  retryAt: string | null,
  now: Date,
): { remainingMs: number; retryAt: string; timeLeft: string } | null {
  if (retryAt === null) return null;
  const retryMs = Date.parse(retryAt);
  if (Number.isNaN(retryMs)) throw new Error(`stored retry time is not a timestamp: ${retryAt}`);
  const remainingMs = retryMs - now.getTime();
  if (remainingMs <= 0) return null;
  return {
    remainingMs,
    retryAt: new Date(retryMs).toISOString(),
    timeLeft: formatTimeLeft(remainingMs),
  };
}

const RATE_LIMIT_HEADER_NAMES = ["retry-after", "ratelimit"];

function rateLimitHeaders(headers: { get(name: string): string | null } | undefined): Record<string, string> {
  const out: Record<string, string> = {};
  if (!headers) return out;
  for (const name of RATE_LIMIT_HEADER_NAMES) {
    const value = headers.get(name);
    if (value) out[name] = value;
  }
  return out;
}

/**
 * The instant this client may send again, from Retry-After or from a RateLimit policy whose remaining count is 0.
 * Retry-After is a delay in seconds or an HTTP date. RateLimit `t` is seconds until that policy's window resets.
 */
export function serverRetryAt(headers: Record<string, string> | undefined, now: Date): string | null {
  if (!headers) return null;
  const times: number[] = [];
  const retryAfter = headerValue(headers, "retry-after");
  if (retryAfter !== undefined) {
    const ms = parseRetryAfter(retryAfter, now);
    if (ms !== null) times.push(ms);
  }
  const rateLimit = headerValue(headers, "ratelimit");
  if (rateLimit !== undefined) {
    const ms = parseSpentRateLimit(rateLimit, now);
    if (ms !== null) times.push(ms);
  }
  if (times.length === 0) return null;
  const retryMs = Math.max(...times);
  if (retryMs <= now.getTime()) return null;
  return new Date(retryMs).toISOString();
}

function headerValue(headers: Record<string, string>, name: string): string | undefined {
  for (const [key, value] of Object.entries(headers)) {
    if (key.toLowerCase() === name) return value;
  }
  return undefined;
}

function parseRetryAfter(value: string, now: Date): number | null {
  const text = value.trim();
  if (/^\d+$/.test(text)) {
    const seconds = Number(text);
    if (seconds === 0) return null;
    return now.getTime() + seconds * 1000;
  }
  const date = Date.parse(text);
  if (Number.isNaN(date)) return null;
  return date;
}

/** `t` is a wait only when that policy's remaining count is 0. A policy with requests left is not a wait. */
function parseSpentRateLimit(value: string, now: Date): number | null {
  let latest: number | null = null;
  for (const policy of splitRateLimitPolicies(value)) {
    const remaining = /(?:^|[;,])\s*r\s*=\s*(\d+)/i.exec(policy);
    if (!remaining || Number(remaining[1]) > 0) continue;
    const reset = /(?:^|[;,])\s*t\s*=\s*(\d+)/i.exec(policy);
    if (!reset) continue;
    const seconds = Number(reset[1]);
    if (seconds === 0) continue;
    const ms = now.getTime() + seconds * 1000;
    if (latest === null || ms > latest) latest = ms;
  }
  return latest;
}

function splitRateLimitPolicies(value: string): string[] {
  const parts: string[] = [];
  let current = "";
  let quoted = false;
  for (const char of value) {
    if (char === '"') {
      quoted = !quoted;
      current += char;
      continue;
    }
    if (char === "," && !quoted) {
      parts.push(current);
      current = "";
      continue;
    }
    current += char;
  }
  parts.push(current);
  return parts;
}

/** Unlock is 05:00 UTC on that December day. The month index is 11. */
export function unlocksAt(year: number, day: number): string {
  assertPuzzleDay(year, day);
  return new Date(Date.UTC(year, 11, day, 5, 0, 0, 0)).toISOString();
}

function assertPuzzleDay(year: number, day: number): void {
  if (!Number.isInteger(year) || year < 2015) {
    throw new Error(`year must be an integer from 2015, got ${year}`);
  }
  // December has 31 days. Event length is data, so this is not capped at 25.
  if (!Number.isInteger(day) || day < 1 || day > 31) {
    throw new Error(`day must be a December day from 1 to 31, got ${day}`);
  }
}

function assertPart(part: number): asserts part is Part {
  if (part !== 1 && part !== 2) throw new Error(`part must be 1 or 2, got ${part}`);
}

function formatTimeLeft(remainingMs: number): string {
  const totalSeconds = Math.ceil(remainingMs / 1000);
  const minutes = Math.floor(totalSeconds / 60);
  const seconds = totalSeconds % 60;
  if (minutes === 0) return unit(seconds, "second");
  if (seconds === 0) return unit(minutes, "minute");
  return `${unit(minutes, "minute")} ${unit(seconds, "second")}`;
}

function unit(count: number, word: string): string {
  return `${count} ${word}${count === 1 ? "" : "s"}`;
}
