import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import {
  PuzzleClient,
  RequestNotAllowed,
  USER_AGENT,
  assertAllowedRequest,
  nodeTransport,
  puzzleUrl,
  type AdventHeaders,
  type FetchLike,
  type HttpGet,
  type HttpResponse,
} from "./download";
import { databaseFileName, openStore, type Store } from "./store";

const SESSION = "abc123";
const UNLOCK = "2025-12-03T05:00:00.000Z";

describe("puzzle download", () => {
  test("sends no request before 05:00 UTC on that December day", async () => {
    const http = recorder();
    await withStore(async (store) => {
      store.setSessionId(SESSION);
      const client = new PuzzleClient(store, http.get, () => new Date("2025-12-03T04:59:59.999Z"));
      expect(await client.downloadPage(2025, 3, 1)).toEqual({ ok: false, reason: "locked", unlocksAt: UNLOCK });
      expect(await client.downloadInput(2025, 3)).toEqual({ ok: false, reason: "locked", unlocksAt: UNLOCK });
      expect(store.lastRequestAt()).toBeNull();
      expect(store.page(2025, 3, 1)).toBeNull();
    });
    expect(http.calls).toEqual([]);
  });

  test("downloads a part page once the day is unlocked", async () => {
    const http = recorder(async () => ({ status: 200, body: "<article>part one</article>" }));
    await withStore(async (store) => {
      store.setSessionId(`  ${SESSION}\n`);
      const client = new PuzzleClient(store, http.get, () => new Date(UNLOCK));
      expect(await client.downloadPage(2025, 3, 1)).toEqual({ ok: true, text: "<article>part one</article>" });
      expect(store.page(2025, 3, 1)).toEqual({
        year: 2025,
        day: 3,
        part: 1,
        text: "<article>part one</article>",
        fetchedAt: UNLOCK,
      });
    });
    expect(http.calls).toEqual([
      {
        url: "https://adventofcode.com/2025/day/3",
        headers: { userAgent: USER_AGENT, cookie: `session=${SESSION}` },
      },
    ]);
  });

  test("downloads part 2 from the same path only after part 1 is stored", async () => {
    const http = recorder(async () => ({ status: 200, body: "<article>both parts</article>" }));
    let now = Date.parse(UNLOCK);
    await withStore(async (store) => {
      store.setSessionId(SESSION);
      const client = new PuzzleClient(store, http.get, () => new Date(now));
      expect(await client.downloadPage(2025, 3, 2)).toEqual({ ok: false, reason: "part-2-needs-part-1" });
      expect(await client.downloadPage(2025, 3, 1)).toMatchObject({ ok: true });
      now += 60_000;
      expect(await client.downloadPage(2025, 3, 2)).toMatchObject({ ok: false, reason: "throttled" });
      now += 15 * 60 * 1000;
      expect(await client.downloadPage(2025, 3, 2)).toEqual({ ok: true, text: "<article>both parts</article>" });
      expect(store.page(2025, 3, 2)?.part).toBe(2);
    });
    expect(http.calls.map((call) => call.url)).toEqual([
      "https://adventofcode.com/2025/day/3",
      "https://adventofcode.com/2025/day/3",
    ]);
  });

  test("downloads the official input once", async () => {
    const http = recorder(async () => ({ status: 200, body: "10\n20\n" }));
    await withStore(async (store) => {
      store.setSessionId(SESSION);
      const client = new PuzzleClient(store, http.get, () => new Date(UNLOCK));
      expect(await client.downloadInput(2025, 3)).toEqual({ ok: true, text: "10\n20\n" });
      expect(store.inputs(2025, 3)).toEqual([
        { year: 2025, day: 3, kind: "official", name: null, body: "10\n20\n" },
      ]);
    });
    expect(http.calls.map((call) => call.url)).toEqual(["https://adventofcode.com/2025/day/3/input"]);
  });

  test("does not fetch a stored page or input again", async () => {
    const http = recorder(async (url) => ({ status: 200, body: url.endsWith("/input") ? "10\n" : "<article></article>" }));
    let now = Date.parse(UNLOCK);
    await withStore(async (store) => {
      store.setSessionId(SESSION);
      const client = new PuzzleClient(store, http.get, () => new Date(now));
      expect(await client.downloadPage(2025, 3, 1)).toMatchObject({ ok: true });
      now += 15 * 60 * 1000;
      expect(await client.downloadInput(2025, 3)).toMatchObject({ ok: true });
      now += 15 * 60 * 1000;
      expect(await client.downloadPage(2025, 3, 1)).toEqual({ ok: false, reason: "cached" });
      expect(await client.downloadInput(2025, 3)).toEqual({ ok: false, reason: "cached" });
      expect(store.lastRequestAt()).toBe(new Date(Date.parse(UNLOCK) + 15 * 60 * 1000).toISOString());
    });
    expect(http.calls).toHaveLength(2);
  });

  test("refuses a second request inside 15 minutes, including after a failure, and reports the time left", async () => {
    const http = recorder(async () => ({ status: 500, body: "nope" }));
    let now = Date.parse(UNLOCK);
    await withStore(async (store) => {
      store.setSessionId(SESSION);
      const client = new PuzzleClient(store, http.get, () => new Date(now));
      expect(await client.downloadPage(2025, 3, 1)).toEqual({ ok: false, reason: "http", status: 500 });
      expect(store.page(2025, 3, 1)).toBeNull();
      expect(store.lastRequestAt()).toBe(UNLOCK);

      now += 10 * 60 * 1000;
      expect(await client.downloadInput(2025, 1)).toEqual({
        ok: false,
        reason: "throttled",
        remainingMs: 5 * 60 * 1000,
        retryAt: "2025-12-03T05:15:00.000Z",
        timeLeft: "5 minutes",
      });

      now = Date.parse("2025-12-03T05:14:59.999Z");
      const almost = await client.downloadPage(2025, 1, 1);
      expect(almost).toMatchObject({ ok: false, reason: "throttled", timeLeft: "1 second" });

      now = Date.parse("2025-12-03T05:15:00.000Z");
      http.handler = async () => ({ status: 200, body: "<article>later</article>" });
      expect(await client.downloadPage(2025, 3, 1)).toEqual({ ok: true, text: "<article>later</article>" });
    });
    expect(http.calls).toHaveLength(2);
  });

  test("a thrown request counts toward the 15 minute floor", async () => {
    const http = recorder(async () => {
      throw new Error("socket hang up");
    });
    let now = Date.parse(UNLOCK);
    await withStore(async (store) => {
      store.setSessionId(SESSION);
      const client = new PuzzleClient(store, http.get, () => new Date(now));
      expect(await client.downloadInput(2025, 3)).toEqual({
        ok: false,
        reason: "network",
        message: "socket hang up",
      });
      expect(store.inputs(2025, 3)).toEqual([]);
      now += 1_000;
      expect(await client.downloadInput(2025, 3)).toMatchObject({
        ok: false,
        reason: "throttled",
        timeLeft: "14 minutes 59 seconds",
      });
    });
    expect(http.calls).toHaveLength(1);
  });

  test("the last request time survives a restart", async () => {
    const dir = mkdtempSync(join(tmpdir(), "aoc-download-"));
    const file = join(dir, databaseFileName);
    const http = recorder();
    try {
      const first = openStore(file);
      try {
        first.setSessionId(SESSION);
        const client = new PuzzleClient(first, http.get, () => new Date(UNLOCK));
        expect(await client.downloadPage(2025, 3, 1)).toMatchObject({ ok: false, reason: "http" });
      } finally {
        first.close();
      }

      const second = openStore(file);
      try {
        const again = new PuzzleClient(second, http.get, () => new Date("2025-12-03T05:10:00.000Z"));
        expect(await again.downloadPage(2025, 3, 1)).toEqual({
          ok: false,
          reason: "throttled",
          remainingMs: 5 * 60 * 1000,
          retryAt: "2025-12-03T05:15:00.000Z",
          timeLeft: "5 minutes",
        });
        expect(second.lastRequestAt()).toBe(UNLOCK);
      } finally {
        second.close();
      }
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
    expect(http.calls).toHaveLength(1);
  });

  test("sends no request when the session id is missing", async () => {
    const http = recorder();
    await withStore(async (store) => {
      const client = new PuzzleClient(store, http.get, () => new Date(UNLOCK));
      expect(await client.downloadPage(2025, 3, 1)).toEqual({ ok: false, reason: "no-session" });
      expect(await client.downloadInput(2025, 3)).toEqual({ ok: false, reason: "no-session" });
      expect(store.lastRequestAt()).toBeNull();
    });
    expect(http.calls).toEqual([]);
  });

  test("a click inside the 15 minute floor does not ask for a session", async () => {
    const http = recorder();
    await withStore(async (store) => {
      store.setLastRequestAt(UNLOCK);
      const client = new PuzzleClient(store, http.get, () => new Date("2025-12-03T05:10:00.000Z"));
      expect(await client.downloadInput(2025, 3)).toMatchObject({
        ok: false,
        reason: "throttled",
        timeLeft: "5 minutes",
      });
      expect(store.sessionId()).toBeNull();
    });
    expect(http.calls).toEqual([]);
  });

  test("records the request time before the response arrives", async () => {
    await withStore(async (store) => {
      store.setSessionId(SESSION);
      const http: HttpGet = async () => {
        expect(store.lastRequestAt()).toBe(UNLOCK);
        return { status: 200, body: "10\n" };
      };
      const client = new PuzzleClient(store, http, () => new Date(UNLOCK));
      expect(await client.downloadInput(2025, 3)).toMatchObject({ ok: true });
    });
  });

  test("rejects a year or day that is not a December puzzle day", async () => {
    const http = recorder();
    await withStore(async (store) => {
      store.setSessionId(SESSION);
      const client = new PuzzleClient(store, http.get, () => new Date(UNLOCK));
      await expect(client.downloadPage(2014, 1, 1)).rejects.toThrow(/2015/);
      await expect(client.downloadInput(2025, 32)).rejects.toThrow(/December/);
      await expect(client.downloadPage(2025, 1, 3 as 1)).rejects.toThrow(/part/);
    });
    expect(http.calls).toEqual([]);
  });

  test("refuses any host, path, or method other than the two GETs", () => {
    expect(puzzleUrl(2025, 12, "page")).toBe("https://adventofcode.com/2025/day/12");
    expect(puzzleUrl(2015, 25, "input")).toBe("https://adventofcode.com/2015/day/25/input");

    const refused = [
      ["POST", "https://adventofcode.com/2025/day/3"],
      ["PUT", "https://adventofcode.com/2025/day/3/input"],
      ["GET", "http://adventofcode.com/2025/day/3"],
      ["GET", "https://example.com/2025/day/3"],
      ["GET", "https://www.adventofcode.com/2025/day/3"],
      ["GET", "https://adventofcode.com/2025/day/3/answer"],
      ["GET", "https://adventofcode.com/2025/leaderboard/private"],
      ["GET", "https://adventofcode.com/2025/day/3?foo=1"],
      ["GET", "https://adventofcode.com/2025/day/03"],
      ["GET", "https://user:pass@adventofcode.com/2025/day/3"],
      ["GET", "https://adventofcode.com:8443/2025/day/3"],
      ["GET", "https://adventofcode.com/2014/day/1"],
      ["GET", "https://adventofcode.com/2025/day/32"],
      ["GET", "not a url"],
    ] as const;

    for (const [method, url] of refused) {
      expect(() => assertAllowedRequest(method, url), `${method} ${url}`).toThrow(RequestNotAllowed);
    }

    expect(() => assertAllowedRequest("GET", "https://adventofcode.com/2025/day/3")).not.toThrow();
    expect(() => assertAllowedRequest("GET", "https://adventofcode.com/2025/day/3/input")).not.toThrow();
  });

  test("the transport GETs those paths and does not follow a redirect", async () => {
    const calls: Array<{ url: string; init: Parameters<FetchLike>[1] }> = [];
    const fetchImpl: FetchLike = async (url, init) => {
      calls.push({ url, init });
      return { status: 302, text: async () => "" };
    };
    const http = nodeTransport(fetchImpl);
    expect(await http("https://adventofcode.com/2025/day/3/input", { userAgent: USER_AGENT, cookie: "session=abc" })).toEqual({
      status: 302,
      body: "",
    });
    expect(calls).toEqual([
      {
        url: "https://adventofcode.com/2025/day/3/input",
        init: {
          method: "GET",
          redirect: "manual",
          headers: { "User-Agent": USER_AGENT, Cookie: "session=abc" },
        },
      },
    ]);

    const blocked = nodeTransport(async () => {
      throw new Error("fetch should not be called");
    });
    await expect(blocked("https://adventofcode.com/2025/day/3/answer", { userAgent: USER_AGENT, cookie: "session=abc" })).rejects.toBeInstanceOf(
      RequestNotAllowed,
    );
  });
});

function recorder(handler: (url: string) => Promise<HttpResponse> = async () => ({ status: 404, body: "" })): {
  calls: { url: string; headers: AdventHeaders }[];
  get: HttpGet;
  handler: (url: string) => Promise<HttpResponse>;
} {
  const calls: { url: string; headers: AdventHeaders }[] = [];
  const state = { handler };
  const get: HttpGet = async (url, headers) => {
    calls.push({ url, headers });
    return state.handler(url);
  };
  return {
    calls,
    get,
    get handler() {
      return state.handler;
    },
    set handler(next) {
      state.handler = next;
    },
  };
}

async function withStore(run: (store: Store) => Promise<void>): Promise<void> {
  const dir = mkdtempSync(join(tmpdir(), "aoc-download-"));
  const store = openStore(join(dir, databaseFileName));
  try {
    await run(store);
  } finally {
    store.close();
    rmSync(dir, { recursive: true, force: true });
  }
}
