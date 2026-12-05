import { execFileSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { DatabaseSync } from "node:sqlite";
import { describe, expect, test } from "vitest";
import { databaseFileName, openStore, type Fixture, type Guess, type Page, type Store } from "./store";

const fetchedAt = "2025-12-01T05:00:00.000Z";

describe("local store", () => {
  test("writes and reads each part's page", () => {
    withFile((file) => {
      const pages: Page[] = [
        { year: 2025, day: 3, part: 1, text: "<article>part one</article>", fetchedAt },
        { year: 2025, day: 3, part: 2, text: "<article>part two</article>", fetchedAt },
      ];
      write(file, (store) => {
        for (const page of pages) store.putPage(page);
      });
      const header = readFileSync(file).subarray(0, 15).toString("utf8");
      expect(header).toBe("SQLite format 3");
      read(file, (store) => {
        expect(store.page(2025, 3, 1)).toEqual(pages[0]);
        expect(store.page(2025, 3, 2)).toEqual(pages[1]);
      });
    });
  });

  test("keeps the official input and a scratch input as different rows", () => {
    withFile((file) => {
      write(file, (store) => {
        store.putOfficialInput(2025, 1, "10\n20\n");
        store.putScratchInput(2025, 1, "tiny", "1\n2\n");
        store.putScratchInput(2025, 1, "tiny", "1\n");
        store.putScratchInput(2025, 1, "edge", "");
      });
      read(file, (store) => {
        expect(store.inputs(2025, 1)).toEqual([
          { year: 2025, day: 1, kind: "official", name: null, body: "10\n20\n" },
          { year: 2025, day: 1, kind: "scratch", name: "edge", body: "" },
          { year: 2025, day: 1, kind: "scratch", name: "tiny", body: "1\n" },
        ]);
      });
    });
  });

  test("deletes one scratch input and leaves the official row and any other scratch", () => {
    withFile((file) => {
      write(file, (store) => {
        store.putOfficialInput(2025, 1, "10\n20\n");
        store.putScratchInput(2025, 1, "tiny", "1\n");
        store.putScratchInput(2025, 1, "edge", "");
        store.deleteScratchInput(2025, 1, "tiny");
        store.deleteScratchInput(2025, 1, "missing");
      });
      read(file, (store) => {
        expect(store.inputs(2025, 1)).toEqual([
          { year: 2025, day: 1, kind: "official", name: null, body: "10\n20\n" },
          { year: 2025, day: 1, kind: "scratch", name: "edge", body: "" },
        ]);
      });
    });
  });

  test("writes and reads fixtures", () => {
    const fixtures: Fixture[] = [
      { year: 2025, day: 1, part: 1, name: "example", input: "1\n2\n", expected: "3" },
      { year: 2025, day: 1, part: 2, name: "example", input: "1\n2\n", expected: "0" },
      { year: 2025, day: 1, part: 1, name: "empty", input: "", expected: "0" },
    ];
    withFile((file) => {
      write(file, (store) => {
        for (const fixture of fixtures) store.putFixture(fixture);
      });
      read(file, (store) => {
        expect(store.fixtures(2025, 1)).toEqual([
          { year: 2025, day: 1, part: 1, name: "empty", input: "", expected: "0" },
          { year: 2025, day: 1, part: 1, name: "example", input: "1\n2\n", expected: "3" },
          { year: 2025, day: 1, part: 2, name: "example", input: "1\n2\n", expected: "0" },
        ]);
      });
    });
  });

  test("keeps the parser and one stub per part", () => {
    withFile((file) => {
      write(file, (store) => {
        store.putParser(2025, 3, "module Parse where\n");
        store.putStub(2025, 3, 2, "part two");
        store.putStub(2025, 3, 1, "part one");
        store.putStub(2025, 3, 1, "part one revised");
      });
      read(file, (store) => {
        expect(store.parser(2025, 3)).toBe("module Parse where\n");
        expect(store.parser(2025, 4)).toBeNull();
        expect(store.stub(2025, 3, 1)).toBe("part one revised");
        expect(store.stub(2025, 3, 2)).toBe("part two");
        expect(store.stubs(2025, 3)).toEqual([
          { part: 1, source: "part one revised" },
          { part: 2, source: "part two" },
        ]);
        expect(store.fixtures(2025, 3)).toEqual([]);
      });
    });
  });

  test("writes and reads guesses and verdicts", () => {
    const guesses: Guess[] = [
      { year: 2025, day: 4, part: 1, answer: "10", verdict: "low", recordedAt: "2025-12-04T06:00:00.000Z" },
      { year: 2025, day: 4, part: 1, answer: "50", verdict: "high", recordedAt: "2025-12-04T06:01:00.000Z" },
      { year: 2025, day: 4, part: 1, answer: "nope", verdict: "incorrect", recordedAt: "2025-12-04T06:02:00.000Z" },
      { year: 2025, day: 4, part: 1, answer: "42", verdict: "correct", recordedAt: "2025-12-04T06:03:00.000Z" },
      { year: 2025, day: 4, part: 2, answer: "7", verdict: "incorrect", recordedAt: "2025-12-04T06:04:00.000Z" },
    ];
    withFile((file) => {
      write(file, (store) => {
        for (const guess of guesses) store.putGuess(guess);
      });
      read(file, (store) => {
        expect(store.guesses(2025, 4, 1)).toEqual(guesses.slice(0, 4));
        expect(store.guesses(2025, 4, 2)).toEqual(guesses.slice(4));
      });
    });
  });

  test("remembers the last request time across a restart", () => {
    withFile((file) => {
      write(file, (store) => {
        expect(store.lastRequestAt()).toBeNull();
        store.setLastRequestAt("2025-12-01T05:00:01.000Z");
        store.setLastRequestAt("2025-12-01T05:15:01.000Z");
      });
      read(file, (store) => {
        expect(store.lastRequestAt()).toBe("2025-12-01T05:15:01.000Z");
      });
    });
  });

  test("remembers a server retry time across a restart", () => {
    withFile((file) => {
      write(file, (store) => {
        expect(store.retryAt()).toBeNull();
        store.setRetryAt("2025-12-01T05:02:00.000Z");
      });
      read(file, (store) => {
        expect(store.retryAt()).toBe("2025-12-01T05:02:00.000Z");
        store.clearRetryAt();
        expect(store.retryAt()).toBeNull();
      });
    });
  });

  test("remembers the session id across a restart", () => {
    withFile((file) => {
      write(file, (store) => {
        expect(store.sessionId()).toBeNull();
        store.setSessionId("abc");
        store.setSessionId("  def456\n");
      });
      read(file, (store) => {
        expect(store.sessionId()).toBe("def456");
      });
      const db = new DatabaseSync(file);
      try {
        const version = db.prepare("PRAGMA user_version").get() as { user_version: number };
        expect(version.user_version).toBe(10);
      } finally {
        db.close();
      }
    });
  });

  test("remembers the xAI key across a restart and replaces it", () => {
    withFile((file) => {
      write(file, (store) => {
        expect(store.apiKey()).toBeNull();
        store.setApiKey("xai-first-key");
        store.setApiKey("  xai-test-key-1234567890\n");
      });
      read(file, (store) => {
        expect(store.apiKey()).toBe("xai-test-key-1234567890");
      });
    });
  });

  test("rejects an xAI key with spaces or a newline and stores nothing", () => {
    withFile((file) => {
      write(file, (store) => {
        for (const bad of ["", "   ", "\n", "has space", "has\nnewline", "x".repeat(257)]) {
          expect(() => store.setApiKey(bad), bad).toThrow(/^The xAI key was refused\.$/);
          expect(store.apiKey()).toBeNull();
        }
        store.setApiKey("xai-test-key-1234567890");
        expect(() => store.setApiKey("has space")).toThrow(/^The xAI key was refused\.$/);
        expect(store.apiKey()).toBe("xai-test-key-1234567890");
      });
    });
  });

  test("rejects a session id that is not hex and keeps the stored one", () => {
    withFile((file) => {
      write(file, (store) => {
        store.setSessionId("aa");
        for (const bad of ["", "   ", "hello", "abc;drop", "session=abc", "ab cd"]) {
          expect(() => store.setSessionId(bad), bad).toThrow(/session id/);
        }
        expect(store.sessionId()).toBe("aa");
      });
    });
  });

  test("upgrades a version 1 database without dropping stored rows", () => {
    withFile((file) => {
      const created = new DatabaseSync(file);
      created.exec(`
        PRAGMA user_version = 1;
        CREATE TABLE pages (
          year INTEGER NOT NULL,
          day INTEGER NOT NULL,
          part INTEGER NOT NULL,
          text TEXT NOT NULL,
          fetched_at TEXT NOT NULL,
          PRIMARY KEY (year, day, part)
        ) STRICT;
      `);
      created
        .prepare(
          "INSERT INTO pages (year, day, part, text, fetched_at) VALUES (2025, 1, 1, 'page', '2025-12-01T05:00:00.000Z')",
        )
        .run();
      created.close();
      write(file, (store) => {
        expect(store.page(2025, 1, 1)?.text).toBe("page");
        expect(store.sessionId()).toBeNull();
        store.setSessionId("ff");
      });
      read(file, (store) => {
        expect(store.page(2025, 1, 1)?.text).toBe("page");
        expect(store.sessionId()).toBe("ff");
      });
    });
  });

  test("keeps scaffold files and fixtures, and refuses a model write over the human's file", () => {
    withFile((file) => {
      write(file, (store) => {
        store.putScaffoldFile({
          scope: "2025/3",
          path: "Solve.hs",
          role: "human",
          source: "module Solve where\n",
        });
        store.putScaffoldFile({
          scope: "2025/3",
          path: "Parse.hs",
          role: "generated",
          source: "module Parse where\n",
        });
        store.putScaffoldFixture({
          scope: "2025/3",
          part: 1,
          name: "empty",
          input: "",
          expected: "0",
        });
        expect(() => store.putScaffoldFile({ scope: "2025/3", path: "Solve.hs", role: "generated", source: "x" })).toThrow(
          /human's file/,
        );
        expect(() => store.putGeneratedScaffoldFile("2025/3", "Solve.hs", "module Solve where\nnope\n")).toThrow(
          /left as it is/,
        );
        expect(() => store.putScaffoldFile({ scope: "nope", path: "Parse.hs", role: "generated", source: "x" })).toThrow(
          /scope/,
        );
        expect(() => store.putGeneratedScaffoldFile("2025/3", "../Parse.hs", "module Parse where\n")).toThrow(
          /Scaffold files are/,
        );
      });
      read(file, (store) => {
        expect(store.scaffoldFile("2025/3", "Solve.hs")?.source).toBe("module Solve where\n");
        expect(store.scaffoldFiles("2025/3").map((file) => file.path)).toEqual(["Parse.hs", "Solve.hs"]);
        expect(store.scaffoldFixtures("2025/3")).toEqual([
          { scope: "2025/3", part: 1, name: "empty", input: "", expected: "0" },
        ]);
      });
    });
  });

  test("upgrades a version 4 database without dropping the parser", () => {
    withFile((file) => {
      const created = new DatabaseSync(file);
      created.exec(`
        PRAGMA user_version = 4;
        CREATE TABLE parsers (
          year INTEGER NOT NULL,
          day INTEGER NOT NULL,
          source TEXT NOT NULL,
          PRIMARY KEY (year, day)
        ) STRICT;
      `);
      created.prepare("INSERT INTO parsers (year, day, source) VALUES (2025, 3, 'module Parse where\n')").run();
      created.close();
      write(file, (store) => {
        expect(store.parser(2025, 3)).toBe("module Parse where\n");
        expect(store.scaffoldFiles("sample")).toEqual([]);
        store.putScaffoldFile({ scope: "sample", path: "Draw.js", role: "generated", source: "export {}\n" });
      });
      read(file, (store) => {
        expect(store.parser(2025, 3)).toBe("module Parse where\n");
        expect(store.scaffoldFile("sample", "Draw.js")?.role).toBe("generated");
      });
    });
  });

  test("keeps a picture and marks a changed generated file as edited", () => {
    withFile((file) => {
      const png = Buffer.from(
        "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==",
        "base64",
      );
      write(file, (store) => {
        store.putScaffoldFile({
          scope: "2025/3",
          path: "Parse.hs",
          role: "generated",
          source: "module Parse where\n",
        });
        expect(store.scaffoldFile("2025/3", "Parse.hs")?.edited).toBe(false);
        store.putScaffoldFile({
          scope: "2025/3",
          path: "Parse.hs",
          role: "generated",
          source: "module Parse where\nhuman\n",
        });
        expect(store.scaffoldFile("2025/3", "Parse.hs")?.edited).toBe(true);
        store.putPicture("2025/3", png);
        expect(store.picture("2025/3")?.bytes.equals(png)).toBe(true);
      });
      read(file, (store) => {
        expect(store.scaffoldFile("2025/3", "Parse.hs")).toMatchObject({ edited: true, source: "module Parse where\nhuman\n" });
        expect(store.picture("2025/3")?.bytes.equals(png)).toBe(true);
        expect(store.picture("2025/3")?.mediaType).toBe("image/png");
      });
    });
  });

  test("keeps a jpeg still and upgrades a png-only picture table", () => {
    withFile((file) => {
      const png = Buffer.from(
        "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==",
        "base64",
      );
      const jpeg = Buffer.from([0xff, 0xd8, 0xff, 0xd9]);
      const created = new DatabaseSync(file);
      created.exec(`
        PRAGMA user_version = 7;
        CREATE TABLE pictures (
          scope TEXT NOT NULL PRIMARY KEY,
          media_type TEXT NOT NULL CHECK (media_type = 'image/png'),
          bytes BLOB NOT NULL
        ) STRICT;
      `);
      created.prepare("INSERT INTO pictures (scope, media_type, bytes) VALUES ('2025/3', 'image/png', ?)").run(png);
      created.close();
      write(file, (store) => {
        expect(store.picture("2025/3")).toMatchObject({ mediaType: "image/png" });
        expect(store.picture("2025/3")?.bytes.equals(png)).toBe(true);
        store.putPicture("2025/3", jpeg);
        expect(store.picture("2025/3")).toMatchObject({ mediaType: "image/jpeg" });
        expect(store.picture("2025/3")?.bytes.equals(jpeg)).toBe(true);
      });
    });
  });

  test("upgrades a scaffold file from before edited was stored", () => {
    withFile((file) => {
      const created = new DatabaseSync(file);
      created.exec(`
        PRAGMA user_version = 5;
        CREATE TABLE scaffold_files (
          scope TEXT NOT NULL,
          path TEXT NOT NULL,
          role TEXT NOT NULL,
          source TEXT NOT NULL,
          PRIMARY KEY (scope, path)
        );
      `);
      created
        .prepare("INSERT INTO scaffold_files (scope, path, role, source) VALUES ('2025/3', 'Draw.js', 'generated', 'export {}\n')")
        .run();
      created.close();
      write(file, (store) => {
        expect(store.scaffoldFile("2025/3", "Draw.js")).toMatchObject({ source: "export {}\n", edited: false });
      });
    });
  });

  test("adds a call column to fixtures stored before it existed", () => {
    withFile((file) => {
      const created = new DatabaseSync(file);
      created.exec(`
        PRAGMA user_version = 8;
        CREATE TABLE scaffold_fixtures (
          scope TEXT NOT NULL,
          part INTEGER NOT NULL,
          name TEXT NOT NULL,
          input TEXT NOT NULL,
          expected TEXT NOT NULL,
          PRIMARY KEY (scope, part, name)
        ) STRICT;
      `);
      created
        .prepare("INSERT INTO scaffold_fixtures (scope, part, name, input, expected) VALUES ('2025/3', 1, 'example', '1', '0')")
        .run();
      created.close();
      write(file, (store) => {
        expect(store.scaffoldFixtures("2025/3")).toEqual([
          { scope: "2025/3", part: 1, name: "example", input: "1", expected: "0" },
        ]);
        store.putScaffoldFixture({
          scope: "2025/3",
          part: 1,
          name: "from 11",
          input: "",
          expected: "19",
          call: "rotate 11 (R 8)",
        });
        expect(store.scaffoldFixtures("2025/3")).toEqual([
          { scope: "2025/3", part: 1, name: "example", input: "1", expected: "0" },
          { scope: "2025/3", part: 1, name: "from 11", input: "", expected: "19", call: "rotate 11 (R 8)" },
        ]);
      });
    });
  });

  test("drops intermediate fixtures stored before helper tests", () => {
    withFile((file) => {
      const created = new DatabaseSync(file);
      created.exec(`
        PRAGMA user_version = 9;
        CREATE TABLE scaffold_fixtures (
          scope TEXT NOT NULL,
          part INTEGER NOT NULL,
          name TEXT NOT NULL,
          input TEXT NOT NULL,
          expected TEXT NOT NULL,
          call TEXT NOT NULL DEFAULT '',
          PRIMARY KEY (scope, part, name)
        ) STRICT;
      `);
      created
        .prepare("INSERT INTO scaffold_fixtures (scope, part, name, input, expected, call) VALUES ('2025/3', 1, 'example', '1', '0', '')")
        .run();
      created
        .prepare(
          "INSERT INTO scaffold_fixtures (scope, part, name, input, expected, call) VALUES ('2025/3', 1, 'from 11', '', '19', 'rotate 11 (R 8)')",
        )
        .run();
      created.close();
      write(file, (store) => {
        expect(store.scaffoldFixtures("2025/3")).toEqual([
          { scope: "2025/3", part: 1, name: "example", input: "1", expected: "0" },
        ]);
        store.putScaffoldFixture({
          scope: "2025/3",
          part: 1,
          name: "landed 0",
          input: "",
          expected: "0",
          call: "landed 0",
        });
      });
      read(file, (store) => {
        expect(store.scaffoldFixtures("2025/3").map((fixture) => fixture.name)).toEqual(["example", "landed 0"]);
      });
    });
  });

  test("refuses a database newer than this code", () => {
    withFile((file) => {
      const created = new DatabaseSync(file);
      created.exec("PRAGMA user_version = 99");
      created.close();
      expect(() => openStore(file)).toThrow(/schema version 99/);
    });
  });

  test("creating the database does not produce a file git would commit", () => {
    expect(databaseFileName).toBe("advent.db");
    for (const name of [databaseFileName, `${databaseFileName}-wal`, `${databaseFileName}-shm`, `${databaseFileName}-journal`]) {
      execFileSync("git", ["check-ignore", "--quiet", name]);
    }
  });
});

function withFile(run: (file: string) => void): void {
  const dir = mkdtempSync(join(tmpdir(), "aoc-store-"));
  try {
    run(join(dir, databaseFileName));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

function write(file: string, run: (store: Store) => void): void {
  const store = openStore(file);
  try {
    run(store);
  } finally {
    store.close();
  }
}

function read(file: string, run: (store: Store) => void): void {
  const store = openStore(file);
  try {
    run(store);
  } finally {
    store.close();
  }
}
