import { DatabaseSync } from "node:sqlite";

/** Gitignored SQLite file at the repo root. Sidecars match `advent.db-*`. */
export const databaseFileName = "advent.db";

export type Part = 1 | 2;
export type Verdict = "correct" | "incorrect" | "high" | "low";

export type Page = {
  year: number;
  day: number;
  part: Part;
  text: string;
  fetchedAt: string;
};

export type StoredInput = {
  year: number;
  day: number;
  kind: "official" | "scratch";
  /** Null for the official input. A scratch input always has a name. */
  name: string | null;
  body: string;
};

export type Fixture = {
  year: number;
  day: number;
  part: Part;
  name: string;
  input: string;
  expected: string;
};

export type Guess = {
  year: number;
  day: number;
  part: Part;
  answer: string;
  verdict: Verdict;
  recordedAt: string;
};

const SCHEMA_VERSION = 4;

const SCHEMA = `
PRAGMA journal_mode = WAL;
PRAGMA foreign_keys = ON;
PRAGMA busy_timeout = 5000;

CREATE TABLE IF NOT EXISTS pages (
  year INTEGER NOT NULL,
  day INTEGER NOT NULL,
  part INTEGER NOT NULL CHECK (part IN (1, 2)),
  text TEXT NOT NULL,
  fetched_at TEXT NOT NULL,
  PRIMARY KEY (year, day, part)
) STRICT;

-- Official input is the row with an empty name. A scratch input has a name.
-- Those are different rows, so a scratch edit cannot replace the official input.
CREATE TABLE IF NOT EXISTS inputs (
  year INTEGER NOT NULL,
  day INTEGER NOT NULL,
  kind TEXT NOT NULL CHECK (kind IN ('official', 'scratch')),
  name TEXT NOT NULL DEFAULT '',
  body TEXT NOT NULL,
  PRIMARY KEY (year, day, kind, name),
  CHECK (
    (kind = 'official' AND name = '') OR
    (kind = 'scratch' AND length(name) > 0)
  )
) STRICT;

CREATE TABLE IF NOT EXISTS fixtures (
  year INTEGER NOT NULL,
  day INTEGER NOT NULL,
  part INTEGER NOT NULL CHECK (part IN (1, 2)),
  name TEXT NOT NULL,
  input TEXT NOT NULL,
  expected TEXT NOT NULL,
  PRIMARY KEY (year, day, part, name)
) STRICT;

-- The read-only parser and types for a day. The bench does not edit this row.
CREATE TABLE IF NOT EXISTS parsers (
  year INTEGER NOT NULL,
  day INTEGER NOT NULL,
  source TEXT NOT NULL,
  PRIMARY KEY (year, day)
) STRICT;

-- One stub per part. A row means that part is scaffolded.
CREATE TABLE IF NOT EXISTS stubs (
  year INTEGER NOT NULL,
  day INTEGER NOT NULL,
  part INTEGER NOT NULL CHECK (part IN (1, 2)),
  source TEXT NOT NULL,
  PRIMARY KEY (year, day, part)
) STRICT;

CREATE TABLE IF NOT EXISTS guesses (
  id INTEGER PRIMARY KEY,
  year INTEGER NOT NULL,
  day INTEGER NOT NULL,
  part INTEGER NOT NULL CHECK (part IN (1, 2)),
  answer TEXT NOT NULL,
  verdict TEXT NOT NULL CHECK (verdict IN ('correct', 'incorrect', 'high', 'low')),
  recorded_at TEXT NOT NULL
) STRICT;

CREATE TABLE IF NOT EXISTS last_request (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  at TEXT NOT NULL
) STRICT;

-- Set only when adventofcode.com names a wait. A normal GET does not write this row.
CREATE TABLE IF NOT EXISTS server_wait (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  retry_at TEXT NOT NULL
) STRICT;

-- The adventofcode.com session cookie value. One row.
CREATE TABLE IF NOT EXISTS session (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  session_id TEXT NOT NULL CHECK (length(session_id) > 0)
) STRICT;
`;

const VERDICTS = new Set<Verdict>(["correct", "incorrect", "high", "low"]);

/** Hex value of the adventofcode.com `session` cookie, with no other cookie text. */
const SESSION_ID = /^[0-9a-fA-F]+$/;

type PageRow = {
  year: number;
  day: number;
  part: number;
  text: string;
  fetched_at: string;
};

type InputRow = {
  year: number;
  day: number;
  kind: string;
  name: string;
  body: string;
};

type FixtureRow = {
  year: number;
  day: number;
  part: number;
  name: string;
  input: string;
  expected: string;
};

type GuessRow = {
  year: number;
  day: number;
  part: number;
  answer: string;
  verdict: string;
  recorded_at: string;
};

export class Store {
  private constructor(private readonly db: DatabaseSync) {}

  static open(filename: string): Store {
    const db = new DatabaseSync(filename);
    try {
      const version = userVersion(db);
      if (version > SCHEMA_VERSION) {
        throw new Error(`advent.db schema version ${version} is not supported`);
      }
      db.exec(SCHEMA);
      if (version !== SCHEMA_VERSION) db.exec(`PRAGMA user_version = ${SCHEMA_VERSION}`);
      return new Store(db);
    } catch (error) {
      db.close();
      throw error;
    }
  }

  close(): void {
    this.db.close();
  }

  putPage(page: Page): void {
    assertDay(page.year, page.day);
    assertPart(page.part);
    this.db
      .prepare(
        `INSERT INTO pages (year, day, part, text, fetched_at)
         VALUES (?, ?, ?, ?, ?)
         ON CONFLICT (year, day, part) DO UPDATE SET
           text = excluded.text,
           fetched_at = excluded.fetched_at`,
      )
      .run(page.year, page.day, page.part, page.text, page.fetchedAt);
  }

  page(year: number, day: number, part: Part): Page | null {
    assertDay(year, day);
    assertPart(part);
    const row = this.db
      .prepare(
        `SELECT year, day, part, text, fetched_at
         FROM pages WHERE year = ? AND day = ? AND part = ?`,
      )
      .get(year, day, part) as PageRow | undefined;
    return row ? toPage(row) : null;
  }

  putOfficialInput(year: number, day: number, body: string): void {
    assertDay(year, day);
    this.db
      .prepare(
        `INSERT INTO inputs (year, day, kind, name, body)
         VALUES (?, ?, 'official', '', ?)
         ON CONFLICT (year, day, kind, name) DO UPDATE SET body = excluded.body`,
      )
      .run(year, day, body);
  }

  putScratchInput(year: number, day: number, name: string, body: string): void {
    assertDay(year, day);
    if (name.length === 0) throw new Error("a scratch input needs a name");
    this.db
      .prepare(
        `INSERT INTO inputs (year, day, kind, name, body)
         VALUES (?, ?, 'scratch', ?, ?)
         ON CONFLICT (year, day, kind, name) DO UPDATE SET body = excluded.body`,
      )
      .run(year, day, name, body);
  }

  /** Official input first, then scratch inputs by name. */
  inputs(year: number, day: number): StoredInput[] {
    assertDay(year, day);
    const rows = this.db
      .prepare(
        `SELECT year, day, kind, name, body
         FROM inputs WHERE year = ? AND day = ?
         ORDER BY kind, name`,
      )
      .all(year, day) as InputRow[];
    return rows.map(toInput);
  }

  putFixture(fixture: Fixture): void {
    assertDay(fixture.year, fixture.day);
    assertPart(fixture.part);
    if (fixture.name.length === 0) throw new Error("a fixture needs a name");
    this.db
      .prepare(
        `INSERT INTO fixtures (year, day, part, name, input, expected)
         VALUES (?, ?, ?, ?, ?, ?)
         ON CONFLICT (year, day, part, name) DO UPDATE SET
           input = excluded.input,
           expected = excluded.expected`,
      )
      .run(fixture.year, fixture.day, fixture.part, fixture.name, fixture.input, fixture.expected);
  }

  putParser(year: number, day: number, source: string): void {
    assertDay(year, day);
    this.db
      .prepare(
        `INSERT INTO parsers (year, day, source)
         VALUES (?, ?, ?)
         ON CONFLICT (year, day) DO UPDATE SET source = excluded.source`,
      )
      .run(year, day, source);
  }

  parser(year: number, day: number): string | null {
    assertDay(year, day);
    const row = this.db.prepare("SELECT source FROM parsers WHERE year = ? AND day = ?").get(year, day) as
      | { source: string }
      | undefined;
    return row?.source ?? null;
  }

  putStub(year: number, day: number, part: Part, source: string): void {
    assertDay(year, day);
    assertPart(part);
    this.db
      .prepare(
        `INSERT INTO stubs (year, day, part, source)
         VALUES (?, ?, ?, ?)
         ON CONFLICT (year, day, part) DO UPDATE SET source = excluded.source`,
      )
      .run(year, day, part, source);
  }

  stub(year: number, day: number, part: Part): string | null {
    assertDay(year, day);
    assertPart(part);
    const row = this.db
      .prepare("SELECT source FROM stubs WHERE year = ? AND day = ? AND part = ?")
      .get(year, day, part) as { source: string } | undefined;
    return row?.source ?? null;
  }

  /** Part 1, then part 2. */
  stubs(year: number, day: number): { part: Part; source: string }[] {
    assertDay(year, day);
    const rows = this.db
      .prepare("SELECT part, source FROM stubs WHERE year = ? AND day = ? ORDER BY part")
      .all(year, day) as { part: number; source: string }[];
    return rows.map((row) => {
      assertPart(row.part);
      return { part: row.part, source: row.source };
    });
  }

  fixtures(year: number, day: number): Fixture[] {
    assertDay(year, day);
    const rows = this.db
      .prepare(
        `SELECT year, day, part, name, input, expected
         FROM fixtures WHERE year = ? AND day = ?
         ORDER BY part, name`,
      )
      .all(year, day) as FixtureRow[];
    return rows.map(toFixture);
  }

  putGuess(guess: Guess): void {
    assertDay(guess.year, guess.day);
    assertPart(guess.part);
    if (!VERDICTS.has(guess.verdict)) throw new Error(`unknown verdict ${guess.verdict}`);
    this.db
      .prepare(
        `INSERT INTO guesses (year, day, part, answer, verdict, recorded_at)
         VALUES (?, ?, ?, ?, ?, ?)`,
      )
      .run(guess.year, guess.day, guess.part, guess.answer, guess.verdict, guess.recordedAt);
  }

  guesses(year: number, day: number, part: Part): Guess[] {
    assertDay(year, day);
    assertPart(part);
    const rows = this.db
      .prepare(
        `SELECT year, day, part, answer, verdict, recorded_at
         FROM guesses WHERE year = ? AND day = ? AND part = ?
         ORDER BY recorded_at, id`,
      )
      .all(year, day, part) as GuessRow[];
    return rows.map(toGuess);
  }

  setLastRequestAt(at: string): void {
    this.db
      .prepare(
        `INSERT INTO last_request (id, at) VALUES (1, ?)
         ON CONFLICT (id) DO UPDATE SET at = excluded.at`,
      )
      .run(at);
  }

  lastRequestAt(): string | null {
    const row = this.db.prepare("SELECT at FROM last_request WHERE id = 1").get() as
      | { at: string }
      | undefined;
    return row?.at ?? null;
  }

  setRetryAt(at: string): void {
    if (Number.isNaN(Date.parse(at))) throw new Error(`retry time is not a timestamp: ${at}`);
    this.db
      .prepare(
        `INSERT INTO server_wait (id, retry_at) VALUES (1, ?)
         ON CONFLICT (id) DO UPDATE SET retry_at = excluded.retry_at`,
      )
      .run(at);
  }

  retryAt(): string | null {
    const row = this.db.prepare("SELECT retry_at FROM server_wait WHERE id = 1").get() as
      | { retry_at: string }
      | undefined;
    return row?.retry_at ?? null;
  }

  clearRetryAt(): void {
    this.db.prepare("DELETE FROM server_wait WHERE id = 1").run();
  }

  setSessionId(sessionId: string): void {
    const value = sessionId.trim();
    if (!SESSION_ID.test(value)) {
      throw new Error("session id must be the hex value of the session cookie");
    }
    this.db
      .prepare(
        `INSERT INTO session (id, session_id) VALUES (1, ?)
         ON CONFLICT (id) DO UPDATE SET session_id = excluded.session_id`,
      )
      .run(value);
  }

  sessionId(): string | null {
    const row = this.db.prepare("SELECT session_id FROM session WHERE id = 1").get() as
      | { session_id: string }
      | undefined;
    return row?.session_id ?? null;
  }
}

export function openStore(filename: string): Store {
  return Store.open(filename);
}

function userVersion(db: DatabaseSync): number {
  const row = db.prepare("PRAGMA user_version").get() as { user_version: number } | undefined;
  return row?.user_version ?? 0;
}

function assertDay(year: number, day: number): void {
  if (!Number.isInteger(year) || year < 2015) {
    throw new Error(`year must be an integer from 2015, got ${year}`);
  }
  if (!Number.isInteger(day) || day < 1) {
    throw new Error(`day must be a positive integer, got ${day}`);
  }
}

function assertPart(part: number): asserts part is Part {
  if (part !== 1 && part !== 2) throw new Error(`part must be 1 or 2, got ${part}`);
}

function toPage(row: PageRow): Page {
  assertPart(row.part);
  return {
    year: row.year,
    day: row.day,
    part: row.part,
    text: row.text,
    fetchedAt: row.fetched_at,
  };
}

function toInput(row: InputRow): StoredInput {
  if (row.kind !== "official" && row.kind !== "scratch") {
    throw new Error(`stored input kind ${row.kind} is unknown`);
  }
  return {
    year: row.year,
    day: row.day,
    kind: row.kind,
    name: row.kind === "official" ? null : row.name,
    body: row.body,
  };
}

function toFixture(row: FixtureRow): Fixture {
  assertPart(row.part);
  return {
    year: row.year,
    day: row.day,
    part: row.part,
    name: row.name,
    input: row.input,
    expected: row.expected,
  };
}

function toGuess(row: GuessRow): Guess {
  assertPart(row.part);
  if (!VERDICTS.has(row.verdict as Verdict)) throw new Error(`stored verdict ${row.verdict} is unknown`);
  return {
    year: row.year,
    day: row.day,
    part: row.part,
    answer: row.answer,
    verdict: row.verdict as Verdict,
    recordedAt: row.recorded_at,
  };
}
