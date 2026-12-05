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

/** Generated files can be replaced. Solve.hs is the human's file and cannot. */
export type ScaffoldRole = "generated" | "human";

export type ScaffoldFile = {
  /** "sample", or a calendar day written as "2025/3". */
  scope: string;
  path: ScaffoldPath;
  role: ScaffoldRole;
  source: string;
  /** Set when a generated file was changed apart from a model write. */
  edited?: boolean;
};

export type PictureMedia = "image/png" | "image/jpeg";

export type Picture = {
  scope: string;
  mediaType: PictureMedia;
  bytes: Buffer;
};

/** A stored still has to fit. A 1k medium JPEG is well under this. */
export const PICTURE_LIMIT = 2 * 1024 * 1024;

export type ScaffoldFixture = {
  scope: string;
  part: Part;
  name: string;
  input: string;
  expected: string;
  /** A Haskell expression for an intermediate stub. Absent for a full example. */
  call?: string;
};

/** The model's layout. Anything else is not a scaffold file. */
export const scaffoldPaths = ["Parse.hs", "Solve.hs", "Draw.js", "Export.hs"] as const;
export type ScaffoldPath = (typeof scaffoldPaths)[number];

const GENERATED_PATHS = new Set<ScaffoldPath>(["Parse.hs", "Draw.js", "Export.hs"]);
const HUMAN_PATH: ScaffoldPath = "Solve.hs";

const SCHEMA_VERSION = 10;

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

-- Parser and types for a day that still uses per-part stubs. The workshop can replace this row.
CREATE TABLE IF NOT EXISTS parsers (
  year INTEGER NOT NULL,
  day INTEGER NOT NULL,
  source TEXT NOT NULL,
  PRIMARY KEY (year, day)
) STRICT;

-- The model's files. A compile copies them into a temporary directory and mounts that.
-- Parse.hs, Draw.js, and Export.hs are generated. Solve.hs is the human's.
CREATE TABLE IF NOT EXISTS scaffold_files (
  scope TEXT NOT NULL,
  path TEXT NOT NULL,
  role TEXT NOT NULL,
  source TEXT NOT NULL CHECK (length(source) > 0),
  edited INTEGER NOT NULL DEFAULT 0 CHECK (edited IN (0, 1)),
  PRIMARY KEY (scope, path),
  CHECK (path IN ('Parse.hs', 'Solve.hs', 'Draw.js', 'Export.hs')),
  CHECK (
    (path = 'Solve.hs' AND role = 'human') OR
    (path IN ('Parse.hs', 'Draw.js', 'Export.hs') AND role = 'generated')
  )
) STRICT;

-- The scenario picture for a scaffold. It stays in this database.
CREATE TABLE IF NOT EXISTS pictures (
  scope TEXT NOT NULL PRIMARY KEY,
  media_type TEXT NOT NULL CHECK (media_type IN ('image/png', 'image/jpeg')),
  bytes BLOB NOT NULL
) STRICT;

-- Fixtures for a scaffold scope, including the sample day. Not source files.
CREATE TABLE IF NOT EXISTS scaffold_fixtures (
  scope TEXT NOT NULL,
  part INTEGER NOT NULL CHECK (part IN (1, 2)),
  name TEXT NOT NULL,
  input TEXT NOT NULL,
  expected TEXT NOT NULL,
  call TEXT NOT NULL DEFAULT '',
  PRIMARY KEY (scope, part, name)
) STRICT;

-- One stub per part. A row means that part is scaffolded.
-- The day bench reads this. It is not the model's file layout.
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

-- The xAI API key. One row. The workshop asks for it. It is not returned to the browser.
CREATE TABLE IF NOT EXISTS xai_key (
  id INTEGER PRIMARY KEY CHECK (id = 1),
  api_key TEXT NOT NULL CHECK (length(api_key) > 0)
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

type ScaffoldFileRow = {
  scope: string;
  path: string;
  role: string;
  source: string;
  edited: number;
};

type ScaffoldFixtureRow = {
  scope: string;
  part: number;
  name: string;
  input: string;
  expected: string;
  call: string;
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
      migrate(db);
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

  transaction<T>(run: () => T): T {
    this.db.exec("BEGIN");
    try {
      const value = run();
      this.db.exec("COMMIT");
      return value;
    } catch (error) {
      this.db.exec("ROLLBACK");
      throw error;
    }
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

  /** Deletes one named scratch row. An unknown name removes nothing. */
  deleteScratchInput(year: number, day: number, name: string): void {
    assertDay(year, day);
    this.db
      .prepare("DELETE FROM inputs WHERE year = ? AND day = ? AND kind = 'scratch' AND name = ?")
      .run(year, day, name);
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

  putScaffoldFile(file: ScaffoldFile): void {
    const path = assertScaffoldFile(file.scope, file.path, file.role, file.source);
    const previous = this.scaffoldFile(file.scope, path);
    // Same bytes keep the stored flag. edited: true sticks only when the bytes change.
    // A generated file changed here was edited by the human. Replacing Solve.hs without that flag leaves it false.
    const edited =
      previous !== null && previous.source === file.source
        ? (previous.edited ?? false)
        : file.edited === true
          ? true
          : previous !== null && previous.role === "generated"
            ? true
            : false;
    writeScaffoldFile(this.db, file.scope, path, file.role, file.source, edited);
  }

  /**
   * A model write. Generated files can be replaced.
   * The human's file is left as it is.
   */
  putGeneratedScaffoldFile(scope: string, path: string, source: string): void {
    const stored = this.scaffoldFile(scope, path);
    if (stored?.role === "human") {
      throw new Error(`${stored.path} is the human's file and is left as it is.`);
    }
    const storedPath = assertScaffoldPath(path);
    const role = roleFor(storedPath);
    if (role !== "generated") {
      throw new Error(`${storedPath} is the human's file and is left as it is.`);
    }
    writeScaffoldFile(this.db, scope, storedPath, role, source, false);
  }

  scaffoldFile(scope: string, path: string): ScaffoldFile | null {
    assertScope(scope);
    const stored = assertScaffoldPath(path);
    const row = this.db
      .prepare("SELECT scope, path, role, source, edited FROM scaffold_files WHERE scope = ? AND path = ?")
      .get(scope, stored) as ScaffoldFileRow | undefined;
    return row ? toScaffoldFile(row) : null;
  }

  /** Every scope that has a scaffold file, including `sample`. */
  scaffoldScopes(): string[] {
    const rows = this.db
      .prepare("SELECT DISTINCT scope FROM scaffold_files ORDER BY scope")
      .all() as { scope: string }[];
    return rows.map((row) => row.scope);
  }

  /** Every stored puzzle page. The publisher uses this only to refuse a copy. */
  listPages(): Page[] {
    const rows = this.db
      .prepare("SELECT year, day, part, text, fetched_at FROM pages ORDER BY year, day, part")
      .all() as PageRow[];
    return rows.map(toPage);
  }

  /** Official and scratch input bodies. The publisher uses this only to refuse a copy. */
  inputBodies(): string[] {
    const rows = this.db.prepare("SELECT body FROM inputs ORDER BY year, day, kind, name").all() as { body: string }[];
    return rows.map((row) => row.body);
  }

  /** Example inputs from both fixture tables. The publisher uses this only to refuse a copy. */
  fixtureInputs(): string[] {
    const older = this.db.prepare("SELECT input FROM fixtures ORDER BY year, day, part, name").all() as { input: string }[];
    const current = this.db
      .prepare("SELECT input FROM scaffold_fixtures ORDER BY scope, part, name")
      .all() as { input: string }[];
    return [...older, ...current].map((row) => row.input);
  }

  /** Draw.js, Export.hs, Parse.hs, then Solve.hs. */
  scaffoldFiles(scope: string): ScaffoldFile[] {
    assertScope(scope);
    const rows = this.db
      .prepare(
        `SELECT scope, path, role, source, edited FROM scaffold_files
         WHERE scope = ? ORDER BY path`,
      )
      .all(scope) as ScaffoldFileRow[];
    return rows.map(toScaffoldFile);
  }

  putPicture(scope: string, bytes: Buffer): void {
    assertScope(scope);
    const media = pictureMedia(bytes);
    if (media === null) throw new Error("The picture must be an image.");
    if (bytes.length > PICTURE_LIMIT) throw new Error("The picture is too large.");
    this.db
      .prepare(
        `INSERT INTO pictures (scope, media_type, bytes)
         VALUES (?, ?, ?)
         ON CONFLICT (scope) DO UPDATE SET
           media_type = excluded.media_type,
           bytes = excluded.bytes`,
      )
      .run(scope, media, bytes);
  }

  picture(scope: string): Picture | null {
    assertScope(scope);
    const row = this.db
      .prepare("SELECT scope, media_type, bytes FROM pictures WHERE scope = ?")
      .get(scope) as { scope: string; media_type: string; bytes: Uint8Array } | undefined;
    if (!row) return null;
    const bytes = Buffer.from(row.bytes);
    const media = pictureMedia(bytes);
    if (media === null || row.media_type !== media) throw new Error("The stored picture is not an image.");
    return { scope: row.scope, mediaType: media, bytes };
  }

  putScaffoldFixture(fixture: ScaffoldFixture): void {
    assertScope(fixture.scope);
    assertPart(fixture.part);
    if (fixture.name.length === 0) throw new Error("a fixture needs a name");
    this.db
      .prepare(
        `INSERT INTO scaffold_fixtures (scope, part, name, input, expected, call)
         VALUES (?, ?, ?, ?, ?, ?)
         ON CONFLICT (scope, part, name) DO UPDATE SET
           input = excluded.input,
           expected = excluded.expected,
           call = excluded.call`,
      )
      .run(fixture.scope, fixture.part, fixture.name, fixture.input, fixture.expected, fixture.call ?? "");
  }

  scaffoldFixtures(scope: string): ScaffoldFixture[] {
    assertScope(scope);
    const rows = this.db
      .prepare(
        `SELECT scope, part, name, input, expected, call FROM scaffold_fixtures
         WHERE scope = ? ORDER BY part, name`,
      )
      .all(scope) as ScaffoldFixtureRow[];
    return rows.map(toScaffoldFixture);
  }

  /** Delete this scope's fixture rows, then insert the new list. */
  replaceScaffoldFixtures(
    scope: string,
    fixtures: { part: Part; name: string; input: string; expected: string; call?: string }[],
  ): void {
    assertScope(scope);
    this.db.prepare("DELETE FROM scaffold_fixtures WHERE scope = ?").run(scope);
    for (const fixture of fixtures) this.putScaffoldFixture({ scope, ...fixture });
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

  setApiKey(apiKey: string): void {
    const value = apiKey.trim();
    if (value.length === 0 || value.length > 256 || /\s/.test(value)) {
      throw new Error("The xAI key was refused.");
    }
    this.db
      .prepare(
        `INSERT INTO xai_key (id, api_key) VALUES (1, ?)
         ON CONFLICT (id) DO UPDATE SET api_key = excluded.api_key`,
      )
      .run(value);
  }

  apiKey(): string | null {
    const row = this.db.prepare("SELECT api_key FROM xai_key WHERE id = 1").get() as
      | { api_key: string }
      | undefined;
    return row?.api_key ?? null;
  }
}

export function openStore(filename: string): Store {
  return Store.open(filename);
}

/** "sample", or a calendar day written as "2025/3". */
export function scaffoldScope(year: number, day: number): string {
  assertDay(year, day);
  return `${year}/${day}`;
}

function migrate(db: DatabaseSync): void {
  migrateEdited(db);
  migratePictureMedia(db);
  migrateFixtureCall(db);
  if (userVersion(db) < 10) dropIntermediateFixtures(db);
}

/** Scaffolded call rows were display-only guesses. Helper tests are added later, by hand. */
function dropIntermediateFixtures(db: DatabaseSync): void {
  const table = db
    .prepare("SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'scaffold_fixtures'")
    .get() as { name: string } | undefined;
  if (!table) return;
  const columns = db.prepare("PRAGMA table_info(scaffold_fixtures)").all() as { name: string }[];
  if (!columns.some((column) => column.name === "call")) return;
  db.exec("DELETE FROM scaffold_fixtures WHERE call <> ''");
}

function migrateEdited(db: DatabaseSync): void {
  const table = db
    .prepare("SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'scaffold_files'")
    .get() as { name: string } | undefined;
  if (!table) return;
  const columns = db.prepare("PRAGMA table_info(scaffold_files)").all() as { name: string }[];
  if (columns.some((column) => column.name === "edited")) return;
  db.exec("ALTER TABLE scaffold_files ADD COLUMN edited INTEGER NOT NULL DEFAULT 0");
}

/** Older pictures rows allowed only PNG. A generated still may be JPEG. */
function migratePictureMedia(db: DatabaseSync): void {
  const row = db
    .prepare("SELECT sql FROM sqlite_master WHERE type = 'table' AND name = 'pictures'")
    .get() as { sql: string } | undefined;
  if (!row || row.sql.includes("'image/jpeg'")) return;
  db.exec(`
    CREATE TABLE pictures_next (
      scope TEXT NOT NULL PRIMARY KEY,
      media_type TEXT NOT NULL CHECK (media_type IN ('image/png', 'image/jpeg')),
      bytes BLOB NOT NULL
    ) STRICT;
    INSERT INTO pictures_next (scope, media_type, bytes)
      SELECT scope, media_type, bytes FROM pictures;
    DROP TABLE pictures;
    ALTER TABLE pictures_next RENAME TO pictures;
  `);
}

/** Older fixture rows have no call. A full example stores an empty call. */
function migrateFixtureCall(db: DatabaseSync): void {
  const table = db
    .prepare("SELECT name FROM sqlite_master WHERE type = 'table' AND name = 'scaffold_fixtures'")
    .get() as { name: string } | undefined;
  if (!table) return;
  const columns = db.prepare("PRAGMA table_info(scaffold_fixtures)").all() as { name: string }[];
  if (columns.some((column) => column.name === "call")) return;
  db.exec("ALTER TABLE scaffold_fixtures ADD COLUMN call TEXT NOT NULL DEFAULT ''");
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

function assertScope(scope: string): void {
  if (scope === "sample") return;
  const match = /^(\d{4})\/([1-9]\d*)$/.exec(scope);
  if (!match) throw new Error(`scaffold scope must be sample or a year/day, got ${scope}`);
  const year = Number(match[1]);
  const day = Number(match[2]);
  if (year < 2015) throw new Error(`year must be an integer from 2015, got ${year}`);
  if (!Number.isInteger(day) || day < 1) throw new Error(`day must be a positive integer, got ${day}`);
}

function assertScaffoldPath(path: string): ScaffoldPath {
  if (path === HUMAN_PATH || GENERATED_PATHS.has(path as ScaffoldPath)) return path as ScaffoldPath;
  throw new Error("Scaffold files are Parse.hs, Solve.hs, Draw.js, and Export.hs.");
}

function roleFor(path: ScaffoldPath): ScaffoldRole {
  return path === HUMAN_PATH ? "human" : "generated";
}

function assertScaffoldFile(scope: string, path: string, role: ScaffoldRole, source: string): ScaffoldPath {
  assertScope(scope);
  const stored = assertScaffoldPath(path);
  if (role !== "generated" && role !== "human") throw new Error(`unknown scaffold role ${role}`);
  if (role !== roleFor(stored)) {
    throw new Error(
      stored === HUMAN_PATH
        ? `${stored} is the human's file.`
        : `${stored} is a generated file.`,
    );
  }
  if (source.length === 0) throw new Error("A scaffold file needs source.");
  return stored;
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

function toScaffoldFile(row: ScaffoldFileRow): ScaffoldFile {
  const path = assertScaffoldPath(row.path);
  if (row.role !== "generated" && row.role !== "human") {
    throw new Error(`stored scaffold role ${row.role} is unknown`);
  }
  if (row.role !== roleFor(path)) throw new Error(`stored role for ${path} is ${row.role}`);
  return { scope: row.scope, path, role: row.role, source: row.source, edited: row.edited === 1 };
}

function writeScaffoldFile(
  db: DatabaseSync,
  scope: string,
  path: ScaffoldPath,
  role: ScaffoldRole,
  source: string,
  edited: boolean,
): void {
  db.prepare(
    `INSERT INTO scaffold_files (scope, path, role, source, edited)
     VALUES (?, ?, ?, ?, ?)
     ON CONFLICT (scope, path) DO UPDATE SET
       role = excluded.role,
       source = excluded.source,
       edited = excluded.edited`,
  ).run(scope, path, role, source, edited ? 1 : 0);
}

/** PNG or JPEG. Anything else is not a scenario still. */
export function pictureMedia(bytes: Buffer): PictureMedia | null {
  if (bytes.length >= 8 && bytes[0] === 0x89 && bytes.toString("ascii", 1, 4) === "PNG") return "image/png";
  if (bytes.length >= 3 && bytes[0] === 0xff && bytes[1] === 0xd8 && bytes[2] === 0xff) return "image/jpeg";
  return null;
}

function toScaffoldFixture(row: ScaffoldFixtureRow): ScaffoldFixture {
  assertPart(row.part);
  return {
    scope: row.scope,
    part: row.part,
    name: row.name,
    input: row.input,
    expected: row.expected,
    ...(row.call ? { call: row.call } : {}),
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
