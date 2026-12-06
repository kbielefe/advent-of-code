import { mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import { driverSource, type BenchBinding } from "./bench";
import { publishSite, publishableDays, puzzleTitle, quotedPrivateText, runnableParts } from "./publish-site";
import { openStore, type Store } from "./store";

const fetchedAt = "2025-12-01T05:00:00.000Z";
const sentence = "The elves counted every lantern along the eastern wall.";
const jpeg = Buffer.from([0xff, 0xd8, 0xff, 0xd9]);

describe("publish site", () => {
  test("the puzzle title is the name after Day N", () => {
    expect(puzzleTitle(`<article><h2>--- Day 1: Secret Entrance ---</h2><p>Go.</p></article>`)).toBe("Secret Entrance");
    expect(puzzleTitle(`<h2>--- Day 3: Widgets ---</h2>`)).toBe("Widgets");
    expect(puzzleTitle(`<h2 id="part2">--- Part Two ---</h2>`)).toBe("");
    expect(puzzleTitle(`<h2>Day 4: <em>A &amp; B</em></h2>`)).toBe("A & B");
    expect(puzzleTitle("no heading")).toBe("");
    expect(puzzleTitle(null)).toBe("");
  });

  test("part1 wins over answer, and answer is part 1 when part1 is absent", () => {
    expect(runnableParts("module Solve where\nanswer _ = 0\npart2 _ = 1\n")).toEqual([
      { part: 1, binding: "answer" },
      { part: 2, binding: "part2" },
    ]);
    expect(runnableParts("module Solve where\nanswer f = f\npart1 _ = 0\npart2 _ = 1\n").map((part) => part.binding)).toEqual([
      "part1",
      "part2",
    ]);
    expect(driverSource("Parse", "Solve", "answer")).toContain("BenchStub.answer");
  });

  test("writes wasm, source, the picture, and the title, and skips sample and Draw.js", () => {
    withStore((store, dir) => {
      store.putPage({
        year: 2025,
        day: 1,
        part: 1,
        text: `<article class="day-desc"><h2>--- Day 1: Widgets ---</h2><p>${sentence}</p></article>`,
        fetchedAt,
      });
      store.putOfficialInput(2025, 1, `${"9".repeat(50)}\n`);
      store.putScaffoldFixture({ scope: "2025/1", part: 1, name: "one", input: `${"8".repeat(50)}\n`, expected: "1" });
      store.putGeneratedScaffoldFile("2025/1", "Parse.hs", "module Parse where\nparse = id\n");
      store.putGeneratedScaffoldFile("2025/1", "Draw.js", "export const secret = 'draw'\n");
      store.putScaffoldFile({ scope: "2025/1", path: "Solve.hs", role: "human", source: "module Solve where\npart1 _ = 0\npart2 _ = 1\n" });
      store.putPicture("2025/1", jpeg);
      store.putGeneratedScaffoldFile("sample", "Parse.hs", "module Parse where\nparse = id\n");
      store.putScaffoldFile({ scope: "sample", path: "Solve.hs", role: "human", source: "module Solve where\npart1 _ = 0\n" });

      const calls: BenchBinding[] = [];
      const out = join(dir, "docs");
      const catalog = publishSite({
        store,
        outDir: out,
        siteDir: scaffoldSite(dir),
        sharedDir: scaffoldShared(dir),
        wasiDir: scaffoldWasi(dir),
        compile: (_parser, _solve, binding) => {
          calls.push(binding);
          return { ok: true, wasm: Buffer.from(`wasm-${binding}`) };
        },
      });

      expect(calls).toEqual(["part1", "part2"]);
      expect(catalog.days).toEqual([
        { year: 2025, day: 1, title: "Widgets", parts: [1, 2], picture: "2025/1/picture.jpg", viz: null },
      ]);
      expect(readFileSync(join(out, "2025/1/Solve.hs"), "utf8")).toContain("part1 _ = 0");
      expect(readFileSync(join(out, "2025/1/Parse.hs"), "utf8")).toContain("module Parse where");
      expect(readFileSync(join(out, "2025/1/part1.wasm")).toString("utf8")).toBe("wasm-part1");
      expect(readFileSync(join(out, "2025/1/part2.wasm")).toString("utf8")).toBe("wasm-part2");
      expect(readFileSync(join(out, "2025/1/picture.jpg"))).toEqual(jpeg);
      expect(readFileSync(join(out, "catalog.json"), "utf8")).not.toContain(sentence);
      expect(readFileSync(join(out, "site.js"), "utf8")).toContain("./highlight.js");
      expect(readFileSync(join(out, "site.js"), "utf8")).not.toContain("../public/");
      expect(readFileSync(join(out, "wasi/index.js"), "utf8")).toContain("shim");
      expect(readFileSync(join(out, "duration.js"), "utf8")).toContain("duration.js");
      const tree = readFileSync(join(out, "catalog.json"), "utf8");
      expect(tree).not.toContain("draw");
      expect(() => readFileSync(join(out, "2025/1/Draw.js"))).toThrow();
      expect(readFileSync(join(out, "catalog.json"), "utf8")).not.toContain("viz.js");
    });
  });

  test("a hand-written visualization is copied, and one that quotes an input is refused", () => {
    withStore((store, dir) => {
      store.putPage({
        year: 2025,
        day: 1,
        part: 1,
        text: `<article class="day-desc"><h2>--- Day 1: Widgets ---</h2><p>${sentence}</p></article>`,
        fetchedAt,
      });
      store.putOfficialInput(2025, 1, `${"9".repeat(50)}\n`);
      store.putGeneratedScaffoldFile("2025/1", "Parse.hs", "module Parse where\nparse = id\n");
      store.putScaffoldFile({ scope: "2025/1", path: "Solve.hs", role: "human", source: "module Solve where\npart1 _ = 0\n" });
      const vizDir = join(dir, "viz");
      mkdirSync(join(vizDir, "2025"), { recursive: true });
      writeFileSync(join(vizDir, "2025/1.js"), `export function mount() {}\n// ${"9".repeat(50)}\n`);
      const out = join(dir, "docs");
      expect(() =>
        publishSite({
          store,
          outDir: out,
          siteDir: scaffoldSite(dir),
          sharedDir: scaffoldShared(dir),
          wasiDir: scaffoldWasi(dir),
          vizDir,
          compile: () => ({ ok: true, wasm: Buffer.from("wasm") }),
        }),
      ).toThrow(/Refused to publish/);

      writeFileSync(join(vizDir, "2025/1.js"), "export function mount(root) { root.textContent = 'walk' }\n");
      const catalog = publishSite({
        store,
        outDir: out,
        siteDir: scaffoldSite(dir),
        sharedDir: scaffoldShared(dir),
        wasiDir: scaffoldWasi(dir),
        vizDir,
        compile: () => ({ ok: true, wasm: Buffer.from("wasm") }),
      });
      expect(catalog.days[0]?.viz).toBe("2025/1/viz.js");
      expect(readFileSync(join(out, "2025/1/viz.js"), "utf8")).toContain("mount");
    });
  });

  test("a quoted puzzle line or input is refused before compile, and a clean day still publishes", () => {
    withStore((store, dir) => {
      const page = `<article class="day-desc"><h2>--- Day 1: Widgets ---</h2><p>${sentence}</p></article>`;
      store.putPage({ year: 2025, day: 1, part: 1, text: page, fetchedAt });
      store.putOfficialInput(2025, 1, `${"9".repeat(50)}\n`);
      store.putGeneratedScaffoldFile("2025/1", "Parse.hs", "module Parse where\nparse = id\n");
      store.putScaffoldFile({
        scope: "2025/1",
        path: "Solve.hs",
        role: "human",
        source: `module Solve where\npart1 _ = 0\n-- ${sentence}\n`,
      });
      let compiled = false;
      const out = join(dir, "docs");
      expect(() =>
        publishSite({
          store,
          outDir: out,
          siteDir: scaffoldSite(dir),
          sharedDir: scaffoldShared(dir),
          wasiDir: scaffoldWasi(dir),
          compile: () => {
            compiled = true;
            return { ok: true, wasm: Buffer.from("wasm") };
          },
        }),
      ).toThrow(/Refused to publish/);
      expect(compiled).toBe(false);
      expect(() => readFileSync(join(out, "catalog.json"))).toThrow();

      store.putScaffoldFile({
        scope: "2025/1",
        path: "Solve.hs",
        role: "human",
        source: "module Solve where\nanswer _ = 0\npart2 _ = 1\n",
      });
      const calls: BenchBinding[] = [];
      const catalog = publishSite({
        store,
        outDir: out,
        siteDir: scaffoldSite(dir),
        sharedDir: scaffoldShared(dir),
        wasiDir: scaffoldWasi(dir),
        compile: (_parser, _solve, binding) => {
          calls.push(binding);
          return { ok: true, wasm: Buffer.from(`wasm-${binding}`) };
        },
      });
      expect(calls).toEqual(["answer", "part2"]);
      expect(catalog.days[0]?.title).toBe("Widgets");
      expect(readFileSync(join(out, "2025/1/part1.wasm")).toString("utf8")).toBe("wasm-answer");
      const published = [
        readFileSync(join(out, "catalog.json"), "utf8"),
        readFileSync(join(out, "2025/1/Solve.hs"), "utf8"),
        readFileSync(join(out, "2025/1/Parse.hs"), "utf8"),
      ].join("\n");
      expect(published).not.toContain(sentence);
      expect(published).not.toContain("9".repeat(50));
      expect(publishableDays(store)[0]?.parts.map((part) => part.binding)).toEqual(["answer", "part2"]);
    });
  });

  test("a stored input inside the solver is a private snippet", () => {
    withStore((store) => {
      const input = `${"4".repeat(48)}\n`;
      store.putOfficialInput(2025, 1, input);
      expect(quotedPrivateText(`part1 _ = "${input.trim()}"\n`, store.inputBodies().map((body) => body.trim()).filter((body) => body.length > 40))).toBe(
        input.trim(),
      );
    });
  });
});

function scaffoldSite(dir: string): string {
  const site = join(dir, "site");
  mkdirSync(site, { recursive: true });
  writeFileSync(join(site, "index.html"), "<!doctype html><title>Workshop</title>\n");
  writeFileSync(join(site, "site.css"), "/* site */\n");
  writeFileSync(join(site, "site.js"), 'import { highlightHaskell } from "../public/highlight.js";\n');
  return site;
}

function scaffoldShared(dir: string): string {
  const shared = join(dir, "public");
  mkdirSync(shared, { recursive: true });
  for (const name of ["app.css", "snow.js", "favicon.svg", "highlight.js", "wasm-run.js", "duration.js"]) {
    writeFileSync(join(shared, name), `/* ${name} */\n`);
  }
  return shared;
}

function scaffoldWasi(dir: string): string {
  const wasi = join(dir, "wasi");
  mkdirSync(wasi, { recursive: true });
  writeFileSync(join(wasi, "index.js"), "export const shim = true;\n");
  return wasi;
}

function withStore(run: (store: Store, dir: string) => void): void {
  const dir = mkdtempSync(join(tmpdir(), "aoc-pages-"));
  const store = openStore(join(dir, "advent.db"));
  try {
    run(store, dir);
  } finally {
    store.close();
    rmSync(dir, { recursive: true, force: true });
  }
}
