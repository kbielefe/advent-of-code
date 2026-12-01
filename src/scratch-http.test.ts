import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import { listScratches, removeScratch, saveScratch } from "./scratch-http";
import { databaseFileName, openStore, type Store } from "./store";

describe("scratch http", () => {
  test("save does not change an official input", () => {
    withStore((store) => {
      store.putOfficialInput(2025, 1, "10\n20\n");
      const saved = saveScratch(store, { year: 2025, day: 1, name: " tiny ", body: "1\n" });
      expect(saved).toEqual({ ok: true, scratches: [{ name: "tiny", body: "1\n" }] });
      expect(store.inputs(2025, 1)).toEqual([
        { year: 2025, day: 1, kind: "official", name: null, body: "10\n20\n" },
        { year: 2025, day: 1, kind: "scratch", name: "tiny", body: "1\n" },
      ]);
    });
  });

  test("a blank name is refused and writes nothing", () => {
    withStore((store) => {
      store.putOfficialInput(2025, 1, "10\n20\n");
      store.putScratchInput(2025, 1, "edge", "");
      const saved = saveScratch(store, { year: 2025, day: 1, name: "  ", body: "nope" });
      expect(saved).toEqual({ ok: false, message: "A scratch input needs a name." });
      expect(store.inputs(2025, 1)).toEqual([
        { year: 2025, day: 1, kind: "official", name: null, body: "10\n20\n" },
        { year: 2025, day: 1, kind: "scratch", name: "edge", body: "" },
      ]);
    });
  });

  test("remove drops one scratch and list order matches inputs()", () => {
    withStore((store) => {
      store.putOfficialInput(2025, 1, "official");
      store.putScratchInput(2025, 1, "zeta", "z");
      store.putScratchInput(2025, 1, "alpha", "a");
      expect(listScratches(store, 2025, 1)).toEqual(
        store
          .inputs(2025, 1)
          .filter((input) => input.kind === "scratch")
          .map((input) => ({ name: input.name, body: input.body })),
      );
      const refused = removeScratch(store, { year: 2025, day: 1, name: " " });
      expect(refused).toEqual({ ok: false, message: "A scratch input needs a name." });
      const removed = removeScratch(store, { year: 2025, day: 1, name: "zeta" });
      expect(removed).toEqual({ ok: true, scratches: [{ name: "alpha", body: "a" }] });
      expect(store.inputs(2025, 1)).toEqual([
        { year: 2025, day: 1, kind: "official", name: null, body: "official" },
        { year: 2025, day: 1, kind: "scratch", name: "alpha", body: "a" },
      ]);
    });
  });
});

function withStore(run: (store: Store) => void): void {
  const dir = mkdtempSync(join(tmpdir(), "aoc-scratch-"));
  const store = openStore(join(dir, databaseFileName));
  try {
    run(store);
  } finally {
    store.close();
    rmSync(dir, { recursive: true, force: true });
  }
}
