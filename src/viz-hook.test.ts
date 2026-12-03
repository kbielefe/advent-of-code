import { mkdirSync, mkdtempSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import { vizRequestName } from "./server";
import { publishedVizPath, visualizationUrl } from "./viz-hook";
import { walk } from "../viz/2026/2.js";

describe("visualization hook", () => {
  test("a module in viz/<year>/<day>.js is the workshop URL, and a missing day is not", () => {
    const dir = mkdtempSync(join(tmpdir(), "aoc-viz-"));
    try {
      mkdirSync(join(dir, "2026"), { recursive: true });
      writeFileSync(join(dir, "2026/2.js"), "export function mount() {}\n");
      expect(visualizationUrl(2026, 2, dir)).toBe("/viz/2026/2.js");
      expect(publishedVizPath(2026, 2, dir)).toBe("2026/2/viz.js");
      expect(visualizationUrl(2026, 3, dir)).toBeNull();
      expect(publishedVizPath(2026, 3, dir)).toBeNull();
      expect(visualizationUrl(2026, 0, dir)).toBeNull();
    } finally {
      rmSync(dir, { recursive: true, force: true });
    }
  });

  test("only /viz/<year>/<day>.js is a visualization request", () => {
    expect(vizRequestName("/viz/2026/2.js")).toBe("2026/2.js");
    expect(vizRequestName("/viz/2026/02.js")).toBe("2026/2.js");
    expect(vizRequestName("/viz/2026/99.js")).toBeNull();
    expect(vizRequestName("/viz/2026/../server.ts")).toBeNull();
    expect(vizRequestName("/viz/2026/2.js/extra")).toBeNull();
  });

  test("day 2 walks forward on the color cycle, and part 2 sorts first", () => {
    expect(walk("o", 1).total).toBe(1);
    expect(walk("r", 1).total).toBe(6);
    expect(walk("roy", 1).total).toBe(8);
    expect(walk("", 1)).toMatchObject({ program: [], total: 0 });
    expect(walk("x r y", 1).program).toEqual(["r", "y"]);
    expect(walk("o", 2).total).toBe(1);
    expect(walk("vr", 2).program).toEqual(["r", "v"]);
    expect(walk("vr", 2).total).toBe(11);
    expect(walk("roy", 2).program).toEqual(["r", "y", "o"]);
    expect(walk("roy", 2).total).toBe(13);
  });
});
