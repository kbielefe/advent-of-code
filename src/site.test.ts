import { readFileSync } from "node:fs";
import { describe, expect, test } from "vitest";
import { INPUT_LIMIT, openPictureBox, puzzleHref, render, selectedParts, textFromFile } from "../site/site.js";

const day = {
  year: 2025,
  day: 3,
  title: "Widgets",
  parts: [1, 2],
  picture: "2025/3/picture.jpg",
  solve: "module Solve where\npart1 _ = 0\npart2 _ = 1\n",
  parser: "module Parse where\ntype Input = [Int]\nparse = id\n",
};

describe("static day page", () => {
  test("shows the title, the puzzle link, both parts, the picture, and the source", () => {
    const page = fakeDocument();
    render(page, { days: [day, { ...day, year: 2026, day: 1, title: "Later", picture: null }] }, { year: 2025, day: 3 });
    expect(page.getElementById("title")?.textContent).toBe("December 3");
    expect(page.getElementById("year-label")?.textContent).toBe("2025");
    expect(page.getElementById("prev")?.disabled).toBe(true);
    expect(page.getElementById("next")?.disabled).toBe(false);
    const title = shown(page, "puzzle-title");
    expect(title?.textContent).toBe("Widgets");
    expect(title?.href).toBe(puzzleHref(2025, 3));
    expect(title?.target).toBe("_blank");
    expect(shown(page, "part-1")?.checked).toBe(true);
    expect(shown(page, "part-2")?.checked).toBe(true);
    expect(shown(page, "input-file")?.type).toBe("file");
    expect(shown(page, "input-file")?.getAttribute("aria-label")).toBe("Choose a file");
    expect(shown(page, "paste-input")?.textContent).toBe("Paste");
    expect(shown(page, "paste-input")?.getAttribute("aria-expanded")).toBe("false");
    expect(shown(page, "input-text")?.value).toBe("");
    expect(shown(page, "input-text")?.hidden).toBe(true);
    expect(shown(page, "run")?.disabled).toBe(false);
    const work = walk(page.getElementById("panel")).find((node) => node.className === "day-work");
    expect(work?.children.map((node) => node.className)).toEqual(["puzzle-title", "source-stack", "run-result"]);
    expect(work?.children[1]?.children.map((node) => node.id || node.className)).toEqual(["stub-card", "parser-strip", "run"]);
    expect(work?.children[2]?.children.map((node) => node.id || node.className)).toEqual(["input-block", "run-output"]);
    expect(shown(page, "viz")).toBeNull();
    expect(shown(page, "scenario-picture")?.alt).toBe("Picture for December 3");
    expect(shown(page, "scenario-picture")?.src).toBe("2025/3/picture.jpg");
    expect(shown(page, "picture-magnify")?.getAttribute("aria-label")).toBe("Enlarge the picture");
    expect(shown(page, "solve")?.innerHTML).toContain("part1");
    expect(shown(page, "parser")?.innerHTML).toContain("Input");
    expect(summary(page)).toBe("Parser and types · read only");
    expect(shown(page, "run-output")?.open).toBe(false);
    const prose = walk(page.getElementById("panel"))
      .map((node) => node.textContent)
      .join("\n");
    expect(prose).not.toContain("Count the");
    expect(prose).not.toContain("<article");
    expect(prose).not.toContain("Puzzle on adventofcode.com");
    const shell = readFileSync(new URL("../site/index.html", import.meta.url), "utf8");
    expect(shell).toContain('href="./app.css"');
    expect(shell).not.toContain('href="/app.css"');
    expect(shell).toContain('class="repo-link" href="https://github.com/kbielefe/advent-of-code"');
    expect(shell).toContain("GitHub");
  });

  test("the index opens the newest published day", () => {
    const page = fakeDocument();
    const later = { ...day, year: 2026, day: 2, title: "Later", picture: null };
    render(page, { days: [day, later] });
    expect(page.getElementById("title")?.textContent).toBe("December 2");
    expect(page.getElementById("year-label")?.textContent).toBe("2026");
    expect(page.getElementById("prev")?.disabled).toBe(false);
    expect(page.getElementById("next")?.disabled).toBe(true);
    expect(shown(page, "puzzle-title")?.textContent).toBe("Later");
    render(page, { days: [day, later] }, { year: 2025, day: 3 });
    expect(page.getElementById("title")?.textContent).toBe("December 3");
    expect(page.getElementById("next")?.disabled).toBe(false);
  });

  test("a cleared part disables Run, a failed part has no answer, and the picture opens", () => {
    const page = fakeDocument();
    render(page, { days: [day] }, { picked: { 1: false, 2: false }, input: "1\n2\n" });
    expect(shown(page, "run")?.disabled).toBe(true);
    expect(shown(page, "input-text")?.value).toBe("1\n2\n");
    expect(shown(page, "input-text")?.hidden).toBe(true);
    expect(selectedParts(page.getElementById("panel"))).toEqual([]);
    render(page, { days: [day] }, { pasteOpen: true, input: "1\n2\n", picked: { 1: false, 2: false } });
    expect(shown(page, "input-text")?.hidden).toBe(false);
    expect(shown(page, "paste-input")?.getAttribute("aria-expanded")).toBe("true");
    const box = { dataset: { part: "2" }, checked: true, children: { length: 0 } };
    const label = { children: { 0: box, length: 1 } };
    expect(selectedParts({ children: { 0: label, length: 1 } })).toEqual([2]);

    render(page, { days: [day] }, {
      answers: {
        1: { ok: true, stdout: "4\n", stderr: "", ms: 1200 },
        2: { ok: false, stdout: "", stderr: "trapped", ms: 1 },
      },
    });
    expect(shown(page, "answer-1")?.textContent).toBe("4\n");
    expect(shown(page, "answer-time-1")?.textContent).toBe("1.2 seconds");
    expect(shown(page, "answer-time-1")?.getAttribute("aria-label")).toBe("Part 1 ran in 1.2 seconds");
    expect(shown(page, "answer-2")).toBeNull();
    expect(shown(page, "answer-time-2")?.textContent).toBe("1 ms");
    expect(shown(page, "run-stderr")?.textContent).toBe("trapped");
    const result = walk(page.getElementById("panel")).find((node) => node.className === "run-result");
    expect(result?.children.map((node) => node.id || node.className)).toEqual(["input-block", "run-output", "answers"]);

    const withViz = { ...day, viz: "2026/2/viz.js" };
    render(page, { days: [withViz] }, { vizOpen: true });
    const folded = shown(page, "viz");
    expect(folded?.open).toBe(true);
    expect(folded?.children[0]?.textContent).toBe("Visualization");
    const titled = walk(page.getElementById("panel")).find((node) => node.className === "day-work");
    expect(titled?.children[0]?.id).toBe("puzzle-title");
    expect(titled?.children[1]?.id).toBe("viz");
    expect(shown(page, "viz-root")?.dataset.src).toBe("2026/2/viz.js");

    render(page, { days: [{ ...day, picture: null, parts: [1] }] });
    expect(shown(page, "scenario-picture")).toBeNull();
    expect(shown(page, "part-2")).toBeNull();

    render(page, { days: [day] });
    openPictureBox(page);
    expect(page.getElementById("picture-box")?.open).toBe(true);
    expect(page.getElementById("picture-box-image")?.src).toBe("2025/3/picture.jpg");
  });

  test("a file over the limit is refused", async () => {
    const bytes = new Uint8Array(INPUT_LIMIT + 1);
    const refused = await textFromFile({ arrayBuffer: async () => bytes.buffer });
    expect(refused).toEqual({ ok: false, message: "That file is too large." });
    const kept = await textFromFile({ arrayBuffer: async () => new TextEncoder().encode("1\n2\n").buffer });
    expect(kept).toEqual({ ok: true, text: "1\n2\n" });
  });
});

type Node = {
  id: string;
  className: string;
  type: string;
  textContent: string;
  value: string;
  checked: boolean;
  disabled: boolean;
  href: string;
  target: string;
  rel: string;
  alt: string;
  src: string;
  innerHTML: string;
  open: boolean;
  hidden: boolean;
  dataset: Record<string, string>;
  children: Node[];
  attrs: Record<string, string>;
  append: (...nodes: Node[]) => void;
  replaceChildren: (...nodes: Node[]) => void;
  setAttribute: (name: string, value: string) => void;
  getAttribute: (name: string) => string | null;
  showModal?: () => void;
  close?: () => void;
};

function fakeDocument() {
  const byId = new Map<string, Node>();
  const make = (): Node => {
    let id = "";
    const node = {
      className: "",
      type: "",
      textContent: "",
      value: "",
      checked: false,
      disabled: false,
      href: "",
      target: "",
      rel: "",
      alt: "",
      src: "",
      innerHTML: "",
      open: false,
      hidden: false,
      dataset: {},
      children: [] as Node[],
      attrs: {} as Record<string, string>,
      append(...nodes: Node[]) {
        this.children.push(...nodes);
      },
      replaceChildren(...nodes: Node[]) {
        this.children = nodes;
      },
      setAttribute(name: string, value: string) {
        this.attrs[name] = value;
      },
      getAttribute(name: string) {
        return this.attrs[name] ?? null;
      },
    } as Node;
    Object.defineProperty(node, "id", {
      get: () => id,
      set(value: string) {
        if (id) byId.delete(id);
        id = value;
        if (value) byId.set(value, node);
      },
    });
    return node;
  };
  for (const id of ["title", "year-label", "prev", "next", "panel", "notice", "picture-box"]) {
    const node = make();
    node.id = id;
  }
  const box = byId.get("picture-box");
  if (box) {
    box.showModal = () => {
      box.open = true;
    };
    box.close = () => {
      box.open = false;
    };
  }
  return {
    getElementById(id: string) {
      return byId.get(id) ?? null;
    },
    createElement() {
      return make();
    },
  };
}

function shown(page: ReturnType<typeof fakeDocument>, id: string): Node | null {
  return walk(page.getElementById("panel")).find((node) => node.id === id) ?? null;
}

function summary(page: ReturnType<typeof fakeDocument>): string | undefined {
  return walk(page.getElementById("panel")).find((node) => node.textContent.startsWith("Parser and types"))?.textContent;
}

function walk(node: Node | null): Node[] {
  if (!node) return [];
  return [node, ...node.children.flatMap((child) => walk(child))];
}
