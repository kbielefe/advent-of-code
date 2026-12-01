import { mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { describe, expect, test } from "vitest";
import { assessGuess, canonicalAnswer, guessPanel, isNumericAnswer } from "../public/guesses.js";
import { recordGuess } from "./guess-http";
import { openStore, type Store } from "./store";

const recordedAt = "2025-12-04T06:00:00.000Z";

describe("canonical answers", () => {
  test("keeps an integer's decimal form and leaves other text trimmed", () => {
    expect(canonicalAnswer("042")).toBe("42");
    expect(canonicalAnswer("  -007 ")).toBe("-7");
    expect(canonicalAnswer("0")).toBe("0");
    expect(canonicalAnswer("000")).toBe("0");
    expect(canonicalAnswer("-0")).toBe("0");
    expect(canonicalAnswer("-000")).toBe("0");
    expect(canonicalAnswer("  text  ")).toBe("text");
    expect(canonicalAnswer("+42")).toBe("+42");
    expect(canonicalAnswer("42.0")).toBe("42.0");
    expect(() => canonicalAnswer(42)).toThrow("An answer must be text.");
    expect(() => canonicalAnswer("")).toThrow("An answer is required.");
    expect(() => canonicalAnswer("   ")).toThrow("An answer is required.");
  });

  test("treats an integer form as numeric and does not throw otherwise", () => {
    expect(isNumericAnswer("042")).toBe(true);
    expect(isNumericAnswer("  -7 ")).toBe(true);
    expect(isNumericAnswer("0")).toBe(true);
    expect(isNumericAnswer("+42")).toBe(false);
    expect(isNumericAnswer("42.0")).toBe(false);
    expect(isNumericAnswer("")).toBe(false);
    expect(isNumericAnswer("   ")).toBe(false);
    expect(isNumericAnswer("abc")).toBe(false);
    expect(isNumericAnswer(null)).toBe(false);
    expect(isNumericAnswer(42)).toBe(false);
  });
});

describe("guess warnings", () => {
  test("refuses an empty answer", () => {
    expect(assessGuess("  ", [])).toEqual({
      numeric: false,
      offered: ["correct", "incorrect"],
      accepted: false,
      acceptedAnswer: null,
      warning: "An answer is required.",
      record: false,
    });
  });

  test("matches an incorrect guess by canonical form", () => {
    const guesses = [{ answer: "042", verdict: "incorrect" }];
    const assessment = assessGuess("42", guesses);
    expect(assessment.warning).toBe("This answer is already incorrect.");
    expect(assessment.record).toBe(false);
    expect(assessment.numeric).toBe(true);
    expect(assessment.offered).toEqual(["correct", "incorrect", "high", "low"]);
    expect(assessGuess("  nope ", [{ answer: "nope", verdict: "incorrect" }])).toMatchObject({
      numeric: false,
      offered: ["correct", "incorrect"],
      warning: "This answer is already incorrect.",
      record: false,
    });
    expect(assessGuess("43", guesses).record).toBe(true);
  });

  test("warns at or above a numeric high and ignores a non-numeric high", () => {
    const guesses = [
      { answer: "50", verdict: "high" },
      { answer: "many", verdict: "high" },
    ];
    expect(assessGuess("50", guesses)).toMatchObject({
      warning: "This answer is at or above a known high.",
      record: false,
    });
    expect(assessGuess("51", guesses).record).toBe(false);
    expect(assessGuess("49", guesses)).toMatchObject({ warning: null, record: true });
    expect(assessGuess("1000", [{ answer: "many", verdict: "high" }])).toMatchObject({
      warning: null,
      record: true,
    });
  });

  test("compares highs as BigInt, past the safe integer range", () => {
    const high = "9007199254740993";
    const guesses = [{ answer: high, verdict: "high" }];
    expect(assessGuess("9007199254740992", guesses).record).toBe(true);
    expect(assessGuess(high, guesses).record).toBe(false);
  });

  test("warns at or below a numeric low", () => {
    const guesses = [{ answer: "010", verdict: "low" }];
    expect(assessGuess("10", guesses)).toMatchObject({
      warning: "This answer is at or below a known low.",
      record: false,
    });
    expect(assessGuess("9", guesses).record).toBe(false);
    expect(assessGuess("11", guesses)).toMatchObject({ warning: null, record: true });
  });

  test("warns when a numeric answer breaks both bounds", () => {
    const guesses = [
      { answer: "10", verdict: "high" },
      { answer: "30", verdict: "low" },
      { answer: "nope", verdict: "other" },
    ];
    expect(assessGuess("20", guesses)).toMatchObject({
      warning: "This answer is at or above a known high and at or below a known low.",
      record: false,
    });
    expect(assessGuess("abc", guesses)).toMatchObject({
      numeric: false,
      offered: ["correct", "incorrect"],
      warning: null,
      record: true,
    });
  });

  test("shows a known correct answer as already accepted", () => {
    const guesses = [
      { answer: "042", verdict: "correct" },
      { answer: "99", verdict: "correct" },
    ];
    expect(assessGuess("42", guesses)).toMatchObject({
      accepted: true,
      acceptedAnswer: "42",
      warning: null,
      record: false,
    });
    expect(assessGuess("7", guesses)).toMatchObject({
      accepted: false,
      acceptedAnswer: "42",
      warning: null,
      record: true,
    });
  });

  test("prefers an incorrect match over a bound", () => {
    expect(
      assessGuess("50", [
        { answer: "50", verdict: "incorrect" },
        { answer: "40", verdict: "high" },
      ]).warning,
    ).toBe("This answer is already incorrect.");
  });
});

describe("recordGuess", () => {
  test("refuses high and low for a non-numeric answer", () => {
    withStore((store) => {
      const body = { year: 2025, day: 1, part: 1 as const, answer: "abc", verdict: "high" };
      expect(() => recordGuess(store, recordedAt, body)).toThrow("High and low are only for a numeric answer.");
      expect(() => recordGuess(store, recordedAt, { ...body, verdict: "low" })).toThrow(
        "High and low are only for a numeric answer.",
      );
      expect(() => recordGuess(store, recordedAt, { ...body, verdict: "maybe" })).toThrow(
        "A verdict must be correct, incorrect, high, or low.",
      );
      expect(store.guesses(2025, 1, 1)).toEqual([]);
    });
  });

  test("does not add a duplicate incorrect row and does add a new one", () => {
    withStore((store) => {
      store.putGuess({
        year: 2025,
        day: 1,
        part: 1,
        answer: "42",
        verdict: "incorrect",
        recordedAt,
      });
      const duplicate = recordGuess(store, recordedAt, {
        year: 2025,
        day: 1,
        part: 1,
        answer: "042",
        verdict: "incorrect",
      });
      expect(duplicate).toEqual({ ok: false, warning: "This answer is already incorrect." });
      expect(store.guesses(2025, 1, 1)).toHaveLength(1);

      const added = recordGuess(store, "2025-12-04T06:05:00.000Z", {
        year: 2025,
        day: 1,
        part: 1,
        answer: "007",
        verdict: "incorrect",
      });
      expect(added).toEqual({
        ok: true,
        guesses: [
          { year: 2025, day: 1, part: 1, answer: "42", verdict: "incorrect", recordedAt },
          {
            year: 2025,
            day: 1,
            part: 1,
            answer: "7",
            verdict: "incorrect",
            recordedAt: "2025-12-04T06:05:00.000Z",
          },
        ],
      });
    });
  });

  test("does not store a guess past a known high", () => {
    withStore((store) => {
      store.putGuess({
        year: 2025,
        day: 1,
        part: 1,
        answer: "50",
        verdict: "high",
        recordedAt,
      });
      const refused = recordGuess(store, recordedAt, {
        year: 2025,
        day: 1,
        part: 1,
        answer: "50",
        verdict: "correct",
      });
      expect(refused).toEqual({ ok: false, warning: "This answer is at or above a known high." });
      expect(store.guesses(2025, 1, 1)).toHaveLength(1);
    });
  });

  test("reports an already accepted answer without inserting another row", () => {
    withStore((store) => {
      store.putGuess({
        year: 2025,
        day: 1,
        part: 1,
        answer: "42",
        verdict: "correct",
        recordedAt,
      });
      const again = recordGuess(store, recordedAt, {
        year: 2025,
        day: 1,
        part: 1,
        answer: "042",
        verdict: "correct",
      });
      expect(again).toEqual({ ok: false, warning: "This answer is already recorded." });
      expect(store.guesses(2025, 1, 1)).toHaveLength(1);
    });
  });
});

describe("guess panel", () => {
  test("offers high and low only for a numeric draft and disables a blocked one", () => {
    const doc = fakeDocument();
    const open = guessPanel(doc, { draft: "abc", guesses: [], disabled: false });
    expect(open.className).toBe("guess-box");
    expect(texts(open, "label")).toEqual(["Guess"]);
    expect(texts(open, "button")).toEqual(["Correct", "Incorrect"]);
    expect(verdicts(open)).toEqual(["correct", "incorrect"]);
    const input = walk(open).find((node) => node.id === "guess-answer");
    expect(input?.value).toBe("abc");
    expect(input?.autocomplete).toBe("off");
    expect(input?.disabled).toBe(false);
    expect(walk(open).find((node) => node.id === "guess-warning")).toMatchObject({
      textContent: "",
      hidden: true,
    });
    expect(walk(open).filter((node) => node.tag === "button").every((node) => node.disabled === false)).toBe(true);

    const blocked = guessPanel(doc, {
      draft: "042",
      guesses: [{ answer: "42", verdict: "incorrect" }],
      disabled: false,
    });
    expect(texts(blocked, "button")).toEqual(["Correct", "Incorrect", "High", "Low"]);
    expect(walk(blocked).filter((node) => node.tag === "button").every((node) => node.disabled)).toBe(true);
    expect(walk(blocked).find((node) => node.id === "guess-warning")?.textContent).toBe(
      "This answer is already incorrect.",
    );

    const accepted = guessPanel(doc, {
      draft: "7",
      guesses: [{ answer: "042", verdict: "correct" }],
      disabled: true,
    });
    expect(walk(accepted).find((node) => node.className === "guess-accepted")?.textContent).toBe(
      "42 is already accepted.",
    );
    expect(walk(accepted).find((node) => node.id === "guess-answer")?.disabled).toBe(true);
  });
});

type Node = {
  tag: string;
  id: string;
  className: string;
  textContent: string;
  type: string;
  value: string;
  disabled: boolean;
  hidden: boolean;
  autocomplete: string;
  dataset: Record<string, string>;
  children: Node[];
  append: (...nodes: Array<Node | string>) => void;
  setAttribute: (name: string, value: string) => void;
};

function fakeDocument() {
  return {
    createElement(tag: string) {
      return element(tag);
    },
  };
}

function element(tag: string): Node {
  const node: Node = {
    tag,
    id: "",
    className: "",
    textContent: "",
    type: "",
    value: "",
    disabled: false,
    hidden: false,
    autocomplete: "",
    dataset: {},
    children: [],
    append(...nodes) {
      for (const child of nodes) {
        if (typeof child === "string") this.textContent += child;
        else this.children.push(child);
      }
    },
    setAttribute(name, value) {
      if (name === "data-verdict") this.dataset.verdict = value;
      if (name === "autocomplete") this.autocomplete = value;
    },
  };
  return node;
}

function walk(node: Node): Node[] {
  return [node, ...node.children.flatMap((child) => walk(child))];
}

function texts(root: Node, tag: string): string[] {
  return walk(root)
    .filter((node) => node.tag === tag)
    .map((node) => node.textContent);
}

function verdicts(root: Node): string[] {
  return walk(root)
    .filter((node) => node.tag === "button")
    .map((node) => node.dataset.verdict ?? "");
}

function withStore(run: (store: Store) => void): void {
  const dir = mkdtempSync(join(tmpdir(), "aoc-guess-"));
  const store = openStore(join(dir, "advent.db"));
  try {
    run(store);
  } finally {
    store.close();
    rmSync(dir, { recursive: true, force: true });
  }
}
