import { assessGuess, canonicalAnswer } from "../public/guesses.js";
import type { Part, Store } from "./store";

export function recordGuess(
  store: Store,
  recordedAt: string,
  body: { year: number; day: number; part: Part; answer: string; verdict: string },
) {
  const prior = store.guesses(body.year, body.day, body.part);
  const assessment = assessGuess(body.answer, prior);
  const verdict = body.verdict;
  if (verdict !== "correct" && verdict !== "incorrect" && verdict !== "high" && verdict !== "low") {
    throw new Error("A verdict must be correct, incorrect, high, or low.");
  }
  if (!assessment.offered.includes(verdict)) {
    throw new Error("High and low are only for a numeric answer.");
  }
  if (!assessment.record) {
    return { ok: false as const, warning: assessment.warning ?? "This answer is already recorded." };
  }
  store.putGuess({
    year: body.year,
    day: body.day,
    part: body.part,
    answer: canonicalAnswer(body.answer),
    verdict,
    recordedAt,
  });
  return { ok: true as const, guesses: store.guesses(body.year, body.day, body.part) };
}
