import { assessGuess, canonicalAnswer } from "./guesses.js";

/**
 * Official input, at a glance.
 * A clean run passes. A known wrong answer, a value past a known bound,
 * or a value other than the accepted answer fails. Anything that did not
 * run stays not-run, including a fixture failure that stopped the official input.
 * @param {{ reason?: string, answer?: string | null, output?: string } | null | undefined} result
 * @param {{ answer: string, verdict: string }[]} guesses
 * @returns {"not-run" | "failed" | "passed"}
 */
export function officialStatus(result, guesses) {
	if (!result) return "not-run";
	if (result.reason === "compile" || result.reason === "official") return "failed";
	if (result.reason !== "pass" || typeof result.answer !== "string") return "not-run";
	let assessment;
	try {
		assessment = assessGuess(result.answer, Array.isArray(guesses) ? guesses : []);
	} catch {
		return "passed";
	}
	if (assessment.accepted) return "passed";
	if (assessment.acceptedAnswer !== null && canonicalAnswer(result.answer) !== assessment.acceptedAnswer) return "failed";
	if (assessment.record === false && assessment.warning && assessment.warning !== "An answer is required.") return "failed";
	return "passed";
}

/**
 * Why an official failure is a failure. Empty when it passed or did not run.
 * @param {{ reason?: string, answer?: string | null, output?: string } | null | undefined} result
 * @param {{ answer: string, verdict: string }[]} guesses
 */
export function officialFailure(result, guesses) {
	if (officialStatus(result, guesses) !== "failed") return "";
	if (result?.reason === "compile") return "The compile failed.";
	if (result?.reason === "official") return result.output || "The official input did not run.";
	if (typeof result?.answer !== "string") return "";
	const assessment = assessGuess(result.answer, Array.isArray(guesses) ? guesses : []);
	if (assessment.acceptedAnswer !== null && !assessment.accepted) return "This answer does not match the accepted one.";
	return assessment.warning ?? "";
}

/**
 * Selected tests that ran, plus the official input when it is downloaded.
 * A selected test that did not run counts as skipped.
 * @param {{ name: string }[]} fixtures
 * @param {{ fixtures?: Record<string, boolean>, official?: boolean } | undefined} picked
 * @param {{ fixtures?: { name: string, ok: boolean }[] } | null | undefined} result
 * @param {"not-run" | "failed" | "passed"} official
 * @param {boolean} hasInput
 */
export function testTally(fixtures, picked, result, official, hasInput) {
	let passed = 0;
	let failed = 0;
	let skipped = 0;
	const judged = new Map((result?.fixtures ?? []).map((fixture) => [fixture.name, fixture.ok === true]));
	for (const fixture of fixtures) {
		const selected = picked?.fixtures?.[fixture.name] !== false;
		if (!selected) {
			skipped += 1;
			continue;
		}
		const outcome = judged.get(fixture.name);
		if (outcome === true) passed += 1;
		else if (outcome === false) failed += 1;
		else skipped += 1;
	}
	if (hasInput) {
		const selected = picked?.official !== false;
		if (!selected || official === "not-run") skipped += 1;
		else if (official === "passed") passed += 1;
		else failed += 1;
	}
	return { passed, failed, skipped };
}

const STATUS_LABEL = { "not-run": "Not run", failed: "Failed", passed: "Passed" };

export function officialLabel(status) {
	return STATUS_LABEL[status] ?? "Not run";
}
