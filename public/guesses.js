/** Local guess checks. This file does not call adventofcode.com. */

/**
 * @typedef {"correct" | "incorrect" | "high" | "low"} GuessVerdict
 * @typedef {{ answer: string, verdict: string }} StoredGuess
 * @typedef {{
 *   numeric: boolean,
 *   offered: string[],
 *   accepted: boolean,
 *   acceptedAnswer: string | null,
 *   warning: string | null,
 *   record: boolean,
 * }} GuessAssessment
 */

const INTEGER = /^-?\d+$/;
const VERDICTS = new Set(["correct", "incorrect", "high", "low"]);
const VERDICT_LABEL = {
	correct: "Correct",
	incorrect: "Incorrect",
	high: "High",
	low: "Low",
};

/**
 * @param {unknown} answer
 * @returns {string}
 */
export function canonicalAnswer(answer) {
	if (typeof answer !== "string") throw new Error("An answer must be text.");
	const trimmed = answer.trim();
	if (trimmed === "") throw new Error("An answer is required.");
	if (!INTEGER.test(trimmed)) return trimmed;
	return BigInt(trimmed).toString();
}

/**
 * @param {unknown} answer
 * @returns {boolean}
 */
export function isNumericAnswer(answer) {
	if (typeof answer !== "string") return false;
	return INTEGER.test(answer.trim());
}

/**
 * @param {unknown} answer
 * @param {StoredGuess[]} guesses
 * @returns {GuessAssessment}
 */
export function assessGuess(answer, guesses) {
	let canonical;
	try {
		canonical = canonicalAnswer(answer);
	} catch (error) {
		if (error instanceof Error && error.message === "An answer is required.") {
			return {
				numeric: false,
				offered: ["correct", "incorrect"],
				accepted: false,
				acceptedAnswer: null,
				warning: "An answer is required.",
				record: false,
			};
		}
		throw error;
	}

	const numeric = isNumericAnswer(answer);
	const offered = numeric
		? ["correct", "incorrect", "high", "low"]
		: ["correct", "incorrect"];
	const rows = known(guesses);
	const acceptedAnswer = rows.find((row) => row.verdict === "correct")?.answer ?? null;
	const accepted = acceptedAnswer !== null && acceptedAnswer === canonical;

	let warning = null;
	let record = true;
	if (accepted) {
		record = false;
	} else if (rows.some((row) => row.verdict === "incorrect" && row.answer === canonical)) {
		warning = "This answer is already incorrect.";
		record = false;
	} else if (numeric) {
		const value = BigInt(canonical);
		let high = false;
		let low = false;
		for (const row of rows) {
			if (!row.numeric) continue;
			const bound = BigInt(row.answer);
			if (row.verdict === "high" && value >= bound) high = true;
			if (row.verdict === "low" && value <= bound) low = true;
		}
		if (high && low) {
			warning = "This answer is at or above a known high and at or below a known low.";
			record = false;
		} else if (high) {
			warning = "This answer is at or above a known high.";
			record = false;
		} else if (low) {
			warning = "This answer is at or below a known low.";
			record = false;
		}
	}

	return { numeric, offered, accepted, acceptedAnswer, warning, record };
}

/**
 * @param {StoredGuess[] | null | undefined} guesses
 */
function known(guesses) {
	const rows = [];
	for (const guess of guesses ?? []) {
		if (!VERDICTS.has(guess?.verdict)) continue;
		let answer;
		try {
			answer = canonicalAnswer(guess.answer);
		} catch {
			continue;
		}
		rows.push({ answer, verdict: guess.verdict, numeric: isNumericAnswer(guess.answer) });
	}
	return rows;
}

/**
 * @param {{ createElement: (tag: string) => any }} doc
 * @param {{ draft: string, guesses: StoredGuess[], disabled: boolean }} spec
 */
export function guessPanel(doc, spec) {
	const assessment = assessGuess(spec.draft, spec.guesses);
	const box = doc.createElement("div");
	box.className = "guess-box";

	if (assessment.acceptedAnswer !== null) {
		const accepted = doc.createElement("p");
		accepted.className = "guess-accepted";
		accepted.textContent = `${assessment.acceptedAnswer} is already accepted.`;
		box.append(accepted);
	}

	const label = doc.createElement("label");
	const input = doc.createElement("input");
	input.id = "guess-answer";
	input.type = "text";
	input.autocomplete = "off";
	input.setAttribute?.("autocomplete", "off");
	input.value = spec.draft;
	input.disabled = spec.disabled === true;
	label.append("Guess", input);

	const verdicts = doc.createElement("div");
	verdicts.className = "guess-verdicts";
	const locked = spec.disabled === true || assessment.record === false || spec.draft.trim() === "";
	for (const verdict of assessment.offered) {
		const button = doc.createElement("button");
		button.type = "button";
		button.setAttribute?.("data-verdict", verdict);
		if (button.dataset) button.dataset.verdict = verdict;
		button.textContent = VERDICT_LABEL[verdict];
		button.disabled = locked;
		verdicts.append(button);
	}

	const warning = doc.createElement("p");
	warning.id = "guess-warning";
	warning.className = "guess-warning";
	warning.textContent = assessment.warning ?? "";
	warning.hidden = warning.textContent === "";

	box.append(label, verdicts, warning);
	return box;
}
