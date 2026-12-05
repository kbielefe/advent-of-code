import { describe, expect, test } from "vitest";
import { officialFailure, officialStatus, testTally } from "../public/tally.js";

describe("official status", () => {
	test("a clean run passes, a known wrong answer fails, and a stopped run stays not run", () => {
		expect(officialStatus(null, [])).toBe("not-run");
		expect(officialStatus({ reason: "fixtures", answer: null }, [])).toBe("not-run");
		expect(officialStatus({ reason: "pass", answer: "42" }, [])).toBe("passed");
		expect(officialStatus({ reason: "pass", answer: "42" }, [{ answer: "42", verdict: "correct" }])).toBe("passed");
		expect(officialStatus({ reason: "pass", answer: "7" }, [{ answer: "42", verdict: "correct" }])).toBe("failed");
		expect(officialFailure({ reason: "pass", answer: "7" }, [{ answer: "42", verdict: "correct" }])).toBe(
			"This answer does not match the accepted one.",
		);
		expect(officialStatus({ reason: "pass", answer: "3" }, [{ answer: "10", verdict: "low" }])).toBe("failed");
		expect(officialStatus({ reason: "compile", output: "no" }, [])).toBe("failed");
	});

	test("counts skipped selections, failures, and the official input", () => {
		const fixtures = [{ name: "small" }, { name: "edge" }];
		expect(testTally(fixtures, { fixtures: { small: true, edge: false }, official: true }, null, "not-run", true)).toEqual({
			passed: 0,
			failed: 0,
			skipped: 3,
		});
		expect(
			testTally(
				fixtures,
				{ fixtures: { small: true, edge: true }, official: true },
				{ fixtures: [{ name: "small", ok: true }, { name: "edge", ok: false }] },
				"passed",
				true,
			),
		).toEqual({ passed: 2, failed: 1, skipped: 0 });
	});
});
