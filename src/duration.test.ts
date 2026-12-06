import { describe, expect, test } from "vitest";
import { formatDuration } from "../public/duration.js";

describe("formatDuration", () => {
	test("picks a unit that keeps the number near one or more", () => {
		expect(formatDuration(0)).toBe("0 ms");
		expect(formatDuration(0.000001)).toBe("1 ns");
		expect(formatDuration(0.0004)).toBe("400 ns");
		expect(formatDuration(0.001)).toBe("1 µs");
		expect(formatDuration(0.4)).toBe("400 µs");
		expect(formatDuration(1)).toBe("1 ms");
		expect(formatDuration(12.34)).toBe("12.3 ms");
		expect(formatDuration(999)).toBe("999 ms");
		expect(formatDuration(999.6)).toBe("1 second");
		expect(formatDuration(1000)).toBe("1 second");
		expect(formatDuration(1200)).toBe("1.2 seconds");
		expect(formatDuration(1500)).toBe("1.5 seconds");
		expect(formatDuration(59_960)).toBe("1 minute");
		expect(formatDuration(60_000)).toBe("1 minute");
		expect(formatDuration(90_000)).toBe("1.5 minutes");
		expect(formatDuration(3_600_000)).toBe("1 hour");
		expect(formatDuration(5_400_000)).toBe("1.5 hours");
	});

	test("refuses a duration that is not a non-negative number", () => {
		expect(formatDuration(-1)).toBe("");
		expect(formatDuration(Number.NaN)).toBe("");
		expect(formatDuration(Number.POSITIVE_INFINITY)).toBe("");
	});
});
