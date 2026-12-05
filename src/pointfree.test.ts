import { describe, expect, test } from "vitest";
import { pointfreeQuery } from "./pointfree";

describe("pointfree query", () => {
	test("collapses whitespace and refuses a blank expression", () => {
		expect(pointfreeQuery("  f   x\n=\tx + 1  ")).toEqual({ ok: true, query: "f x = x + 1" });
		expect(pointfreeQuery(" \n\t ")).toEqual({ ok: false, message: "An expression is required." });
	});

	test("refuses an expression past 4000 bytes", () => {
		expect(pointfreeQuery("f".repeat(4000))).toEqual({ ok: true, query: "f".repeat(4000) });
		expect(pointfreeQuery("f".repeat(4001))).toEqual({ ok: false, message: "That expression is too long." });
	});
});
