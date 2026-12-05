import { describe, expect, test } from "vitest";
import { helperCalls } from "./helper-tests";

describe("helper tests", () => {
	test("builds two calls for an Int argument and skips part1", () => {
		const solve = ["module Solve where", "part1 :: String -> Int", "part1 _ = 0", "landed :: Int -> Bool", "landed _ = False", ""].join("\n");
		expect(helperCalls(solve, [], []).map((item) => item.call)).toEqual(["landed 0", "landed 1"]);
	});

	test("skips a function that already has a call, and a free type variable", () => {
		const solve = ["module Solve where", "landed :: Int -> Bool", "landed _ = False", "same :: a -> a", "same x = x", ""].join("\n");
		expect(helperCalls(solve, [], ["landed 0"])).toEqual([]);
	});

	test("skips answer, which a fixture call cannot name", () => {
		const solve = ["module Solve where", "answer :: Int -> [Int]", "answer _ = []", ""].join("\n");
		expect(helperCalls(solve, [], [])).toEqual([]);
	});

	test("uses a data constructor from the parser", () => {
		const solve = ["module Solve where", "count :: Input -> Int", "count _ = 0", ""].join("\n");
		const parser = ["module Parse where", "data Input = Rows [String]", "parse :: String -> Input", "parse = Rows . lines", ""].join("\n");
		expect(helperCalls(solve, [parser], []).map((item) => item.call)).toEqual(["count (Rows [])"]);
	});
});
