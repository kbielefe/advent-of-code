import type { ScaffoldFile, ScaffoldFixture, Store } from "./store";

/** A day that is not an Advent of Code puzzle. Its files live in the store. */
export const sampleScope = "sample";

const parseSource = `module Parse (Input(..), parse) where

data Input = Input { rows :: [[Char]] }

parse :: String -> Input
parse source = Input (lines source)
`;

const solveSource = `module Solve (answer, part2, step) where

import Parse (Input)

-- Stubs the human replaces. They compile and do not solve a puzzle.
step :: Input -> Input
step input = input

answer :: Input -> Int
answer _ = 0

part2 :: Input -> Int
part2 _ = 0
`;

const exportSource = `{-# LANGUAGE ForeignFunctionInterface #-}

module Export where

import Parse (Input(..), parse)
import Solve (answer, part2, step)

foreign export ccall "parse_rows" parseRows :: Int
foreign export ccall "answer" answerExport :: Int
foreign export ccall "part2" part2Export :: Int
foreign export ccall "step_rows" stepRows :: Int

sample :: Input
sample = parse ".\\n#\\n"

parseRows :: Int
parseRows = length (rows sample)

answerExport :: Int
answerExport = answer sample

part2Export :: Int
part2Export = part2 sample

stepRows :: Int
stepRows = length (rows (step sample))
`;

const drawSource = `import { mountGrid } from "/grid.js";

const frames = [{ cells: [["."], ["#"]], marker: { row: 1, col: 0 } }];

export function mount(root) {
	return mountGrid(root, { frames });
}
`;

const files: ScaffoldFile[] = [
	{ scope: sampleScope, path: "Parse.hs", role: "generated", source: parseSource },
	{ scope: sampleScope, path: "Solve.hs", role: "human", source: solveSource },
	{ scope: sampleScope, path: "Export.hs", role: "generated", source: exportSource },
	{ scope: sampleScope, path: "Draw.js", role: "generated", source: drawSource },
];

/** Example rows for the sample. They are not written into the Haskell or the drawing. */
const fixtures: ScaffoldFixture[] = [
	{ scope: sampleScope, part: 1, name: "two-marks", input: "a.\nb.\n", expected: "0" },
	{ scope: sampleScope, part: 2, name: "two-marks", input: "a.\nb.\n", expected: "0" },
];

/** Write the sample files and its fixtures into the store. */
export function installSample(store: Store): void {
	for (const file of files) store.putScaffoldFile(file);
	for (const fixture of fixtures) store.putScaffoldFixture(fixture);
}
