# advent-of-code

Karl Bielefeldt's Advent of Code solutions.

The `2015`–`2024` directories are Scala solutions kept as history. `2025` and `2026` are Haskell. Each day is a directory with `Parse.hs` and `Solve.hs`. Shared modules live in `haskell/lib`.

## Automation

This repo follows the [automation guidelines](https://www.reddit.com/r/adventofcode/wiki/faqs/automation) on the [/r/adventofcode](https://www.reddit.com/r/adventofcode) community wiki.

`haskell/cli/aoc download YEAR DAY` GETs that day's page and, for part 1, the official input. `--part 2` GETs the page again after part 1 is stored. A part page is fetched at most once, and the input at most once. The program never submits, and it calls no other adventofcode.com path, including leaderboards. Those two GETs are not spaced by a timer. There is no automatic retry. A 429, a `Retry-After` header, or a `RateLimit` header that says the quota is spent is honored, and that wait survives a restart. The once-every-15-minutes figure in the wiki is the private-leaderboard API's own limit. The User-Agent names Karl and this tool:

```
advent-of-code (https://github.com/kbielefe/advent-of-code) by Karl Bielefeldt <karl.bielefeldt@gmail.com>
```

Puzzle prose, inputs, and the adventofcode.com session id stay out of git. They live in the local SQLite database `advent.db`. A published day in `docs/` copies that day's puzzle title, generated picture, `Solve.hs`, and `Parse.hs`.

```sh
haskell/cli/aoc session
haskell/cli/aoc download 2026 7
haskell/cli/aoc download 2026 7 --part 2
```

`session` reads the hex cookie value from stdin and stores it. A download does not ask for it. `AOC_NOW` set to an ISO time is the clock those commands use. Build the program with `haskell/cli/build.sh`. That uses Podman and Debian's GHC. It does not change the puzzle-compiler image.

## Haskell

Puzzle code compiles inside a Podman image. The host installs Podman and builds that image. It does not install GHC. The image is Debian's x86-64 GHC, pinned in `haskell/toolchain`.

```sh
haskell/toolchain/build.sh
haskell/compile 2026/1/Solve.hs
haskell/compile haskell/hello/Main.hs
```

`haskell/compile FILE.hs` typechecks the file. When the module defines `main`, it also writes an x86-64 executable next to the source. The image also contains `vector` 0.13.2.0, `hashable` 1.5.1.0, `unordered-containers` 0.2.21.1, `megaparsec` 9.8.3, `split` 0.2.5.1, `extra` 1.8.1, `integer-roots` 1.0.4.0, and `linearEqSolver` 2.4. A solution imports those directly. The versions and the image build step are in `haskell/toolchain`.

`./run YEAR DAY official` reads that official input from `advent.db` and writes it to `YEAR/DAY/Solve` on stdin. `./run YEAR DAY scratch NAME` does the same for a named scratch input. The executable has to exist already. `./run` starts that executable in the `localhost/aoc-z3:trixie` image, which has Z3 on `PATH`, and prints bash's `time` for the run. SBV calls that `z3` program when a solution uses `linearEqSolver`. The host does not install Z3.

```sh
haskell/compile 2026/8/Solve.hs
./run 2026 8 scratch abcde
./run 2026 8 official
```

Modules shared by days live in `haskell/lib`. `haskell/compile` mounts that directory read-only and adds it to the import path. A file `Search.hs` is `module Search`. A file `Aoc/Grid.hs` is `module Aoc.Grid`. A day imports it by that name.

## Pages

The GitHub page is the `docs/` directory. It shows each published day's scenario picture and the highlighted `Parse.hs` and `Solve.hs`. It does not run the program, and it does not contact adventofcode.com. Puzzle prose and inputs are not in that folder.

Regenerate it with:

```sh
python3 .grok/skills/github-page/scripts/pages.py
```

A scenario picture is generated from the stored puzzle page and written back into `advent.db`. The steps are in `.grok/skills/scenario-image`.
