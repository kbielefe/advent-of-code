# Product

<!-- impeccable:product-schema 1 -->

## Platform

web

## Users

Karl Bielefeldt, working alone. He solves one Advent of Code day at a time in this repository.

A second audience exists only for the static site: a visitor who opens a published year and day and reads the scenario picture and the Haskell.

## Product Purpose

Keep the Haskell for a day beside the older Scala years, download that day's page and input into a local database, and publish a static page of the picture and the source.

Success for a day is source in that year's directory, the page and the official input stored locally, a scenario picture, and a regenerated `docs/` page.

## Positioning

Puzzle code is Haskell. The 2015–2024 Scala solutions stay where they are. A Haskell CLI downloads a part page and the official input. The model may write a scenario picture. It does not produce the answer or a working solver.

The site shows the picture and the highlighted source. It does not run the solution.

The CLI is download-only. It never submits to adventofcode.com and it never calls a leaderboard.

## Operating Context

Unlock is midnight US Eastern, 05:00 UTC. The CLI does not ask the site whether the puzzle is up. The length of an event is data. 2025 and 2026 each have 12 days.

Work continues in this repo on master. The `haskell` branch is history.

Puzzle prose and personal inputs stay in the gitignored local store `advent.db`. The page generator copies a published day's puzzle title, generated picture, `Solve.hs`, and `Parse.hs` into `docs/`. Part 2 is a second download of the page, after part 1.

The public page uses the Workshop wordmark. A different name for the site is still open.

## Capabilities and Constraints

The only adventofcode.com requests are GET of a day's page, at most once per part, and GET of that day's input, at most once. No submit, no leaderboard, no polling, no other path, no other host. There is no automatic retry. A 429, a `Retry-After` header, or a spent `RateLimit` header is honored, and that wait survives a restart. The two GETs are not spaced by a fixed timer. The User-Agent names Karl and this tool.

The host installs Podman and builds the repo's GHC wasm image. It does not install ghc-wasm-meta, Nix, GHCup, or a `~/.ghc-wasm` toolchain. Compiling a day mounts the source and writes a wasm artifact. The download CLI is a separate native program built with Debian's GHC inside Podman.

Private leaderboards are out of scope.

## Brand Commitments

The public site is named Workshop until a different name is chosen. Its look is taken from ~/source/who-do-i-have: a cream page, a Christmas red header, a gold rule, green accents, Mountains of Christmas for the day title and the wordmark, Inter for the year and labels, a monospace face for source, and Bootstrap-icon snow that is hidden when the user prefers reduced motion. It does not copy adventofcode.com's design or its name.

The public site shows the puzzle title and the generated picture, and it does not republish puzzle prose or inputs.

## Evidence on Hand

Haskell for 2025 and 2026 is in those year directories. The download CLI is `haskell/cli`. The pinned compiler image is `haskell/toolchain`. The static site is `docs/`. Decisions are recorded on Ariadne task 23aba13f-1b4e-4cf9-ab94-00d3f4c4233a.

No real adventofcode.com session id is stored in the repo. Puzzle prose and personal inputs are absent from git and must not be invented into the product record or into anything published.

## Product Principles

- One day is the unit of work, and the event length is data.
- The CLI may fetch a page and an input. It does not solve, submit, or poll.
- Anything that came from the puzzle stays in the local store.
- The public page shows the picture and the source.

## Accessibility & Inclusion

Snow is hidden when the user prefers reduced motion. The page is English.
