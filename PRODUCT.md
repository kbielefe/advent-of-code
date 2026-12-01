# Product

<!-- impeccable:product-schema 1 -->

## Platform

web

## Users

Karl Bielefeldt, working alone. The local app is a single-operator tool. He uses it at the machine that holds this repo, on one Advent of Code day at a time.

A second audience exists only for the separate static site: a visitor who picks a published year and day, pastes an input, and watches that day's visualization. That site does not call adventofcode.com.

## Product Purpose

A local workshop for working an Advent of Code day, and a separate static site that only plays a published visualization.

The workshop counts down to unlock on a local clock, downloads that day's page and input when asked, and has a model scaffold the day. Karl writes the puzzle algorithm. The app runs his code in the browser. He copies an answer, submits it on adventofcode.com himself, and records the verdict here.

Success for a day is a scaffold he accepts, fixtures that pass, an official-input answer he can copy, and a recorded verdict. The first rehearsal is one 2025 day, end to end, then a stop to decide what changes before the remaining days, a broader helper library, and the public site.

## Positioning

The model scaffolds and does not solve. It may write the title, a parser, types, answer stubs, intermediate step stubs, fixtures for the full examples and for those steps, a prompt for the scenario picture, and an animation of the process the puzzle states. The animation plays an extracted example, the official input, or text the person pastes. It does not fill in the stubs. The app then requests that picture. It does not produce the answer or a working solver, and a later scaffold does not overwrite a file the human has edited.

Puzzle code is Haskell, compiled with GHC's wasm backend inside a Podman image defined in this repo, and run in the browser. The runner and the visualizations are TypeScript. Local puzzle data is SQLite.

The app is download-only. It never submits to adventofcode.com and it never calls a leaderboard.

## Operating Context

Unlock is midnight US Eastern, 05:00 UTC. The countdown does not ask the site whether the puzzle is up. The length of an event is data. 2025 and 2026 each have 12 days.

Work continues in this repo on master. The `haskell` branch is history. The 2015–2024 Scala solutions stay where they are and this workspace does not run them.

Puzzle prose, personal inputs, examples, generated pictures, and fixtures stay in the gitignored local store `advent.db`. Scratch inputs are named local inputs and do not replace the cached official input. Part 2 is a second download of the page, after part 1, and only adds part 2 scaffolding.

Karl accepts a diff of a scaffold before it is written. While the model works, the page shows its thinking. The local server calls the xAI API at `https://api.x.ai/v1`. The key is in the local database, and the page asks for it.

He copies the shown answer and submits it on adventofcode.com, then records correct, incorrect, high, or low. High and low apply when the answer is numeric. The app remembers every guess and warns when a guess is already known to be wrong.

The public site's name is undecided.

## Capabilities and Constraints

The only adventofcode.com requests are GET of a day's page, at most once per part, and GET of that day's input, at most once. No submit, no leaderboard, no polling, no other path, no other host. There is no automatic retry. A 429, a `Retry-After` header, or a spent `RateLimit` header is honored, and that wait survives a restart. The two GETs are not spaced by a fixed timer. The User-Agent names Karl and this tool.

The host installs Podman and builds the repo's GHC wasm image. It does not install ghc-wasm-meta, Nix, GHCup, or a `~/.ghc-wasm` toolchain. Compiling a day mounts the source and writes the wasm artifact. The browser runs that artifact.

On a scaffolded day, the working surface is one day. Karl edits the answer and step stubs, with syntax highlighting. The parser, the types, and the generated fixtures are visible there and are not editable there. Run is explicit. The editor stays locked until that compile and the fixture run finish, so the result matches the code on screen. When the fixtures pass, the same surface shows the answer for the cached official input, ready to copy. The day's animation is a separate surface. The public visualization site is out of this surface.

Private leaderboards are out of scope.

## Brand Commitments

The local app is named Workshop. Its look is taken from ~/source/who-do-i-have: a cream page, a Christmas red header, a gold rule, green accents, Mountains of Christmas for the day title and the wordmark, Inter for the year, dialog titles, labels, body, and the rendered puzzle part, a monospace face for code and for a stored page that has no article, and Bootstrap-icon snow that is hidden when the user prefers reduced motion. It does not copy adventofcode.com's design or its name.

A day's animation is free-form and reuses shared pieces. The first shared piece is a grid with cells, a marker, and playback. That grid is the picture when the puzzle state is a field of cells, and it must run both in the local app and on the static site. Another shape is drawn on its own.

Puzzle text and inputs are not republished.

## Evidence on Hand

The workshop page is `public/index.html`, served at http://127.0.0.1:4173. A sample reactor lives at `haskell/answer/Answer.hs` and is loaded at http://127.0.0.1:4173/haskell. The pinned toolchain is `haskell/toolchain`. Decisions are recorded on Ariadne task 23aba13f-1b4e-4cf9-ab94-00d3f4c4233a.

No real adventofcode.com session id is stored in the repo. Puzzle prose and personal inputs are absent from git and must not be invented into the product record or into anything published.

## Product Principles

- The model prepares the day. Karl writes the algorithm.
- One day is the unit of work, and the event length is data.
- The app may fetch a page and an input. It does not solve, submit, or poll.
- Anything that came from the puzzle stays in the local store.
- One 2025 day is rehearsed end to end before the rest of the system is generalized.

## Accessibility & Inclusion

Snow is hidden when the user prefers reduced motion. The workshop is a local, single-operator, English interface.
