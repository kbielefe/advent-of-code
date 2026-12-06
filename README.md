# advent-of-code

Karl Bielefeldt's Advent of Code solutions.

The `2015`–`2024` directories are Scala solutions kept as history. The local app downloads a puzzle so it can be solved here. Its runner is TypeScript. The puzzle solutions are Haskell. Karl submits the answer on adventofcode.com and records the verdict in the app.

## Automation

This repo follows the [automation guidelines](https://www.reddit.com/r/adventofcode/wiki/faqs/automation) on the [/r/adventofcode](https://www.reddit.com/r/adventofcode) community wiki.

The app GETs a day's page at most once per part and the input at most once. It never submits and it calls no other adventofcode.com path, including leaderboards. Those two GETs are not spaced by a timer, so a part page and that day's input can be fetched together. There is no automatic retry. A 429, a `Retry-After` header, or a `RateLimit` header that says the quota is spent is honored, and that wait survives a restart. The once-every-15-minutes figure in the wiki is the private-leaderboard API's own limit. The User-Agent names Karl and this tool:

```
advent-of-code (https://github.com/kbielefe/advent-of-code) by Karl Bielefeldt <karl.bielefeldt@gmail.com>
```

Puzzle prose, inputs, examples, fixtures, guesses, and the adventofcode.com session id stay out of git. They live in the local SQLite database `advent.db`. A published day in `docs/` copies that day's puzzle title, generated picture, `Solve.hs`, `Parse.hs`, and wasm. The workshop page asks for the session cookie when a download needs it. The workshop asks for the xAI key when a scaffold needs it, and that key lives in `advent.db` with the session id. It is not `XAI_API_KEY` in `.env`. The app warns when a guess is already known to be wrong.

Run `npm start` and open http://127.0.0.1:4173. `AOC_NOW` set to an ISO time moves the workshop clock, and downloads use that clock.

## Haskell

Puzzle code compiles to WebAssembly inside a Podman image. The host installs Podman and builds that image. It does not install Nix, GHCup, ghc-wasm-meta, or any other piece of the GHC toolchain, and it does not need a `~/.ghc-wasm` directory. The pinned commit and the build command are in `haskell/toolchain`.

```sh
haskell/toolchain/build.sh
haskell/compile haskell/answer/Answer.hs
```

`haskell/compile FILE.hs` writes `FILE.wasm` next to the source. A file with `foreign export ccall` is linked as a WASI reactor. `Answer.answer` is one such function. Open http://127.0.0.1:4173/haskell after `npm start`. The page loads that wasm file with a WASI shim and shows the function's result.

The image also contains `vector` 0.13.2.0, `hashable` 1.5.1.0, `unordered-containers` 0.2.21.1, `megaparsec` 9.8.3, `split` 0.2.5.1, and `extra` 1.8.1. A solution imports those directly. The versions and the image build step are in `haskell/toolchain`.

Modules shared by days live in `haskell/lib`. `haskell/compile` mounts that directory read-only and adds it to the import path, including when the workshop compiles a day from a temporary directory. A file `Search.hs` is `module Search`. A file `Aoc/Grid.hs` is `module Aoc.Grid`. A day imports it by that name.

## Scaffold

A day's Haskell lives in `advent.db`. The files are `Parse.hs`, `Solve.hs`, and `Export.hs`. Fixtures are rows in that database. A fixture is a full example, or a display-only intermediate call that is not compiled. Both sit in the same list. Stubs are `part1` and `part2`. A later scaffold replaces an unedited `Solve.hs` and leaves an edited one. This layout is not committed.

A compile writes those files to a temporary directory and `haskell/compile` mounts that directory. The directory is removed when the compile finishes. The instructions for the model are `src/scaffold-prompt.md`. The sample day is not a puzzle. Its scope is `sample`, and it compiles with the same Podman image.

On a day whose page is already stored, Scaffold asks the model. Parser, tests, and the picture run at the same time as the solve chat. While that request runs, the page shows how long it has been waiting and the model's thinking as it arrives. When the model starts writing, the page says how many characters have arrived. `Solve.hs` is stored when that chat returns. The day page edits `Solve.hs` and the parser and types. Saving `Parse.hs` marks it edited and rewrites `Export.hs`. An edited `Solve.hs` or `Parse.hs` is left as it is. The picture stage writes one still prompt, then the app requests a square 1k medium image and stores it. Redo asks for the picture again and replaces the stored image. The day page shows it from `advent.db`, and a day without one says so. The model is `grok-4.7` unless `XAI_MODEL` names another one.

## Pages

`npm run pages` rebuilds `docs/` from `advent.db`. It compiles each published day with the Podman image, so the image has to exist on this machine. GitHub Pages can serve the `docs/` folder from `master`. The site does not contact adventofcode.com. It shows the puzzle title, links to that day's page, and runs the wasm on an input the visitor pastes or chooses. Puzzle prose, inputs, examples, and fixtures are not in that folder.

A visualization is optional and hand-written. Put it at `viz/<year>/<day>.js` and export `mount(root, { input, parts })`. `mount` may return a function that stops timers. The workshop shows it as a tab after Code and Test. The published page puts it in a disclosure under the title. A day without that file has neither. The scaffold does not write it.

## Telemetry

`npm start` exports traces, metrics, and logs to the local Alloy OTLP receiver. The default endpoint is `http://127.0.0.1:4318` with `http/protobuf`. A gitignored `.env` can set the standard `OTEL_*` variables. `OTEL_SDK_DISABLED=true` turns export off. Alloy forwards the traces to the local MLflow Default experiment. The app does not send them to MLflow, and it does not set an experiment header. Span names start with `workshop`.

The day poll and static files are not traced. A scaffold chat span records the full system prompt, the user text, and the model response, plus the model, the HTTP status, how long it took, time to response headers, time to the first chunk, chunk count, character counts, and token counts when the API reports them. Every 15 seconds while the request is open, and again when it finishes, a log records the phase and those counts. The thinking text and the xAI key are not telemetry.
