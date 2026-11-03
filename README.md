# advent-of-code

Karl Bielefeldt's Advent of Code solutions.

The `2015`–`2024` directories are Scala solutions kept as history. The local app downloads a puzzle so it can be solved here. Its runner and visualizations are TypeScript. The puzzle solutions are Haskell. Karl submits the answer on adventofcode.com and records the verdict in the app.

## Automation

This repo follows the [automation guidelines](https://www.reddit.com/r/adventofcode/wiki/faqs/automation) on the [/r/adventofcode](https://www.reddit.com/r/adventofcode) community wiki.

The app GETs a day's page at most once per part and the input at most once. It never submits and it calls no other adventofcode.com path, including leaderboards. Those two GETs are not spaced by a timer, so a part page and that day's input can be fetched together. There is no automatic retry. A 429, a `Retry-After` header, or a `RateLimit` header that says the quota is spent is honored, and that wait survives a restart. The once-every-15-minutes figure in the wiki is the private-leaderboard API's own limit. The User-Agent names Karl and this tool:

```
advent-of-code (https://github.com/kbielefe/advent-of-code) by Karl Bielefeldt <karl.bielefeldt@gmail.com>
```

Puzzle text, inputs, examples, fixtures, guesses, generated pictures, and the adventofcode.com session id stay out of git. They live in the local SQLite database `advent.db`. The workshop page asks for the session cookie when a download needs it. The workshop asks for the xAI key when a scaffold needs it, and that key lives in `advent.db` with the session id. It is not `XAI_API_KEY` in `.env`. The app warns when a guess is already known to be wrong.

Run `npm start` and open http://127.0.0.1:4173. `AOC_NOW` set to an ISO time moves the workshop clock, and downloads use that clock.

## Haskell

Puzzle code compiles to WebAssembly inside a Podman image. The host installs Podman and builds that image. It does not install Nix, GHCup, ghc-wasm-meta, or any other piece of the GHC toolchain, and it does not need a `~/.ghc-wasm` directory. The pinned commit and the build command are in `haskell/toolchain`.

```sh
haskell/toolchain/build.sh
haskell/compile haskell/answer/Answer.hs
```

`haskell/compile FILE.hs` writes `FILE.wasm` next to the source. A file with `foreign export ccall` is linked as a WASI reactor. `Answer.answer` is one such function. Open http://127.0.0.1:4173/haskell after `npm start`. The page loads that wasm file with a WASI shim and shows the function's result.

## Scaffold

A day's Haskell and its drawing live in `advent.db`. The files are generated `Parse.hs`, `Draw.js`, and `Export.hs`, and the human's `Solve.hs`. Fixtures are rows in that database. A fixture is a full example, or a call to an intermediate stub. Both sit in the same list. A later scaffold appends a new stub and leaves a binding that is already in `Solve.hs`. This layout is not committed.

A compile writes those files to a temporary directory and `haskell/compile` mounts that directory. The directory is removed when the compile finishes. The instructions for the model are `src/scaffold-prompt.md`. The sample day is not a puzzle. Its scope is `sample`, and it compiles with the same Podman image.

The drawing plays an extracted example, the official input, or text typed into the player. It uses the shared grid only when the puzzle state is a field of cells.

On a day whose page is already stored, Scaffold asks the model and shows the diff. While that request runs, the page shows how long it has been waiting and the model's thinking as it arrives. When the model starts writing, the page says how many characters have arrived. Accept writes `Parse.hs` and `Draw.js` when they have not been edited, writes `Export.hs`, writes `Solve.hs` only when it is not there yet, and stores the fixtures in `advent.db`. An edited generated file is left as it is, and that accept is refused. The picture stage writes one still prompt, then the app requests a square 1k medium image and stores it. Redo asks for the picture again and replaces the stored image. The day page shows it from `advent.db`, and a day without one says so. The model is `grok-4.7` unless `XAI_MODEL` names another one.

## Telemetry

`npm start` exports traces, metrics, and logs to the local Alloy OTLP receiver. The default endpoint is `http://127.0.0.1:4318` with `http/protobuf`. A gitignored `.env` can set the standard `OTEL_*` variables. `OTEL_SDK_DISABLED=true` turns export off. Alloy forwards the traces to the local MLflow Default experiment. The app does not send them to MLflow, and it does not set an experiment header. Span names start with `workshop`.

The day poll and static files are not traced. A scaffold chat span records the full system prompt, the user text, and the model response, plus the model, the HTTP status, how long it took, time to response headers, time to the first chunk, chunk count, character counts, and token counts when the API reports them. Every 15 seconds while the request is open, and again when it finishes, a log records the phase and those counts. The thinking text and the xAI key are not telemetry.
