# advent-of-code

Karl Bielefeldt's Advent of Code solutions.

The `2015`–`2024` directories are Scala solutions kept as history. The local app downloads a puzzle so it can be solved here. Its runner and visualizations are TypeScript. The puzzle solutions are Haskell. Karl submits the answer on adventofcode.com and records the verdict in the app.

## Automation

This repo follows the [automation guidelines](https://www.reddit.com/r/adventofcode/wiki/faqs/automation) on the [/r/adventofcode](https://www.reddit.com/r/adventofcode) community wiki.

The app GETs a day's page at most once per part and the input at most once. It never submits and it calls no other adventofcode.com path, including leaderboards. Those two GETs are not spaced by a timer, so a part page and that day's input can be fetched together. There is no automatic retry. A 429, a `Retry-After` header, or a `RateLimit` header that says the quota is spent is honored, and that wait survives a restart. The once-every-15-minutes figure in the wiki is the private-leaderboard API's own limit. The User-Agent names Karl and this tool:

```
advent-of-code (https://github.com/kbielefe/advent-of-code) by Karl Bielefeldt <karl.bielefeldt@gmail.com>
```

Puzzle text, inputs, examples, fixtures, guesses, generated pictures, and the adventofcode.com session id stay out of git. They live in the local SQLite database `advent.db`. The workshop page asks for the session cookie when a download needs it. The xAI key is `XAI_API_KEY` in `.env`. The app warns when a guess is already known to be wrong.

Run `npm start` and open http://127.0.0.1:4173. `AOC_NOW` set to an ISO time moves the workshop clock, and downloads use that clock.

## Haskell

Puzzle code compiles to WebAssembly inside a Podman image. The host needs Podman, and it does not need Nix, GHCup, or `~/.ghc-wasm`. The pinned ghc-wasm-meta commit and the build command are in `haskell/toolchain`. `haskell/compile FILE.hs` writes `FILE.wasm` next to the source.
