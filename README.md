# advent-of-code

Karl Bielefeldt's Advent of Code solutions.

The `2015`–`2024` directories are Scala solutions kept as history. The local app downloads a puzzle so it can be solved here. Its runner and visualizations are TypeScript. The puzzle solutions are Haskell. Karl submits the answer on adventofcode.com and records the verdict in the app.

## Automation

This repo follows the [automation guidelines](https://www.reddit.com/r/adventofcode/wiki/faqs/automation) on the [/r/adventofcode](https://www.reddit.com/r/adventofcode) community wiki.

The app GETs a day's page at most once per part and the input at most once. It never submits and it calls no other adventofcode.com path. At least 15 minutes pass between requests, a failed request counts, and there is no automatic retry. The User-Agent names Karl and this tool:

```
advent-of-code (https://github.com/kbielefe/advent-of-code) by Karl Bielefeldt <karl.bielefeldt@gmail.com>
```

Puzzle text, inputs, examples, fixtures, and generated pictures stay out of git. They live in the local SQLite database `advent.db`. The session cookie is the file `session.cookie`. The xAI key is `XAI_API_KEY` in `.env`. Guesses are stored in the database, and the app warns when a guess is already known to be wrong.
