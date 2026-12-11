---
name: github-page
description: >
  Regenerate the GitHub Pages site in docs/ from the year directories and the
  scenario pictures in advent.db. Use when the user asks to rebuild, regenerate,
  or publish the GitHub page or the static site. Use when the user runs
  /github-page.
---

# GitHub page

Rebuild `docs/` by running the generator from the repository root:

```sh
python3 .grok/skills/github-page/scripts/pages.py
```

The script is the publisher. Do not hand-edit `docs/` afterward.

A published day is a directory under a year at the repo root that contains `Parse.hs` or `Solve.hs`. The page shows that day's scenario picture, when `advent.db` has one, and the highlighted source. The index opens the newest published day.

The generator refuses to write puzzle prose, inputs, the session id, or the API key. A day whose source quotes one of those stored lines is skipped. The script does not say which line it was.

The page does not run Haskell. Do not add a wasm file, a paste box, a timer, or a visualization player.

Do not push. Pushing `docs/` is a separate step the user does.
