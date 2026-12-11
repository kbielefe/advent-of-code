---
name: scenario-image
description: >
  Generate or regenerate the scenario picture for an Advent of Code day and
  store it in advent.db. Use when the user asks to make the picture, regenerate
  the picture, or illustrate a day's scenario. Use when the user runs
  /scenario-image.
---

# Scenario image

Make one still picture of a day's scenario and store it in `advent.db`. The picture is a photograph of the scene. It is not a diagram of the solution.

## Read the stored page

The puzzle page is already in `advent.db`. Read it from there. Do not request adventofcode.com. Do not print the page into the repository, the GitHub page, or a source file.

```sh
sqlite3 -readonly advent.db "SELECT text FROM pages WHERE year = YEAR AND day = DAY AND part = 1"
```

Read part 2 the same way when that row exists. The part 2 heading is not the day's name.

## Write the prompt

Write one prompt for a single square photograph of this day's scenario.

- Show the objects the puzzle names, with the short text and the numbers written on them.
- Copy a label, a reading, a line on a note, or a count into the prompt in the words and digits the puzzle uses.
- When that writing is a long list, quote the first few lines and say the list continues.
- The photograph shows that writing, sharp enough to read. A note, a sign, or a display the puzzle writes on is not blank.
- Do not paste a paragraph of the story as a caption.

## Generate and store

Generate the image at 1:1. Then store the file. Replace the row when one is already there.

```sh
python3 .grok/skills/scenario-image/scripts/store-picture.py YEAR DAY path/to/picture.jpg
```

The file must be a PNG or a JPEG of at most 2 MiB. The script writes `pictures` for the scope `YEAR/DAY`.

Do not edit `Solve.hs` or `Parse.hs`. Do not compute either part. After the row is stored, regenerate the GitHub page only when the user asks.
