# Shared day modules

Haskell files here are on the import path of every `haskell/compile` run. A day compiled from its year directory, such as `2026/1`, can import them.

The path under this folder is the module name. `Search.hs` starts with `module Search where`, and a day imports it with `import Search`. `Aoc/Grid.hs` starts with `module Aoc.Grid where`.

The folder is mounted read-only. Compiled interface files go to the compiler's output directory.
