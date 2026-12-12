# GHC toolchain

The host installs Podman and builds this image. It does not install GHC.

`VERSION` is Debian trixie's `ghc` package. `build.sh` runs `podman build --platform linux/amd64` and tags `localhost/aoc-ghc:<version>`. The compiler is x86-64.

```sh
haskell/toolchain/build.sh
haskell/compile haskell/hello/Main.hs
haskell/compile haskell/answer/Answer.hs
```

`haskell/compile` mounts the source file's directory. It also mounts `haskell/lib` read-only at `/aoc-lib` and passes `-i/aoc-lib`, so a day can import a module from that folder. The container has no network, so a later compile reuses the image and does not download the toolchain.

A module that defines `main` is linked to an executable next to the source. Haskell libraries are linked into that file. It still needs the host's `libgmp`, `libffi`, and `libnuma`. `haskell/hello/Main.hs` prints `hello`. `haskell/answer/Answer.hs` is module `Answer` and prints `42`. A module without `main` is typechecked, which is what a day's `Solve.hs` needs.

The same image has `pointfree` 1.1.1.12 at `/usr/local/bin/pointfree`, built with this GHC in a throwaway home. Rebuild the image after that script changes.

`packages/` pins extra libraries and `install-packages.sh` builds them into the image. A solution can import `vector` 0.13.2.0, `hashable` 1.5.1.0, `unordered-containers` 0.2.21.1, `megaparsec` 9.8.3, `split` 0.2.5.1, `extra` 1.8.1, `integer-roots` 1.0.4.0, and `linearEqSolver` 2.4, plus the dependencies that plan pulls in (`primitive`, `scientific`, `parser-combinators`, `vector-stream`, `integer-logarithms`, `case-insensitive`, `os-string` 2.0.11, `clock` 0.8.4, and `sbv` 10.12). The Hackage index state is `2026-12-04T00:00:00Z`. The boot libraries stay available. The anchor package `aoc-packages` is not installed.

`linearEqSolver` 2.4's cabal file requires `sbv >= 11`. That `sbv` needs `base >= 4.19` (GHC 9.8). The 2.4 modules build against `sbv` 10.12 on this GHC, so `cabal.project` sets `allow-older: linearEqSolver:sbv`. SBV does not link Z3. It starts the `z3` executable from `PATH` when a program solves. `build.sh` also tags `localhost/aoc-z3:trixie`, a Debian image with `z3`, `libgmp`, `libffi`, and `libnuma`. `./run` executes the day's binary there.
