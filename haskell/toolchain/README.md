# GHC wasm toolchain

The host installs Podman and builds this image. It does not install Nix, GHCup, ghc-wasm-meta, or any other piece of the GHC toolchain, and it does not need a `~/.ghc-wasm` directory.

`REVISION` is one commit of [ghc-wasm-meta](https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta). `build.sh` runs `podman build`, and that commit's `setup.sh` installs `wasm32-wasi-ghc` and `wasm32-wasi-cabal` into the image `localhost/aoc-ghc-wasm:<revision>`.

```sh
haskell/toolchain/build.sh
haskell/compile haskell/hello/Main.hs
haskell/compile haskell/answer/Answer.hs
```

`haskell/compile` mounts the source file's directory and writes the `.wasm` file next to it. It also mounts `haskell/lib` read-only at `/aoc-lib` and passes `-i/aoc-lib`, so a day can import a module from that folder. The container has no network, so a later compile reuses the image and does not download the toolchain.

The same image has a native `pointfree` 1.1.1.12 binary at `/usr/local/bin/pointfree`. The workshop box under Hoogle runs it. It is not a wasm library: Debian's GHC 9.6 builds it, then the compiler packages are removed. Rebuild the image after that script changes.

`packages/` pins extra libraries and `install-packages.sh` builds them into the image. A solution can import `vector` 0.13.2.0, `hashable` 1.5.1.0, `unordered-containers` 0.2.21.1, `megaparsec` 9.8.3, `split` 0.2.5.1, and `extra` 1.8.1, plus the dependencies that plan pulls in (`primitive`, `scientific`, `parser-combinators`, `vector-stream`, `integer-logarithms`, `case-insensitive`, and `clock` 0.8.4). The Hackage index state is `2026-12-04T00:00:00Z`. The boot libraries stay available. The anchor package `aoc-wasm-packages` is not installed.

`haskell/hello/Main.hs` is a WASI command: wasmtime runs `main`. `haskell/answer/Answer.hs` exports `answer` and is linked as a WASI reactor, because GHC 9.14 still requires `Main.main` even with `-no-hs-main`. The reactor module is named `Answer`, not `Main`. The local page at `/haskell` loads `Answer.wasm` with a WASI shim, calls `hs_init`, and shows `answer`.
