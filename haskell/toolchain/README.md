# GHC wasm toolchain

The host installs Podman and builds this image. It does not install Nix, GHCup, ghc-wasm-meta, or any other piece of the GHC toolchain, and it does not need a `~/.ghc-wasm` directory.

`REVISION` is one commit of [ghc-wasm-meta](https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta). `build.sh` runs `podman build`, and that commit's `setup.sh` installs `wasm32-wasi-ghc` and `wasm32-wasi-cabal` into the image `localhost/aoc-ghc-wasm:<revision>`.

```sh
haskell/toolchain/build.sh
haskell/compile haskell/hello/Main.hs
haskell/compile haskell/answer/Answer.hs
```

`haskell/compile` mounts the source file's directory and writes the `.wasm` file next to it. The container has no network, so a later compile reuses the image and does not download the toolchain.

`haskell/hello/Main.hs` is a WASI command: wasmtime runs `main`. `haskell/answer/Answer.hs` exports `answer` and is linked as a WASI reactor, because GHC 9.14 still requires `Main.main` even with `-no-hs-main`. The reactor module is named `Answer`, not `Main`. The local page at `/haskell` loads `Answer.wasm` with a WASI shim, calls `hs_init`, and shows `answer`.
