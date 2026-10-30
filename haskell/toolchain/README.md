# GHC wasm toolchain

The host needs Podman. It does not need Nix, GHCup, or a `~/.ghc-wasm` directory.

`REVISION` is one commit of [ghc-wasm-meta](https://gitlab.haskell.org/haskell-wasm/ghc-wasm-meta). `build.sh` runs `podman build`, and that commit's `setup.sh` installs `wasm32-wasi-ghc` and `wasm32-wasi-cabal` into the image `localhost/aoc-ghc-wasm:<revision>`.

```sh
haskell/toolchain/build.sh
haskell/compile haskell/hello/Main.hs
```

`haskell/compile` mounts the source file's directory and writes the `.wasm` file next to it. The container has no network, so a later compile reuses the image and does not download the toolchain.
