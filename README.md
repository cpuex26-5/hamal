# hamal

## How to bump up `external/`

### simulator

```sh
git submodule update --remote external/simulator
make -C external/simulator sim
cabal test
git commit external/simulator -m "chore: bump simulator"
```

### isa

```sh
git -C external/isa fetch --tags
git -C external/isa checkout vX.Y.Z
cargo build --release --locked --manifest-path external/isa/Cargo.toml
cabal test
git commit external/isa -m "chore: bump isa to vX.Y.Z"
```
