# purs-salmon

100% pure zero-FFI PureScript rewrite of the core DAG folding engine from [`lucasdicioccio/salmon`](https://github.com/lucasdicioccio/salmon) (`salmon-core` + `salmon-ops` `Salmon.Op.Dag` + `Test.GraphFixture`).

## Design

- **Zero custom FFI**: zero `.js`, `.rs`, or `.go` files in `src/`.
  - `Salmon.Internal.U64`: exact unsigned 64-bit arithmetic (`xor64`, `add64`, `mul64`, `shr64`, `splitmix64`, `modU64`) over 32-bit `Int` pairs (`Data.Int.Bits`), overflow-safe across JS, Go, and Rust backends.
  - `Fixture.Mix`: pure PureScript SplitMix64 draws (`drawT`, `drawSalted`, `mulAddMod`), bit-exact with Haskell `Word64` / JS `BigInt` / Rust `u64`.
  - `Salmon.Op.Ref`: pure PureScript UTF-8 FNV-1a + SplitMix64 11-char base64url hashing (`mkRef`, `bucketOf`), bit-exact with the original FFI implementation across ASCII, BMP, and supplementary Unicode.
  - `Fixture.Host`: pure PureScript CLI arg extraction and monotonic timing via standard `Node.Process` (`argv`, `uptime`).
- **Both fold layouts preserved**:
  - `Salmon.Op.Dag` (`fold`, `mem round1`): same-layout port of Haskell `salmon-core` `foldDag` (`Expanded`/`Lazy`/`Data.Map`/`Data.Set`/`Data.List`).
  - `Salmon.Op.DagCompact` (`foldc`, `mem compact`): flat-array open-addressing + CSR adjacency fold (`Later`/`STArray`/`STRef`).

## Usage

```bash
# Build with spago (0 warnings / 0 errors) and run 246 unit + parity checks
./test.sh

# Run CLI commands (same interface and digest format as Haskell salmon-purs-ref)
spago run -- demo
spago run -- fold  random8x3 1000 7 100 vertices
spago run -- foldc random8x3 1000 7 100 vertices
spago run -- mem round1  chain 100000 7 0 vertices
spago run -- mem compact chain 100000 7 0 vertices
```
