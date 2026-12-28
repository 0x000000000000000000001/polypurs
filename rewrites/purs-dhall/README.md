# purs-dhall

100% pure zero-FFI PureScript rewrite of [`dhall-lang/dhall-haskell`](https://github.com/dhall-lang/dhall-haskell) (`dhall 1.42.3`), implementing the full core Dhall pipeline with bit-for-bit CBOR + SHA-256 semantic hash parity against upstream Haskell `dhall`.

## Architecture

Zero custom `.js`, `.go`, `.rs`, or `.php` FFI files. Standard PureScript packages only (`Node.Process` and `Node.FS.Sync` for CLI and fixture loading):

- `Dhall.BigNat`: arbitrary-precision `Nat` and `DhallInt` with an unboxed 32-bit `Int` fast path and overflow-safe base-32768 limbs (`add`, `mul`, `subClamp`, `negate`, `clamp`, decimal/hex/binary parsing, big-endian byte export).
- `Dhall.Syntax`: complete core Dhall AST (`Const`, `Var`, `DhallDouble` semantic equality, `Chunks` + multiline `toDoubleQuoted` indent stripping, De Bruijn `shift`, `unApply`, `multiLet`).
- `Dhall.Parser`: zero-dependency recursive-descent lexer and parser supporting line and nested block comments, simple and backtick labels, De Bruijn `@n` indices, literals (`Bool`, `Natural`, `Integer`, `Double`, `"..."` with escapes and `${...}`, multiline `''...''`), lambdas (`\` / `λ`), pi types (`forall` / `∀`, `->` / `→`), chained `let`, `if/then/else`, records, dotted fields, punning, unions, `merge`, `toMap`, `showConstructor`, `Some`/`None`, lists, projections (`.a`, `.{...}`, `.(T)`), `with`, `::`, `assert`, and the full Dhall operator precedence table.
- `Dhall.Normalize`: Normalization by Evaluation (NbE) with higher-order closures, eta-aware conversion checking (`conv`), capture-avoiding readback (`quote`), beta-normalization, and canonical `_` / `_@n` alpha-normalization.
- `Dhall.TypeCheck`: dependent type inference matching `Dhall.TypeCheck` universe rules (`Type : Kind : Sort`), extended `Ctx` avoiding `let` substitution overhead, recursive merge collision checking, exhaustive `merge` handler validation, and `assert : a === b` verification via NbE.
- `Dhall.Binary` & `Dhall.Sha256`: canonical RFC 8949 + `dhall-lang` CBOR binary encoder (tags 0..34, pure UTF-8 encoding, minimal IEEE-754 float16/float32/float64 preferred serialization, CBOR bignum tags 2/3) + pure 32-bit `STArray` SHA-256 producing exact `sha256:...` semantic hashes.
- `Dhall.Pretty`: canonical round-trippable ASCII pretty-printer.

## Usage

```bash
# Build (0 warnings / 0 errors) and run 125 unit + negative typecheck tests
./test.sh

# CLI subcommands
node --input-type=module -e "import { main } from './output/Main/index.js'; main();" -- check fixtures/01_kubernetes_deploy.dhall
node --input-type=module -e "import { main } from './output/Main/index.js'; main();" -- parity fixtures
node --input-type=module -e "import { main } from './output/Main/index.js'; main();" -- bench fixtures 50
```
