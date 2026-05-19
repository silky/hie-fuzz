# hie-fuzz

Type-aware Haskell mutation testing. Given a source file and a function
name, `hie-fuzz` compiles the file to GHC's HIE format, finds spots inside
the target function it can safely change — literals, in-scope identifiers,
and a small catalogue of expression shapes — and emits a copy of the file
with one of them rewritten.

Mutation candidates are type-aware and come from five sources, merged and
filtered by visibility on every hole:

1. **Hoogle** — exact-type queries against a (possibly local) Hoogle
   instance.
2. **Static registry** — a hard-coded set of "shape" groups
   (`Num a => a -> a -> a` → `(+) / (-) / (*)`, `Ord a => a -> a -> Bool`
   → `(<) / (>) / (<=) / (>=)`, traversal-family swaps, etc.) for cases
   Hoogle's ranking buries.
3. **Module-local FunBinds** — every top-level binding in the current
   module is indexed by its rendered type-key and offered as a candidate
   on type-key equality.
4. **Nullary ADT siblings** — for an identifier that's a nullary data
   constructor, the other nullary constructors of the same parent type
   (loaded via the GHC API's home + external package state) are offered
   (e.g. `data Color = Red | Blue | Green` → swap between any two).
5. **Project-wide HIE walk** — every `.hie` file under `dist-newstyle`
   for the source's package and its `build-depends` (library components
   only) is indexed by type-key; matching candidates are added if the
   home module is already in the source's import set.

Optionally, with `--auto-import`, the project-HIE source also keeps
cross-module candidates whose home module isn't currently imported; the
mutation patch then injects an `import qualified Mod` line alongside the
splice.

Every emitted mutation is **type-safe by construction**: each matcher
carries a guard that proves type compatibility before emitting a hole,
and no path ever falls back to `undefined`. The full test suite
typechecks every mutation it produces. See `COMPILE_SAFETY_AUDIT.md`
for the per-path argument.

## Quick demo

```haskell
-- examples/Demo.hs
module Demo where

example :: Int
example = head [5, 4, 3] + 1
```

```sh
$ hie-fuzz --seed 42 examples/Demo.hs example
module Demo where

example :: Int
example = last [5, 4, 3] + 1
```

Seed `42` happens to swap `head` for `last`; a different seed will jitter
a literal, drop a list element, flip an operator, etc.

## Install

### Local checkout

```sh
nix develop                  # drops you into a shell with ghc, cabal, hoogle
cabal build hie-fuzz
cabal run hie-fuzz -- examples/Demo.hs example
```

`nix build .` produces a binary at `./result/bin/hie-fuzz`.

### As a flake

```sh
nix run github:silky/hie-fuzz -- examples/Demo.hs example
# or from a local clone:
nix run . -- examples/Demo.hs example
```

### Matching the target project's GHC

`hie-fuzz` reads HIE files via the GHC API library it was linked
against. The HIE format is GHC-major-version specific — a binary built
with GHC 9.10 cannot read HIE files written by GHC 9.6. The flake
exposes one binary per supported GHC; invoke the one matching the
project you're fuzzing:

```sh
nix run .#hie-fuzz-ghc96  -- examples/Demo.hs example   # GHC 9.6.7
nix run .#hie-fuzz-ghc98  -- examples/Demo.hs example   # GHC 9.8.4
nix run .#hie-fuzz-ghc910 -- examples/Demo.hs example   # GHC 9.10.3 (default)
nix run .#hie-fuzz-ghc912 -- examples/Demo.hs example   # GHC 9.12.4
```

`nix build .#hie-fuzz-ghcXX` produces a per-version binary at
`./result/bin/hie-fuzz`. If you invoke the wrong binary on a project
whose `ghc --version` doesn't match, hie-fuzz exits non-zero with:

```
error: HIE format mismatch (wrote 9067, expected 9103).
  The `ghc` on PATH is 9.6.7 but hie-fuzz was linked against GHC 9.10.3.
  Run hie-fuzz from a shell where `ghc --version` reports 9.10.3,
  or rebuild hie-fuzz against GHC 9.6.7.
```

(Previously this was a GHC `panic`; the structured error landed in
the same release that added the multi-GHC matrix.)

### Hoogle endpoint

By default `hie-fuzz` queries `https://hoogle.haskell.org`. To run against
a local instance — faster, offline-capable, and able to see your own
packages — generate a database once and point hie-fuzz at it:

```sh
hoogle generate                          # one-time, builds the database
hoogle server --local --port 8080 &
hie-fuzz --hoogle-url http://localhost:8080 INPUT.hs FUNCTION_NAME
```

If Hoogle is unreachable, identifier-substitution holes surface as
`HoogleFailed`; literal, expression-rewrite, and scalar-variable-replacement
mutations keep working since they don't depend on Hoogle.

## Usage

```
hie-fuzz [opts] INPUT.hs FUNCTION_NAME [OUTPUT.hs]
hie-fuzz --list INPUT.hs
hie-fuzz --sweep DIR [--per-function N] [opts]
```

### Single mutation

Reads `INPUT.hs`, picks one mutation site inside `FUNCTION_NAME`, splices
in a type-correct alternative, and writes the result to `OUTPUT.hs` — or to
stdout if `OUTPUT.hs` is omitted.

```sh
hie-fuzz --seed 42 examples/Demo.hs example
```

### List top-level functions

`--list` prints every top-level function name in `INPUT.hs`, one per line.
Useful for shell loops:

```sh
for fn in $(hie-fuzz --list src/Mod.hs); do
  hie-fuzz src/Mod.hs "$fn"
done
```

### Sweep a directory

`--sweep DIR` walks `DIR` for `.hs` files. Each source file is compiled to
HIE *once* and that result is reused across every function and every
mutation attempt on that file. For each top-level function, hie-fuzz then
walks its mutation holes in shuffled order, collecting up to
`--per-function N` *unique* mutations (default 5) — short-circuiting early
when the budget is met or holes are exhausted.

Cabal-project detection and per-package `default-extensions` parsing run
automatically using the real `Cabal` library, so `common` stanzas and
per-component overrides are honoured. Build directories (`dist-newstyle`,
`.stack-work`, `result`, `node_modules`, etc.) and dotted directories are
skipped.

```sh
hie-fuzz --sweep src --per-function 5 --seed 0 > report.txt
```

Each function gets a one-line coverage summary —
`(holes=H live=L dead=D)` — followed by the unique mutations:

```
=================================================================
MODULE: src/MyLib.hs
=================================================================
  parseRequest : (holes=12 live=8 dead=2)
    if isJSON h then ...   =>  if not (isJSON h) then ...
    let bs = take n ...    =>  let bs = take 0 ...
  ...

TOTALS: mutations=121 no-mutation-funcs=1
```

`dead=N` is the count of holes that produced no viable candidate (no
Hoogle match, no registry hit, no applicable rewrite). Pass `--seed N`
for a deterministic report (default `0`).

### Diff output

`--sweep` emits a git-style unified diff for every unique mutation **by
default**: each diff block carries `--- a/<path>` / `+++ b/<path>` labels
and 3 lines of context, and is applicable individually via `git apply` or
`patch -p1`. Pass `--compact` to fall back to the legacy
`before  =>  after` summary form.

Single-mutation mode still defaults to the full mutated source so
`hie-fuzz src/Foo.hs func > Foo_mutated.hs` keeps working. Pass `--diff`
there to opt into a patch:

```sh
hie-fuzz --seed 42 --diff examples/Demo.hs example > demo.patch
git apply demo.patch          # apply this one mutation to the working tree
```

## Flags

| Flag | Effect |
|---|---|
| `--seed N` | Reproducible mutation. Same `(input, function, seed)` always produces the same output. Without it, a fresh system-random gen is drawn each run. |
| `--hole-index K` | Skip the shuffle and exercise only the K-th hole (zero-based in walker order). Used by coverage testing. |
| `--cabal DIR` | Compile `INPUT.hs` under DIR's cabal project. Locates (or materialises via `cabal build --write-ghc-environment-files=always`) a `.ghc.environment.*` file and passes it as `-package-env`. Required when the target depends on package-db dependencies. |
| `--include-dir DIR` | Append `-iDIR` to the GHC invocation. Repeatable. For multi-module projects without cabal. |
| `--ghc-arg FLAG` | Append a literal flag to the GHC invocation. Repeatable. Use for `-XLANG`, `-package PKG`, etc. |
| `--chain N` | Apply N mutations in sequence (default 1). Each iteration's output feeds back as the next iteration's input via a temp file. Stops early if any step has no applicable mutation. Useful for stronger fault-injection signals than a single pass. |
| `--list` | Print every top-level function name in `INPUT.hs`, one per line. Doesn't take a `FUNCTION_NAME` argument. |
| `--sweep DIR` | Walk DIR for `.hs` files; for each, enumerate top-level functions and collect up to `--per-function N` unique mutations per function. Emits a report grouped by module with per-function `(holes=H live=L dead=D)` coverage and a `TOTALS:` summary. Each file is compiled to HIE once and reused across all attempts. |
| `--per-function N` | Target number of *unique* mutations per function under `--sweep` (default 5). The sweep stops early on a function when N distinct diffs are collected or every hole has been probed, whichever comes first. |
| `--diff` | Emit a git-style unified diff against the original. **Default under `--sweep`**; in single-file mode this opts in (otherwise the full mutated source is printed). Each diff is applicable via `git apply` or `patch -p1`. |
| `--compact` | Opt OUT of unified-diff output. Under `--sweep`, restores the legacy `before  =>  after` per-line summary. In single-file mode it's a no-op (same as the default). |
| `--hoogle-url URL` | Hoogle endpoint (default `https://hoogle.haskell.org`). |
| `--out-dir DIR` | Under `--sweep`, write each mutation to `<DIR>/<Module>.<fn>.diff` (numbered `.2.diff`, `.3.diff`, … when a function has multiple unique mutations). Implies `--diff`; rejected if combined with `--compact`. Diff labels are CWD-relative, so the patches apply with `patch -p1` from the invocation directory. |
| `--auto-import` | Allow mutations that add a new `import qualified Mod` line when the picked candidate's home module isn't already imported. **Off by default**: every mutation stays a local edit to the function body. When on, the project-HIE candidate pool widens — at the cost of mutations touching the import block. |
| `HIE_FUZZ_DEBUG=1` (env) | Dump in-scope imports, the function span, the classified holes, and the within-span AST. Skips mutation. |

If the initial compile fails without `--cabal`, hie-fuzz auto-detects an
enclosing cabal project (preferring `cabal.project` over a `*.cabal`) and
retries. Pass `--cabal DIR` explicitly to skip the probe.

## Examples

The `demos/` directory contains 13 small, ready-to-run fixtures; the
following examples use them.

### 1. Literal jitter and scalar-variable swaps

```haskell
-- demos/D01_Arith.hs
compute :: Int -> Int -> Int
compute x y = (x * 2) + (y - 3) * 4 + 7
```

Running across several seeds shows the mixture of mutation kinds the
engine produces on a dense arithmetic expression:

```
$ for s in 1 2 4 5; do hie-fuzz --seed $s demos/D01_Arith.hs compute \
    | tail -1; done
compute x y = (x * (-5)) + (y - 3) * 4 + 7         # LitHole on 2
compute x y = (x * 2) + (y - 3) * 4 + (-16)        # LitHole on 7
compute x y = (y * 2) + (y - 3) * 4 + 7            # LocalIdHole: x -> y
compute x y = (x * 2) + (x - 3) * 4 + 7            # LocalIdHole: y -> x
```

### 2. Operator + literal jitter from a sweep

`--sweep` is the easiest way to see expression rewrites in action because
it runs many attempts and surfaces every unique diff:

```
$ hie-fuzz --sweep demos --per-function 12 --seed 7
...
MODULE: D07_If.hs
  abs' :
    abs' n = if n < 0 then negate n else n
      =>  abs' n = if n > 0 then negate n else n            # IdHole < => >
    abs' n = if n < 0 then negate n else n
      =>  abs' n = if n < (-14) then negate n else n        # LitHole
    abs' n = if n < 0 then negate n else n
      =>  abs' n = if n < 0 then abs n else n               # IdHole negate => abs
...
```

### 3. Descending into `where`

```haskell
-- demos/D05_Where.hs
total :: Int -> Int
total n = doubled + 1
  where
    doubled = n * 2
```

The walker covers both the body and local bindings, so different seeds
yield mutations from either:

```
$ hie-fuzz --seed 1 demos/D05_Where.hs total | tail -4
total n = doubled + (-5)                       # body literal
  where
    doubled = n * 2

$ hie-fuzz --seed 4 demos/D05_Where.hs total | tail -4
total n = doubled + 1
  where
    doubled = n * (-8)                         # where-clause literal
```

### 4. Sweeping a real cabal package

```sh
cd path/to/your/package
hie-fuzz --sweep src --per-function 5 --seed 0 > report.txt
```

On first run hie-fuzz auto-detects the cabal project, invokes `cabal build
--write-ghc-environment-files=always` to materialise a usable env file,
parses the package description with the `Cabal` library, and reuses the
compiled HIE for every mutation attempt on a given file. The report groups
diffs by module with per-function coverage info and ends with totals:

```
=================================================================
MODULE: src/MyLib.hs
=================================================================
  parseRequest : (holes=12 live=8 dead=2)
    if isJSON h then ...   =>  if not (isJSON h) then ...
    let bs = take n ...    =>  let bs = take 0 ...
  ...

TOTALS: mutations=121 no-mutation-funcs=1
```

### 5. Producing applicable patches

Pipe a mutation through `--diff` to get a self-contained patch:

```sh
$ hie-fuzz --seed 42 --diff examples/Demo.hs example
--- a/examples/Demo.hs
+++ b/examples/Demo.hs
@@ -1,4 +1,4 @@
 module Demo where

 example :: Int
-example = head [5, 4, 3] + 1
+example = head [4, 3] + 1
```

Under `--sweep --diff`, each unique mutation becomes a fresh diff block;
piped to `patch -p1` or `git apply` they apply one at a time. Useful for
generating a stack of "what if?" variants for a code reviewer.

## What it knows how to mutate

### Literals

`Int`, `Integer`, `Word`, `Word8/16/32/64`, `Int8/16/32/64`, `Natural`,
`Double`, `Float`, `Bool`, `Char`, `String`, `[Int]`, `[Bool]`,
`[String]`, plus `Text` and `ByteString` (only when the source enables
`OverloadedStrings`). Values are drawn from QuickCheck and biased to
printable ASCII for strings/chars so the output stays readable.

Polymorphic-class literals are normalised: `Num a => a` falls back to
`Int`, `Fractional a => a` to `Double`, `IsString a => a` to `String` —
so a bare `42` under a polymorphic signature still gets mutated to
`(-3)` etc.

### Identifiers

Five candidate sources, ordered roughly by precedence inside `pickId`:

1. **Hoogle** exact-type query (network call, configurable via
   `--hoogle-url`).
2. **Static registry** — manual peer groups for shapes Hoogle's
   ranking buries (`Bool -> Bool -> Bool` → `&& / ||`, `Ord a =>
   a -> a -> a` → `min / max`, traversal-family swaps,
   `Num a => a -> a -> a` → `+ / - / *`, `Integral` → `div / mod /
   quot / rem`, Enum's `succ / pred`, etc.).
3. **Module-local FunBinds** — every top-level binding in the
   current source, indexed by rendered type-key. Self-references
   are excluded.
4. **Nullary ADT siblings** — for an identifier that is a
   nullary data constructor, the other nullary constructors of the
   same parent type (resolved via the rich compile's
   `HscEnv` + `TcGblEnv` so home-module types work).
5. **Project-wide HIE walk** — every `.hie` under `dist-newstyle`
   for the home package and every package in its `build-depends`,
   restricted to library components. By default only candidates
   whose module is already imported by the source survive
   filtering; `--auto-import` widens this with import-line
   injection.

Across all sources, candidates flow through one merged pipeline
(`dedupByName`, operator/word style match via `sameClass`, the
section-`-` parsing guard) before one is picked at random.

### Structural expression rewrites

| Source | Mutated | Origin |
|---|---|---|
| `head xs` | `last xs` | Hoogle / registry (`:: [a] -> a`) |
| `x + 1` | `x * 1`, `x - 1` | Registry (`Num a => a -> a -> a`) |
| `5` | `(-9)`, `12` | QuickCheck `arbitrary @Int` |
| `Just n` | `Nothing` | JustApp |
| `Nothing :: Maybe Int` | `(Just 0)` | NothingExpr + registry `defaultValueFor` |
| `Nothing :: Maybe Custom` | (no mutation) | NothingExpr refuses to fire when the registry has no sample for the inner type. We never fall back to `Just undefined`. |
| `not x` | `x` | NotDrop |
| `-x` (NegApp) / `negate x` | `x` | NegateDrop |
| `x + 0`, `x - 0`, `x * 1` | `x` | ArithIdentity |
| `(a, b)` | `(b, a)` | TupleSwap (homogeneous tuples only) |
| `[a, b, c]` | `[b, c]` | ListElementDrop (always drops the first element) |
| `[a..b]` | `[a..(b + 1)]` | ArithSeqNudge |
| `a && b` | `a \|\| b` | Registry-injected operator |
| `a == b`, `a /= b` | swap | Registry-injected |
| `a < b`, `a > b`, `a <= b`, `a >= b` | swap | Registry-injected |
| `min a b` | `max a b` | Registry-injected |
| `fst (a, b)` | `snd (a, b)` (and inverse) | Registry-injected |
| `mapM f xs` | `traverse f xs` (and inverse) | Registry-injected |
| `compare a b`, `show x`, `succ x` | other class methods | Registry (Ord/Show/Enum/Num/Integral/…) |
| `\a b -> a` (unused `b`) | `\a _ -> a` | PatWildcard |
| `fromIntegral x` | `x` | FromIntegralDrop (only when source and target type are identical) |
| `seq x y` | `y` | SeqDrop |
| `!x` pattern | `x` pattern | BangDrop |
| `a >> b`, `a *> b` | `b` | AndThenDrop |
| `do { x; y; z }` (BodyStmt) | `do { y; z }` | DoStmtDrop |
| `mapM_ f xs`, `traverse_ f xs`, `sequence_ xs` (full arity) | `pure ()` | ActionDrop |
| `r { fA = x, fB = y }` | `r { fA = y, fB = x }` | RecordFieldSwap (same-type fields) |
| `\x -> x` | `id` (requires Prelude visible) | LambdaToId |
| `case e of A -> a; B -> b; …` | swap two arms | CaseArmSwap |
| local `x` used as value | any in-scope same-typed name | LocalIdHole (scalar-variable replacement) |
| `\x -> f x` (f doesn't mention x elsewhere) | `f` | LambdaEtaReduce |
| `let x = e in body[x]` | `body` with `x` replaced by `(e)` | LetInline (single-use binding) |
| `case Just e of Just v -> body; _ -> _` | `let v = e in body` | CaseKnownConCollapse (`Just`-shaped scrutinee) |
| `OK` (where `data Status = OK \| Err \| …`) | `Err` etc. | Nullary ADT sibling swap (via HscEnv) |
| Same-module identifier `foo :: T` | another binding `bar :: T` from the module | Module-local same-type candidate |
| Cross-module identifier `foo :: T` | `Mod.bar :: T` from another module in the project | Project-HIE candidate (in-scope only by default; cross-module via `--auto-import`) |

Note: NamedFieldPuns are detected (`HsFieldBind`/`HsRecField`
annotations) and skipped during hole classification — neither
IdHole nor LocalIdHole emit for record-pun-position identifiers,
since a swap there would change the field name without changing
the value (or vice versa).

## Type-safety invariant

Every mutation typechecks. Matchers carry per-pattern guards:

- `TupleSwap` only fires for homogeneous tuples.
- `RecordFieldSwap` only swaps same-typed field values; record-pun
  positions are skipped entirely.
- `LocalIdHole` only offers same-typed peers (constraints included in
  the key).
- `FromIntegralDrop` only fires when the conversion is a no-op.
- `Nothing → Just …` only fires when (a) the inner type is concrete
  (`firstMaybeInnerType` filters out free type variables) AND (b) the
  registry has a sample value for that inner type
  (`defaultValueFor'`). User-defined types without a registered
  sample skip the mutation entirely; we never fall back to
  `Just undefined`.
- IdHole swaps: candidates are filtered by exact `renderTypeKey`
  equality; operator-vs-word style is enforced by `sameClass`; the
  section-`-` filter prevents `(- 1)` parsing as negation rather
  than subtraction.
- `--auto-import` candidates: filtered to **library components** of
  packages in the source's `build-depends`, so the injected
  `import qualified Mod` line resolves at GHC.

See `COMPILE_SAFETY_AUDIT.md` for the per-path argument. The invariant
is exercised by `cabal test`'s "every mutation typechecks" case, which
runs N=20 mutations per fixture under `MODE=typecheck` and fails if
any output doesn't compile under `ghc -fno-code`.

### Compile-error robustness

When GHC rejects the source itself, hie-fuzz still tries to produce
mutations:

- **`-fdefer-type-errors` retry.** The shell-out compile path detects
  type-error stderr signatures and reruns with `-fdefer-type-errors`
  / `-fdefer-typed-holes`. The GHC-API path passes those flags
  unconditionally so even a marginally type-erroneous module yields
  a usable HIE.
- **Sweep summary.** `TOTALS:` includes `skipped-files=N` for files
  hie-fuzz couldn't compile at all, plus per-file `hie-fuzz [sweep]:
  skipping <path>: <reason>` lines on stderr.

## Errors

| Message | Meaning |
|---|---|
| `DriverFailed …` | GHC couldn't compile the input file. |
| `FunctionNotFound` | No top-level binding named `FUNCTION_NAME`. |
| `NoApplicableMutation` | No hole inside the function had a viable candidate. |
| `HoogleFailed …` | Hoogle endpoint unreachable or returned junk. |

## Tests

```sh
cabal test hie-fuzz
```

The tasty tree at `test/Main.hs` runs five things end-to-end across two
groups. The shell-based group covers what's cheapest to express as a
subprocess; the in-process group exercises the library API directly:

**Shell-based**
1. **Hole-discovery goldens** — `MODE=goldens tests/run.sh` compares
   classified holes against `tests/expected/*.holes`.
2. **Seed determinism** — `tests/check-seed.sh` confirms the same seed
   always produces the same mutation.
3. **Type-safety** — `MODE=typecheck N=20 tests/run.sh` runs 20 mutations
   per fixture through `ghc -fno-code` and fails if any don't compile.

**In-process** (no per-attempt subprocess overhead)
4. **`examples/Demo.hs` seed-42 reproducibility** — a fixed-point check that
   calling `prepareForMutation` + `mutatePrepared` from Haskell produces the
   known-good mutation.
5. **Fixture sweep (N=20)** — walks every `tests/T*.hs`, calls
   `prepareForMutation` once per file, runs 20 attempts via
   `mutatePrepared`, and enforces every fixture's `-- FORBID:` assertions
   (mutations that must never appear). Soft `EXPECT` / `EXPECT_MUTATIONS`
   checks live in the shell harness because they depend on Hoogle
   availability and RNG variance.

The shell harness `tests/run.sh` also supports direct invocation in five
modes:

```sh
MODE=holes      tests/run.sh   # dump classified holes per fixture
MODE=sweep      tests/run.sh   # N random mutations, check EXPECT / FORBID
MODE=goldens    tests/run.sh   # diff hole classification vs golden files
MODE=cover      tests/run.sh   # exercise each hole individually via --hole-index
MODE=typecheck  tests/run.sh   # ghc -fno-code every mutation; report failures
N=30 …                          # bump the sweep / typecheck count
UPDATE_GOLDENS=1 MODE=goldens … # regenerate the expected files
```

Each fixture under `tests/T*.hs` declares a `-- TARGET:` line and may add
`-- EXPECT:`, `-- FORBID:`, and `-- EXPECT_MUTATIONS: <N>` assertions; the
runner evaluates these against the observed diffs. See `tests/README.md`
for fixture authoring conventions.

## Known limitations

- **Magic-function blacklist is manual.** Hoogle returns GHC.Base names
  like `lazy`, `inline`, `noinline`, `asTypeOf` as candidates for popular
  type signatures. These are suppressed by an explicit registry blacklist;
  any new GHC.Base name with a popular type can leak in until added.

- **`do`-blocks: `BindStmt`s are off-limits.** Inside `do`-blocks, only
  `BodyStmt`s (expression statements with no binder) are eligible for
  drop or swap mutations — `x <- foo` is never dropped or swapped, since
  doing so could break a downstream reference to `x`. Intentional, but it
  reduces sweep coverage for monadic code.

- **`--auto-import` may still produce a GHC-rejected mutation in two
  narrow cases**, both surfaced as clear errors at typecheck time:
  cyclic import (if the candidate's module transitively imports the
  current module) and sub-library candidates that aren't reachable
  through plain `package-name` syntax. See
  `COMPILE_SAFETY_AUDIT.md` for the full audit.


## Roadmap

Most of the original roadmap shipped - see the change log below. Nothing
material remains; further work would be in the "would be nice" category
(richer alt-Prelude detection, BindStmt-aware do-block mutations, etc.).

### Recently shipped

- ✅ **Project-wide HIE candidate source.** A new fifth source for
      `pickId`: every `.hie` under `dist-newstyle` for the home
      package and packages in `build-depends` (library components
      only) is indexed by type-key. Filters at package, component,
      and operator level prevent compile-broken mutations. Optional
      `--auto-import` injects `import qualified Mod` for
      cross-module candidates.
- ✅ **Module-local FunBind candidate source.** Same-type top-level
      bindings in the current module are now offered as candidates.
      Drove the largest single coverage improvement on hydra-tx
      (39 → 29 no-mutation functions; −26%).
- ✅ **Nullary ADT sibling swap.** Same-module and external data
      constructors are looked up via HscEnv/TcGblEnv and offered as
      candidates when the original is a nullary constructor of an
      enum-like ADT.
- ✅ **Polymorphic-aware literals.** A bare `42` under a
      `Num a => a -> a` signature now mutates via the Int-backed
      registry spec. `Fractional` / `IsString` mapped likewise.
- ✅ **Wider literal registry.** Added `Word`, `Word8/16/32/64`,
      `Int8/16/32/64`, `Float`, `Natural`, `Text`, `ByteString`
      specs. Text/ByteString are guarded by an `OverloadedStrings`
      detection so we don't emit `String`-shaped splices when the
      extension isn't enabled.
- ✅ **Type-key canonicalisation.** GHC's tidied HIE rendering
      emits `Unit` and `Tuple2 a b` where users write `()` and
      `(a, b)`. The renderer now canonicalises so registry lookups
      hit.
- ✅ **NamedFieldPuns guard.** Hole classification refuses
      record-pun-position identifiers (`{ headId, count }`) for
      both IdHole and LocalIdHole; the previous behaviour
      produced syntactically-invalid `{ Mod.testHeadId, count }`
      splices.
- ✅ **Defer-type-errors retry + sweep skip summary.** The compile
      path retries with `-fdefer-type-errors` on detected type
      errors so marginal-correctness files yield mutations for
      their valid functions. The sweep summary line reports
      `skipped-files=N (total-files=N)` so silent skips are
      visible.
- ✅ **Auto-import injection.** Behind `--auto-import`. Cross-module
      project-HIE candidates get a `Mod.name` splice plus an
      `import qualified Mod` line at the end of the import block
      (computed via `findImportInsertOffset`). Off by default;
      every mutation otherwise stays a local edit.
- ✅ **`--out-dir DIR` sweep output.** Each unique mutation is
      written to `<DIR>/<Module>.<fn>.diff`, numbered for multiple
      mutations per function. CWD-relative diff labels so the
      patches apply via `patch -p1` from where `hie-fuzz` was
      invoked.
- ✅ **IfFlip removed.** The `if c then a else b` → `if not (c)
      then b else a` rewrite was found to be low-value in
      practice; deleted along with its fixture and golden.
- ✅ **`-Wno-unused-packages` suppression.** Real cabal projects
      list many packages in `build-depends`; our internal compile
      doesn't always use them, which generated GHC-42258 warnings
      that leaked into the user's terminal. Suppressed at every
      internal GHC invocation. Placed *after* the project's
      cabal `ghc-options` (last-flag-wins) so the project's own
      `-Wall -Wunused-packages` can't re-enable.
- ✅ **TcM-driven `Nothing` inference.** When the HIE ancestor walk and
      the local-binder fallback both bail, the matcher now consults the
      typechecked AST (`tcg_binds`) for the use-site solved type — so
      a `Nothing` inside `Box Nothing :: Box Int` (parent is `Box T`,
      not `Maybe T`) mutates to `Box (Just 0)`. The
      no-`Just undefined` invariant still holds.
- ✅ **GHC-API-driven `(..)` resolution.** The promoted in-process GHC
      compile makes the External Package State available; `(..)`
      expansion consults it before shelling out to `ghc -e ":info"`.
      Residual failures emit a `[hie-fuzz] DotDotResolutionFailed`
      warning when `HIE_FUZZ_DEBUG=1` is set.
- ✅ **Qualified-import mutation.** `import qualified Data.List as L`
      no longer makes `L.head` invisible to the walker. The picker
      threads a module-to-alias map so any chosen replacement is
      re-qualified when the candidate is reachable only through a
      qualifier; bare-visible candidates (e.g. via Prelude) splice
      bare. See `tests/T31_QualifiedSwap.hs` for the regression
      fixture.
- ✅ **Hoogle response HTML-decoding.** A pre-existing bug where
      `&gt;` in Hoogle JSON broke the type-body match (so
      `:: [a] -> [a]` queries returned zero candidates) was fixed
      as a side effect of the qualified-import work — every
      previously-failing IdHole now sees the candidate set Hoogle
      actually returned.
- ✅ **Shared HIE across sweep attempts.** Each file in `--sweep` is
      compiled exactly once; per-function attempts reuse the result.
      ~40% wall-time reduction on the demos sweep.
- ✅ **`--per-function N` = N unique mutations.** Iterates shuffled
      hole indices until N distinct diffs are collected or all holes
      are exhausted, instead of paying for N blind attempts.
- ✅ **Dead-hole coverage in `--sweep`.** Per-function lines now show
      `(holes=H live=L dead=D)` so silent give-ups are visible.
- ✅ **Real `Cabal` library parser.** Replaces the text-grep extractor;
      `common` stanzas and per-component overrides are now honoured.
- ✅ **Lambda eta-reduction, single-use let inlining, case-of-known-Just
      collapse.** Three new structural rewrites in the mutation catalogue.
- ✅ **localTypes-aware `Nothing` inference.** A `Maybe T`-typed local
      binder is now treated as a candidate inner type when the ancestor
      walk doesn't pin one down.
- ✅ **In-process tasty tests.** New library entry points
      (`prepareForMutation`, `mutatePrepared`) let the suite exercise
      fixtures without `cabal run` startup per attempt; `FORBID`
      assertions run from Haskell directly.
- ✅ **`--diff` flag.** Emits a git-style unified diff applicable via
      `git apply` / `patch -p1`. Under `--sweep`, each unique mutation
      becomes an independent diff block.
