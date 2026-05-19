# hie-fuzz behavior tests

Companion to `demos/`. The demos are small showcases (1–6 mutation sites);
these fixtures pack 15–25 mutation sites per binding (more for the dense
ones) and each focuses on one dimension of the engine's behavior.

## Layout

Fixtures are split by what they exercise. There are currently 41
(`T16_IfFlip.hs` was deleted along with the `IfFlip` rewrite).

| Range | Dimension |
|---|---|
| T01–T04 | Density: dense arithmetic / Ord / list / higher-order. |
| T05–T07 | Walker: descending into `where`, nested `let`, lambda + section bodies. |
| T08 | Case alternatives, nested case, constructors. |
| T09–T10 | Identifier resolution under explicit imports; String/Char + concat. |
| T11–T14 | Constructors, magic-blacklist leak, `Just`/`Nothing`. |
| T15 | Negative-literal handling under `parenIfNeg`. |
| T17–T22 | Polymorphic `Nothing`, multi-line / hiding / no-implicit-Prelude imports, comments in import block. |
| T23–T26 | List cons/append, `(..)` constructor expansion, NotDrop, NegateDrop. |
| T27–T30 | ArithIdentity, TupleSwap, ListElementDrop, ArithSeqNudge. |
| T31 | Qualified-import re-qualification of the splice. |
| T32 | LocalIdHole (scalar-variable replacement). |
| T33–T35 | LambdaToId, CaseArmSwap, PatWildcard. |
| T36–T39 | FromIntegralDrop, SeqDrop, BangDrop, RecordFieldSwap. |
| T40 | Module-local same-type candidate discovery. |
| T41 | Nullary ADT sibling swap (enum-like types). |
| T42 | NothingExpr `(Just (undefined :: T))` fallback for user-defined inner types. |

Each fixture starts with a header comment that declares:

- `-- TARGET: <fn>` — the binding the runner will mutate.
- `-- DIMENSION: …` — the engine behavior under test.
- Optionally `-- EXPECT: <substring>`, `-- FORBID: <substring>`, and
  `-- EXPECT_MUTATIONS: <N>` assertions. The runner enforces these
  against the observed `MODE=sweep` diffs.

`tests/expected/<name>.holes` is the golden file for that fixture —
the deterministic hole-classification dump compared by
`MODE=goldens`.

## Running

```sh
# Default: 15 sweeps per fixture, group identical outputs, evaluate
# EXPECT/FORBID/EXPECT_MUTATIONS assertions.
./tests/run.sh

# Dump the classified holes for each fixture (deterministic, no
# Hoogle).
MODE=holes ./tests/run.sh

# Compare hole classification against tests/expected/*.holes goldens.
MODE=goldens ./tests/run.sh

# Regenerate the golden files (after an intentional walker change).
UPDATE_GOLDENS=1 MODE=goldens ./tests/run.sh

# Exercise each declared hole individually via --hole-index; report
# live / no-change / dead.
MODE=cover ./tests/run.sh

# Produce N mutations and check each compiles under `ghc -fno-code`.
# Strongest correctness signal; slow.
MODE=typecheck ./tests/run.sh

# Override sweep count.
N=30 ./tests/run.sh

# Different Hoogle. The variable is local-only — `tests/run.sh`
# forwards it to `hie-fuzz` via `--hoogle-url`.
HOOGLE_URL=http://localhost:8080 ./tests/run.sh
```

## Adding a new fixture

1. Drop `Txx_Name.hs` into this directory.
2. Add a `-- TARGET:` comment naming the function.
3. Add `-- DIMENSION: …` and any `-- EXPECT:` / `-- FORBID:` /
   `-- EXPECT_MUTATIONS: N` assertions.
4. Regenerate goldens once: `UPDATE_GOLDENS=1 MODE=goldens ./tests/run.sh`.
5. Verify: `MODE=goldens ./tests/run.sh` should exit 0.

The runner picks up new `Txx_*.hs` files automatically.

## Tasty integration

`cabal test` runs five things via `test/Main.hs`:

- The shell harness (`MODE=goldens`, `MODE=sweep`, `MODE=typecheck`)
  via `runShell` wrappers.
- An in-process group that calls `prepareForMutation` +
  `mutatePrepared` directly from Haskell. Doesn't pay per-attempt
  subprocess cost. Enforces `FORBID` assertions in pure code;
  `EXPECT` / `EXPECT_MUTATIONS` stay in the shell harness because
  they depend on Hoogle availability and RNG variance.
