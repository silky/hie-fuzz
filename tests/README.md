# hie-fuzz behavior tests

Companion to `demos/`. The demos are small showcases (1–6 mutation sites);
these fixtures pack 15–25 mutation sites per binding, each focused on one
dimension of the engine's behavior.

## Layout

```
tests/
├── T01_Arithmetic.hs          density of Num/Integral ops + Int literals
├── T02_Comparisons.hs         density of Ord/Eq + Bool combinators
├── T03_ListBag.hs             density of list combinators
├── T04_HigherOrder.hs         folds, zips, scans
├── T05_WhereHeavy.hs          walker must descend into `where` bindings
├── T06_LetNesting.hs          walker must descend into nested `let`
├── T07_LambdasAndSections.hs  holes inside lambda bodies + operator sections
├── T08_CaseAndIf.hs           case alternatives, nested case, constructors
├── T09_NonPreludeImport.hs    identifier resolution for explicit imports
└── T10_StringConcat.hs        String/Char literal density + ++/show/replicate
```

Each fixture starts with a header comment that declares:

- `-- TARGET: <fn>` — the binding the runner will mutate.
- `-- DIMENSION: …` — the engine behavior under test.
- The full expected mutation surface (LitHoles + IdHoles).
- Expected outcomes over a sweep.

## Running

```sh
# Default: 10 sweeps per fixture, group identical outputs.
./tests/run.sh

# Dump the classified holes for each fixture (deterministic, no Hoogle).
MODE=holes ./tests/run.sh

# More sweeps.
N=30 ./tests/run.sh

# Different Hoogle (env honored by tests/run.sh, passed to hie-fuzz via --hoogle-url).
HOOGLE_URL=http://localhost:8080 ./tests/run.sh
```

## What the suite tests today vs. tomorrow

**Today (passes if engine + Hoogle agree):**

- Hole discovery — every literal and in-scope identifier should appear in
  `MODE=holes` output, classified correctly (`LitHole` vs `IdHole`).
- Mutation breadth — `MODE=sweep` should produce N distinct-looking outputs
  per fixture for the dense fixtures (T01–T04, T07).
- Scope descent — T05/T06 mutations should touch the local bindings, not
  just the top-level expression. If only the head expression ever mutates,
  the walker is bailing at the scope boundary.

**Iterations to come:**

- Promote `MODE=holes` output to **golden files** under `tests/expected/`
  so hole-discovery regressions fail loudly. (Deterministic; safe to
  golden-test today.)
- Add a `--seed` flag to the CLI and thread it through `pickId` so mutation
  output becomes deterministic given a fixed Hoogle response. Then we can
  pin specific (hole, alternative) pairs and assert them.
- Wire the runner into `cabal test` via a Tasty test tree that shells out
  to `cabal run hie-fuzz` and parses the result. Or, expose `mutateFile`
  as a library entry point and call it directly from the tests.
- Coverage check: per fixture, parse the `MODE=sweep` output to assert that
  *every* declared hole produced ≥1 mutation. Auto-flag dead holes.

## Adding a new fixture

1. Drop `Txx_Name.hs` into this directory.
2. Add a `-- TARGET:` comment naming the function.
3. Document the dimension + expected surface in the header comment.
4. The runner picks it up on the next invocation; no other plumbing.
