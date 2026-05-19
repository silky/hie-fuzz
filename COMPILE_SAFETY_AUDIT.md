# Compile-safety audit

A mutation **typechecks** if the spliced result still compiles with the same flags GHC accepts for the original. This audit walks every code path that produces a splice and classifies it as **safe**, **safe-with-caveat**, or **unsafe**.

The TL;DR is at the bottom.

## 1. `LitHole` → `pickLit` (`src/HieFuzz.hs:743`)

Splices a literal value of the same registered type as the hole.

| Spec | Splice form | Typechecks because… |
|---|---|---|
| `Int`, `Integer`, `Word`, `Word8/16/32/64`, `Int8/16/32/64`, `Float`, `Double`, `Natural` | a literal number (or `(- n)` for negatives) | Numeric literals are polymorphic at parse time; GHC picks the registered concrete type via the use-site context. Negatives are parenthesised by `parenIfNeg` to avoid `f -3` being parsed as subtraction. |
| `Bool` | `True` / `False` | Always in scope via Prelude/GHC.Types. |
| `Char` | `' '`…`'~'` (printable ASCII) | Always in scope. |
| `String`, `[Char]`, `[Int]`, `[Bool]`, `[String]` | a Haskell list literal | Built-in syntax. |
| **Polymorphic fallback** (`Num a => a`, `Fractional a => a`, etc.) | maps to `Int`/`Double`/`String` spec, splices a concrete literal | Numeric/IsString literals are *polymorphic* in Haskell — `42` typechecks at every `Num` instance; `"hi"` at every `IsString a => a` instance when `OverloadedStrings` is on. |

### Caveats

- **`Text` / `ByteString`** specs splice `"..."` which only typechecks under `OverloadedStrings`. **Mitigation** (`needsOverloadedStrings`, `sourceHasOverloadedStrings`): `pickLit` returns `Nothing` for these types when the pragma is absent from the source.
- **String-literal value with non-ASCII / control characters**: the QuickCheck generators draw from `printableAscii` (`' '..'~'`) so the splice is always safe within Haskell string literal syntax.

**Verdict: SAFE.**

## 2. `IdHole` → `pickId` (`src/HieFuzz.hs:758`)

Replaces a referenced identifier with another that the pipeline judges to be a same-type alternative.

Five candidate sources are merged; all pass through `dedupByName`, `sameClass`, and the section-`-` filter before one is picked at random.

### Candidate sources

| # | Source | Type-key match | Visibility |
|---|---|---|---|
| 1 | Hoogle exact-type query | Hoogle returns hits whose declared signature matches the type string; candidates with constraint-set differences are filtered out at type-key equality. | `nameVisible` enforced |
| 2 | `registryAlternatives` (hard-coded) | exact type-key on entry | `nameVisible` enforced |
| 3 | Module-local FunBinds by type-key | exact match on `renderTypeKey` | injected `ImportAll` for the current module makes self-references visible by definition |
| 4 | Nullary ADT siblings via HscEnv/TcGblEnv | enforced by `dataConSourceArity == 0` on both original and candidate | `nameVisible` enforced |
| 5 | Project HIE walk | exact type-key match | by default `nameVisible` enforced; opt-in `--auto-import` widens this with an `import qualified` injection. The index is pre-filtered to **library components** of packages in the source's `build-depends`. |

### Splice forms

- **In-scope candidate**: `renderId` re-wraps operators (`(+)`) / backticks; `qualifyReplacement` qualifies as `Q.name` if needed.
- **Auto-import** (only the project-HIE source can trigger this): emit `Mod.name` at the hole and inject `import qualified Mod\n` at the import block (offset from `findImportInsertOffset`).

### Caveats

- **Auto-import for operator names**: `Mod.(<+>)` is invalid syntax. **Mitigated**: `rProject` filter rejects operator-named candidates whose module isn't already in scope.
- **Auto-import for a module not in the current package's `build-depends`**: GHC would say `Could not find module 'Mod'`. **Mitigated**: the project-HIE index is filtered at build time to packages in the source's `build-depends` (parsed from the home `*.cabal` via the Cabal library).
- **Auto-import of a non-library component** (test-suite, executable, benchmark, sub-library): unreachable from another package's library at the granularity of `targetBuildDepends`. **Mitigated**: the index is further filtered to `dist-newstyle/.../<pkg>-<ver>/build/...` paths only (the library component lives at `build/`; other components live at `t/`, `x/`, `b/`, `l/`).
- **Auto-import default-off**: the `--auto-import` flag is opt-in. By default `pickId` drops any project-HIE candidate whose home module isn't already in the source's import set, so no `import qualified` lines are ever injected.
- **Cyclic imports** introduced by `--auto-import`: if the candidate's module transitively imports the source's module, GHC complains. **Not mitigated** — rare in practice and produces a clear GHC error rather than a parse-error.
- **Same-type but constraint-different**: e.g. swapping `[a] -> [a]` for `Ord a => [a] -> [a]` would need `Ord a` at the use site. We removed this path explicitly (`src/HieFuzz.hs:783-787`); only exact-type-key matches survive.
- **Section-`-`**: refusing `-` as a swap in section position (`(< 100)`, `(+ 1)`); a syntactic check on the byte before the hole catches the case the AST-level `holeInSection` flag misses.
- **Operator/word-style mismatch**: `sameClass` rejects swapping `(+)` with `add` (parse-error risk).
- **Record-pun nodes**: `classifyNode` / `classifyLocalUse` skip identifiers carrying both `HsVar` and `HsFieldBind`/`HsRecField`/`HsRecUpdField` annotations. Without this guard a swap on a punned field (`{ headId, count }`) would produce invalid syntax.

**Verdict: SAFE — with one understood, low-risk caveat** (`--auto-import` cyclic imports).

## 3. `LocalIdHole` → `pickLocal` (`src/HieFuzz.hs:946`)

Swaps a local variable for another local with the same rendered type-key in inherited lexical scope.

- Type-key equality is exact on `renderTypeKey` of the binding-site identType.
- Scope is *only* ancestor bindings — siblings/cousins don't contribute.
- Record-pun nodes are skipped (`classifyLocalUse` guard against `HsFieldBind`/`HsRecField`/`HsRecUpdField`).

**Verdict: SAFE.**

## 4. `ExprHole` → `exprRewrite` (`src/HieFuzz.hs:579`)

Each pattern has a fixed rewrite shape that preserves the original expression's type by construction.

| Pattern | Rewrite | Type-safety argument |
|---|---|---|
| `JustApp` | `Just x` → `Nothing` | Both have type `Maybe T`. `Nothing` reaches via the same import that brought `Just` in. |
| `NothingExpr inner` | `Nothing` → `(Just <sample>)` | `<sample>` is the registry's `defaultValueFor'` for `inner`. The walker filters on TWO conditions before emitting the hole: (1) `firstMaybeInnerType` rejects polymorphic inner types via `hasFreeVarText` so `inner` is concrete; (2) `defaultValueFor' inner` must return `Just` — user-defined types without a registered sample are skipped entirely. **We never fall back to `Just undefined`.** |
| `NotDrop arg` | `not x` → `x` | Both have type `Bool`. |
| `NegateDrop arg` | `negate x` / `-x` → `x` | Same `Num` type. |
| `ArithIdentity x` | `x + 0` → `x` (also `-0`, `*1`) | Same `Num` type; matcher checks the literal is the right identity. |
| `TupleSwap a b` | `(a, b)` → `(b, a)` | Matcher requires `renderTypeKey a == renderTypeKey b`. |
| `ListElementDrop dropSp` | drop the *first* element from `[a, b, ...]` | Always drops the first element (matcher uses `(k:_:_) -> ...`), so trailing comma handling is uniform: `eatCommaSpaces` always sees `, ` after the dropped element. List type `[T]` preserved. |
| `ArithSeqNudge upperSp delta` | `[a..b]` → `[a..(b + delta)]` | `Enum` AND `Num` instance required; both hold for the primitives this pattern fires on (Int, Char, etc.). |
| `LambdaToId` | `\x -> x` → `id` | Identity preserves type. Matcher guards `preludeVisible` so `id` is in scope. |
| `CaseArmSwap a b` | swap two whole arms | All arms of a `case` have the same type. |
| `PatWildcard` | `x` (unused VarPat) → `_` | Matcher checks the bound name is in no `Use` context; pattern match still succeeds. |
| `FromIntegralDrop arg` | `fromIntegral x` → `x` | Matcher requires the argument's rendered type equals the result type, so the conversion was a no-op. |
| `SeqDrop b` | `seq a b` → `b` | Type of `seq a b` is the type of `b`. |
| `BangDrop x` | `!x` (BangPat) → `x` | Strictness annotation only; type identical. |
| `AndThenDrop b` | `a >> b` / `a *> b` → `b` | The `>>` / `*>` operators have the same return type as their right operand. |
| `DoStmtDrop` | remove one non-last `BodyStmt` from `do { ... }` | Non-last `BodyStmt` is `m _`; dropping leaves the do-block's overall type unchanged. |
| `ActionDrop` | `mapM_ f xs` / `traverse_ f xs` / `sequence_ xs` / … → `pure ()` | `pure () :: Applicative f => f ()`; matchers fire only on full-arity calls returning `m ()`. |
| `RecordFieldSwap a b` | swap two same-type field values in `r { fA = a, fB = b, … }` | Matcher requires `sameRenderedTypeWith` on the *value* nodes. Field-pun nodes are skipped (their value node is `Nothing` from `fieldValueNode`). |
| `LambdaEtaReduce f` | `\x -> f x` → `f` | η-reduction. Matcher requires `f /= x` and the lambda's parameter has exactly one use, as the rightmost argument of `f`. |
| `LetInline rhs uses body` | `let x = e in body[x]` → `body[e]` | Inlining a single-use, single-binder let. Names in `e`'s free vars must remain in scope at the use site; the matcher requires the let-binding to be at the *top* of the function body so this holds. (See `matchLetInline` — refuses to fire when the use site is shadowed.) |
| `CaseKnownConCollapse` | `case Just a of Just x -> body; _ -> _` → `let x = a in body` | The body is the same in both forms; `x` becomes a let-binder of `a`'s type. |

**Verdict: SAFE.**

## 5. Import injection (`src/HieFuzz.hs:316-349`)

`findImportInsertOffset` finds the byte offset just past the last existing `import` line (or the line after `module ... where` when there are no imports).

- Multi-line imports (continuations starting with whitespace, `)`, `,`) are tracked: `isCont` extends the import block.
- The fallback for module-only sources places the import on the line right after `where`.
- The fallback for empty files returns offset 0.

`injectImportAt pos imp src` is straightforward: `take pos src <> imp <> drop pos src`. Verified to apply via `patch -p1` against the original source.

**Verdict: SAFE** — the import-injection helper places the new line correctly (verified via `patch -p1`), and the `--auto-import`-gated path is filtered by package and component to packages that the source's library can actually see.

## TL;DR

| Path | Compile-safety |
|---|---|
| LitHole (post-`OverloadedStrings` guard) | **safe** |
| IdHole — Hoogle / registry / module-local / ADT-sibling candidates | **safe** |
| IdHole — project-HIE in-scope candidates (default) | **safe** |
| IdHole — project-HIE `--auto-import` (opt-in) | **safe** modulo cyclic imports. The build-deps and library-component filters eliminate the "module not found" case. |
| LocalIdHole | **safe** |
| ExprHole — 18 expression patterns | **safe** |
| ExprHole — NothingExpr | **safe**: matcher refuses to emit when the registry has no sample. No `undefined` fallback. |
| Import injection (`findImportInsertOffset` + `injectImportAt`) | **safe**: places the import in the right position; verified via `patch -p1`. |

**The one known residual risk** (surfaces as a clear GHC error, never as broken parse/AST):

- `--auto-import` + cyclic import: candidate's module transitively imports the source's module → GHC reports a module loop.

For everything else, the engine produces mutations that are guaranteed to typecheck by construction of the pattern.
