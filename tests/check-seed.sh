#!/usr/bin/env bash
# Determinism check: with `--seed N`, every (input, function, seed) tuple
# must produce identical output bytes across invocations.
#
# Probes a handful of fixtures and seeds; reports any non-determinism. Exits
# non-zero if any pair diverges.

set -u
HOOGLE_URL=${HOOGLE_URL:-https://hoogle.haskell.org}

cd "$(dirname "$0")/.."

probes=(
  "tests/T01_Arithmetic.hs:hot"
  "tests/T03_ListBag.hs:summarize"
  "tests/T08_CaseAndIf.hs:categorize"
  "tests/T13_MaybeJust.hs:lift"
  "tests/T15_NegLit.hs:ranges"
)

seeds=(0 1 42 100 999)

fail=0
for probe in "${probes[@]}"; do
  src=${probe%%:*}
  fn=${probe##*:}
  for seed in "${seeds[@]}"; do
    a=$(cabal run -v0 hie-fuzz:exe:hie-fuzz -- --hoogle-url "$HOOGLE_URL" --seed "$seed" "$src" "$fn" 2>&1)
    b=$(cabal run -v0 hie-fuzz:exe:hie-fuzz -- --hoogle-url "$HOOGLE_URL" --seed "$seed" "$src" "$fn" 2>&1)
    if [ "$a" = "$b" ]; then
      echo "ok   $src $fn  seed=$seed"
    else
      echo "FAIL $src $fn  seed=$seed"
      diff <(printf '%s' "$a") <(printf '%s' "$b") | head -10 | sed 's/^/    /'
      fail=1
    fi
  done
done

exit "$fail"
