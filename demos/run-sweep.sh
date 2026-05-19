#!/usr/bin/env bash
# Run hie-fuzz N times against each demo and print a compact report.
set -u
HOOGLE_URL=${HOOGLE_URL:-https://hoogle.haskell.org}
N=${N:-5}

declare -A TARGET=(
  [D01_Arith]=compute
  [D02_Bool]=inRange
  [D03_String]=greet
  [D04_List]=process
  [D05_Where]=total
  [D06_Let]=calc
  [D07_If]=abs\'
  [D08_Polymorphic]=apply
  [D09_Broken]=bad
  [D10_MultiEqn]=factorial
  [D11_Maybe]=fromMaybeOr
  [D12_Unicode]=target
  [D13_Qualified]=sorted
)

cd "$(dirname "$0")/.."
for demo in D01_Arith D02_Bool D03_String D04_List D05_Where D06_Let D07_If D08_Polymorphic D09_Broken D10_MultiEqn D11_Maybe D12_Unicode D13_Qualified; do
  fn=${TARGET[$demo]}
  echo "=== $demo  (target: $fn) ==="
  for i in $(seq 1 "$N"); do
    out=$(cabal run -v0 hie-fuzz -- --hoogle-url "$HOOGLE_URL" "demos/$demo.hs" "$fn" 2>&1)
    # collapse whitespace, find a good summary line
    summary=$(echo "$out" \
      | grep -E '^(error:|.*=.*[^[:space:]]|.*<-.*)' \
      | grep -v '^module ' \
      | head -3 \
      | tr '\n' ' ' \
      | sed 's/  */ /g')
    if [ -z "$summary" ]; then summary="(no diff)"; fi
    printf '  %d: %s\n' "$i" "$summary"
  done
done
