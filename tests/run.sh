#!/usr/bin/env bash
# Behavior tests for hie-fuzz.
#
#   MODE=holes ./tests/run.sh        -- per-fixture: dump classified holes
#   MODE=sweep ./tests/run.sh        -- per-fixture: N mutations, grouped by diff,
#                                       then EXPECT/FORBID assertions checked.
#   MODE=goldens ./tests/run.sh      -- per-fixture: compare hole classification
#                                       against tests/expected/<name>.holes.
#   UPDATE_GOLDENS=1 MODE=goldens .. -- regenerate the expected files instead
#                                       of comparing.
#   MODE=cover ./tests/run.sh        -- per-fixture: exercise each declared
#                                       hole individually (via --hole-index)
#                                       and report live / no-change / dead.
#   MODE=typecheck ./tests/run.sh    -- per-fixture: produce N mutations and
#                                       run `ghc -fno-code` on each; report
#                                       which mutations fail to typecheck.
#                                       Informational; doesn't fail by default.
#   N=20 ./tests/run.sh              -- override sweep count (default 10)
#
# Each Txx_*.hs file declares its target via `-- TARGET: <name>` on the
# first comment line after the module header. Fixtures may additionally
# declare:
#
#   -- EXPECT: <substring>          at least one diff must contain this
#   -- FORBID: <substring>          no diff may contain this
#   -- EXPECT_MUTATIONS: <N>        at least N distinct non-trivial mutations
#                                   were observed (i.e. not "(no change)" and
#                                   not "ERROR:..."). Useful when the target
#                                   exposes only a handful of holes.
#
# EXPECT / FORBID use substring match (not regex). Assertions are evaluated
# after the sweep; the runner exits non-zero if any assertion fails.

set -u
HOOGLE_URL=${HOOGLE_URL:-https://hoogle.haskell.org}
N=${N:-15}
MODE=${MODE:-sweep}

cd "$(dirname "$0")/.."

# Resolve the binary once so per-hole probes don't pay cabal-run startup
# cost on every invocation.
HIE_FUZZ_BIN=$(cabal list-bin hie-fuzz:exe:hie-fuzz 2>/dev/null)

shopt -s nullglob
fixtures=( tests/T*.hs )
if [ "${#fixtures[@]}" -eq 0 ]; then
  echo "no fixtures found under tests/T*.hs" >&2
  exit 1
fi

# Render a unified diff hunk as a single line: "OLD  =>  NEW"
diff_oneline() {
  local src=$1 mut=$2
  diff --unified=0 "$src" "$mut" 2>/dev/null \
    | awk '
        /^---/ || /^\+\+\+/ || /^@@/ { next }
        /^-/ { sub(/^-/, ""); olds = olds (olds ? " | " : "") $0 }
        /^\+/ { sub(/^\+/, ""); news = news (news ? " | " : "") $0 }
        END {
          gsub(/^[ \t]+|[ \t]+$/, "", olds)
          gsub(/^[ \t]+|[ \t]+$/, "", news)
          if (olds == "" && news == "") print "(no change)"
          else printf "%s  =>  %s\n", olds, news
        }'
}

# Parse `-- EXPECT: text` / `-- FORBID: text` from a fixture. The text after
# the colon (and one space) is the substring to look for.
extract_assertions() {
  local f=$1 kind=$2
  grep -E "^-- ${kind}: " "$f" | sed -E "s/^-- ${kind}: //"
}

global_fail=0

for f in "${fixtures[@]}"; do
  name=$(basename "$f" .hs)
  target=$(grep -oE '^-- TARGET: [A-Za-z_][A-Za-z0-9_'\'']*' "$f" \
             | head -1 | awk '{print $3}')
  if [ -z "${target:-}" ]; then
    echo "=== $name === (skip: no TARGET comment)"
    continue
  fi
  echo "=== $name (target: $target) ==="

  case "$MODE" in
    holes)
      HIE_FUZZ_DEBUG=1 cabal run -v0 hie-fuzz:exe:hie-fuzz -- --hoogle-url "$HOOGLE_URL" "$f" "$target" 2>&1 \
        | awk '/^holes/,/^---/' \
        | grep -v '^---' \
        | sed 's/^/  /'
      ;;
    goldens)
      # The stable, comparable part of the dump is everything before the raw
      # AST dump: imports-in-scope, function span, and the holes list.
      mkdir -p tests/expected
      expected="tests/expected/${name}.holes"
      actual=$(HIE_FUZZ_DEBUG=1 cabal run -v0 hie-fuzz:exe:hie-fuzz -- --hoogle-url "$HOOGLE_URL" "$f" "$target" 2>&1 \
                 | awk '/^--- raw AST/{exit} {print}')
      if [ "${UPDATE_GOLDENS:-}" = "1" ]; then
        printf '%s\n' "$actual" > "$expected"
        echo "  recorded $expected"
      elif [ ! -f "$expected" ]; then
        echo "  MISSING $expected (run UPDATE_GOLDENS=1 to record)"
        global_fail=1
      elif printf '%s\n' "$actual" | diff -q - "$expected" >/dev/null 2>&1; then
        echo "  GOLDEN ok"
      else
        echo "  GOLDEN FAIL  diff against $expected:"
        printf '%s\n' "$actual" | diff -u "$expected" - | head -20 | sed 's/^/    /'
        global_fail=1
      fi
      ;;
    sweep)
      tmp_src=$(mktemp)
      tmp_mut=$(mktemp)
      tmp_diffs=$(mktemp)
      printf '%s' "$(cat "$f")" > "$tmp_src"
      for _ in $(seq 1 "$N"); do
        out=$("$HIE_FUZZ_BIN" --hoogle-url "$HOOGLE_URL" "$f" "$target" 2>&1)
        if echo "$out" | head -1 | grep -q '^error:'; then
          echo "ERROR: $(echo "$out" | head -1)" >> "$tmp_diffs"
          continue
        fi
        printf '%s' "$out" > "$tmp_mut"
        diff_oneline "$tmp_src" "$tmp_mut" >> "$tmp_diffs"
      done
      sort "$tmp_diffs" | uniq -c | sort -rn | sed 's/^/ /'

      # Assertion evaluation -- substring match against the full diffs file.
      local_fail=0
      while IFS= read -r expect; do
        [ -z "$expect" ] && continue
        if grep -qF -- "$expect" "$tmp_diffs"; then
          echo "  EXPECT ok  : $expect"
        else
          echo "  EXPECT FAIL: $expect"
          local_fail=1
        fi
      done < <(extract_assertions "$f" EXPECT)
      while IFS= read -r forbid; do
        [ -z "$forbid" ] && continue
        if grep -qF -- "$forbid" "$tmp_diffs"; then
          echo "  FORBID FAIL: $forbid  (appeared in $(grep -cF -- "$forbid" "$tmp_diffs"))"
          local_fail=1
        else
          echo "  FORBID ok  : $forbid"
        fi
      done < <(extract_assertions "$f" FORBID)
      while IFS= read -r want; do
        [ -z "$want" ] && continue
        distinct=$(grep -vE "^(\(no change\)|ERROR:|$)" "$tmp_diffs" | sort -u | wc -l)
        if [ "$distinct" -ge "$want" ]; then
          echo "  EXPECT_MUTATIONS ok  : observed $distinct distinct (>= $want)"
        else
          echo "  EXPECT_MUTATIONS FAIL: observed $distinct distinct (< $want)"
          local_fail=1
        fi
      done < <(extract_assertions "$f" EXPECT_MUTATIONS)
      [ "$local_fail" -ne 0 ] && global_fail=1

      rm -f "$tmp_src" "$tmp_mut" "$tmp_diffs"
      ;;
    cover)
      # Count holes from the debug dump, then probe each --hole-index k
      # to see whether the engine can produce a mutation for that hole.
      hole_count=$(HIE_FUZZ_DEBUG=1 "$HIE_FUZZ_BIN" --hoogle-url "$HOOGLE_URL" "$f" "$target" 2>&1 \
                     | grep -E '^holes \([0-9]+\):' \
                     | head -1 \
                     | sed -E 's/.*\(([0-9]+)\):.*/\1/')
      if [ -z "${hole_count:-}" ]; then
        echo "  (could not determine hole count)"
        global_fail=1
      else
        echo "  total holes: $hole_count"
        live=0 ; no_change=0 ; dead=0 ; errored=0
        tmp_mut=$(mktemp)
        for k in $(seq 0 $((hole_count - 1))); do
          out=$("$HIE_FUZZ_BIN" --hoogle-url "$HOOGLE_URL" --seed 0 --hole-index "$k" "$f" "$target" 2>&1)
          if echo "$out" | head -1 | grep -q '^error: NoApplicableMutation'; then
            dead=$((dead + 1))
          elif echo "$out" | head -1 | grep -q '^error:'; then
            errored=$((errored + 1))
          else
            printf '%s' "$out" > "$tmp_mut"
            if cmp -s "$f" "$tmp_mut"; then
              no_change=$((no_change + 1))
            else
              live=$((live + 1))
            fi
          fi
        done
        rm -f "$tmp_mut"
        echo "  live $live  no-change $no_change  dead $dead  errored $errored"
        if [ "$dead" -gt 0 ] || [ "$errored" -gt 0 ]; then
          : # informational only -- don't fail the build
        fi
      fi
      ;;
    typecheck)
      # Produce N mutations and check each one still compiles. Slow -- one
      # ghc invocation per mutation -- but the strongest correctness signal
      # we have. Reports counts only; doesn't fail the run.
      tmp_mut=$(mktemp --suffix=.hs)
      pass=0 ; fail=0 ; skipped=0
      for _ in $(seq 1 "$N"); do
        out=$("$HIE_FUZZ_BIN" --hoogle-url "$HOOGLE_URL" "$f" "$target" 2>&1)
        if echo "$out" | head -1 | grep -q '^error:'; then
          skipped=$((skipped + 1))
          continue
        fi
        printf '%s' "$out" > "$tmp_mut"
        if ghc -fno-code -O0 "$tmp_mut" >/dev/null 2>&1; then
          pass=$((pass + 1))
        else
          fail=$((fail + 1))
          if [ "${SHOW_FAILED_MUTATIONS:-}" = "1" ]; then
            echo "  -- typecheck failure --"
            diff -u "$f" "$tmp_mut" | head -10 | sed 's/^/    /'
            ghc -fno-code -O0 "$tmp_mut" 2>&1 | head -3 | sed 's/^/    /'
          fi
        fi
      done
      rm -f "$tmp_mut"
      echo "  typecheck pass $pass  fail $fail  skipped $skipped"
      if [ "$fail" -gt 0 ]; then
        echo "  (set SHOW_FAILED_MUTATIONS=1 to see the failing diffs)"
      fi
      ;;
    *)
      echo "unknown MODE=$MODE (use 'holes', 'sweep', 'goldens', 'cover', 'typecheck')" >&2
      exit 2
      ;;
  esac
done

exit "$global_fail"
