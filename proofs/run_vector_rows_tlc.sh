#!/bin/bash
# Run TLC on the vector-row model (vector_rows.tla). Each row compares the verdict
# with the expected one; exit status 0 iff every row agrees. The last two are
# probes: the budget of two scratch registers is reached, so one would not do.

set -u
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
YRC_PROOF_DIR="$(cd "$SCRIPT_DIR/../../yrc-proof" 2>/dev/null && pwd || true)"
cd "$SCRIPT_DIR"

if command -v tlc >/dev/null 2>&1; then TLC=(tlc)
elif [ -n "$YRC_PROOF_DIR" ] && [ -x "$YRC_PROOF_DIR/tlc" ]; then TLC=("$YRC_PROOF_DIR/tlc")
elif [ -n "$YRC_PROOF_DIR" ] && [ -f "$YRC_PROOF_DIR/tla/tla2tools.jar" ]; then
  TLC=(java -XX:+UseParallelGC -cp "$YRC_PROOF_DIR/tla/tla2tools.jar" tlc2.TLC)
elif [ -f "$HOME/tla2tools.jar" ]; then TLC=(java -XX:+UseParallelGC -cp "$HOME/tla2tools.jar" tlc2.TLC)
else echo "TLC not found." >&2; exit 1; fi

TMP="$(mktemp -d)"; trap 'rm -rf "$TMP"' EXIT
cp vector_rows.tla "$TMP/"
status=0
n=0
# bug:temps:want:invariant
for row in none:2:pass: clobberB:2:FAIL:Correct avxDest:2:FAIL:Correct \
           foldAlias:2:FAIL:Correct lowMove:2:FAIL:Correct \
           none:1:FAIL:TempBudget probe:2:FAIL:NeverFull; do
  IFS=: read -r bug temps want wantInv <<<"$row"
  n=$((n + 1))
  cfg="$TMP/$n.cfg"
  sed -e "s/VecTemps = 2/VecTemps = $temps/" vector_rows.cfg > "$cfg"
  if [ "$bug" = probe ]; then sed -i -e "s/^  TempBudget/  $wantInv/" "$cfg"
  else sed -i -e "s/Bug = \"none\"/Bug = \"$bug\"/" "$cfg"; fi
  out="$("${TLC[@]}" -workers auto -metadir "$TMP/meta-$n" -config "$cfg" \
        "$TMP/vector_rows.tla" 2>&1)"
  if grep -q "No error has been found" <<<"$out"; then got=pass
  elif grep -q "is violated" <<<"$out"; then got=FAIL
  else got=ERROR; echo "$out" | tail -20; fi
  states="$(grep -oE '[0-9,]+ distinct states found' <<<"$out" | tail -1 | tr -d , | grep -oE '^[0-9]+')"
  inv="$(grep -oE 'Invariant [A-Za-z]+ is violated' <<<"$out" | head -1 | awk '{print $2}')"
  mark=ok
  [ "$got" = "$want" ] || mark=MISMATCH
  [ "$want" = pass ] || [ "$inv" = "$wantInv" ] || mark=MISMATCH
  [ $mark = ok ] || status=1
  printf '%-9s temps=%s expected %-5s %-11s got %-5s %-11s %6s states  %s\n' \
         "$bug" "$temps" "$want" "$wantInv" "$got" "${inv:-}" "${states:-?}" "$mark"
done
exit $status
