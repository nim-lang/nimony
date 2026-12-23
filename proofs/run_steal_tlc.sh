#!/bin/bash
# Run TLC on the model of borrowing a register while emitting (arkham_steal). Each row
# compares the verdict with the expected one; exit status 0 iff every row agrees.
#
#   none                                                                     pass
#   none, one register fewer than one step holds and reads                   FAIL (Total)
#   stealRead         a register the step itself reads is borrowed           FAIL
#   freeTwice         the end of a loan leaves the register free             FAIL
#   keepLoan          a step ends before it gives the register back          FAIL
#   oldestLoan        lent twice over, the first loan ends instead of the last  FAIL
#   borrowAcrossJump  a loan starts or ends between a jump and its label     FAIL
# Probe rows must FAIL on the correct spec (the path is reached).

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
cp arkham_steal.tla "$TMP/"
status=0
n=0
# bug:registers:locals:depth:want:invariant
for row in none:3:1:3:pass: none:3:2:2:pass: none:2:2:2:FAIL:Total \
           stealRead:3:2:2:FAIL: freeTwice:3:2:2:FAIL: keepLoan:3:2:2:FAIL: oldestLoan:3:1:3:FAIL: \
           borrowAcrossJump:3:2:2:FAIL:Safe \
           probe:3:2:2:FAIL:NoNestedLoan probe:3:2:2:FAIL:NoLentReserve \
           probe:3:2:2:FAIL:NoLoanAtLabel; do
  IFS=: read -r bug regs locals depth want wantInv <<<"$row"
  n=$((n + 1))
  cfg="$TMP/$n.cfg"
  if [ "$bug" = probe ]; then
    sed -e '/^INVARIANT/d' arkham_steal.cfg > "$cfg"
    echo "INVARIANT $wantInv" >> "$cfg"
  else
    sed -e "s/Bug = \"none\"/Bug = \"$bug\"/" arkham_steal.cfg > "$cfg"
  fi
  sed -i -e "s/MaxDepth = 3/MaxDepth = $depth/" "$cfg"
  [ "$regs" = 3 ] || sed -i -e 's/{r1, r2, r3}/{r1, r2}/' "$cfg"
  [ "$locals" = 1 ] || sed -i -e 's/{a}/{a, b}/' "$cfg"
  out="$("${TLC[@]}" -workers auto -metadir "$TMP/meta-$n" -config "$cfg" \
        "$TMP/arkham_steal.tla" 2>&1)"
  if grep -q "No error has been found" <<<"$out"; then got=pass
  elif grep -q "is violated" <<<"$out"; then got=FAIL
  else got=ERROR; echo "$out" | grep -A3 -m2 "Error\|Reason"; fi
  states="$(grep -oE '[0-9,]+ distinct states found' <<<"$out" | tail -1 | tr -d , | grep -oE '^[0-9]+')"
  inv="$(grep -oE 'Invariant [A-Za-z]+ is violated' <<<"$out" | head -1 | awk '{print $2}')"
  mark=ok
  [ "$got" = "$want" ] || mark=MISMATCH
  [ -z "$wantInv" ] || [ "$want" = pass ] || [ "$inv" = "$wantInv" ] || mark=MISMATCH
  [ $mark = ok ] || status=1
  printf '%-16s regs=%s locals=%s depth=%s expected %-5s %-14s got %-5s %-14s %7s states  %s\n' \
         "$bug" "$regs" "$locals" "$depth" "$want" "$wantInv" "$got" "${inv:-}" "${states:-?}" "$mark"
done
exit $status
