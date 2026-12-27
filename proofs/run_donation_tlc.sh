#!/bin/bash
# Run TLC on the two last-use register donation models (#3563): the analyser's
# walk (donation_walk) and the x86-64 emitter (donation_emit). Each row compares
# the verdict with the expected one; exit status 0 iff every row agrees.
#
#   walk  none                                                             pass
#   walk  noThird      a third mention keeps `firstInUnit`                  FAIL (SafeOrder)
#   walk  noLoopExt    the walk ignores the loop back-edge                  FAIL (SafeOrder)
#   walk  noRestore    `iterStmts` does not restore `stmtStart`             pass (margin)
#   emit  none         analyser homes / baseline homes                      pass
#   emit  noWait       donate without waiting for the other mention         FAIL (ReadsIntact)
#   emit  markAny      `donateDone` on a bare home                          FAIL (ReadsIntact)
#   emit  callOk       an argument-register home donates across a call      FAIL (ReadsIntact)
#   emit  divOk/shiftOk with the analyser's homes                           pass (margin)
#   emit  divOk/shiftOk with any home the baseline compiles                 FAIL (NotStuck)
# Probe rows must FAIL on the correct spec (the path is reached). `AnalyserSound`
# is information, not a probe: see README.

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
cp donation_walk.tla donation_emit.tla "$TMP/"
status=0
n=0
# model:bug:homeRule:want:invariant   (an invariant with want=FAIL and bug=probe
# replaces the cfg's invariants)
for row in walk:none::pass: walk:noThird::FAIL:SafeOrder walk:noLoopExt::FAIL:SafeOrder \
           walk:noRestore::pass: \
           walk:probe::FAIL:NoDonation walk:probe::FAIL:NoPair \
           walk:probe::FAIL:NoCrossTree walk:probe::FAIL:NoLoopDecl \
           emit:none:analyser:pass: emit:none:baseline:pass: \
           emit:noWait:analyser:FAIL:ReadsIntact emit:markAny:analyser:FAIL:ReadsIntact \
           emit:callOk:analyser:FAIL:ReadsIntact \
           emit:divOk:analyser:pass: emit:shiftOk:analyser:pass: \
           emit:divOk:baseline:FAIL:NotStuck emit:shiftOk:baseline:FAIL:NotStuck \
           emit:probe:analyser:FAIL:NoDonation emit:probe:analyser:FAIL:NoPairDonation \
           emit:probe:analyser:FAIL:NoVolatileDonor emit:probe:analyser:FAIL:NoInPlace \
           emit:probe:analyser:FAIL:AnalyserSound; do
  IFS=: read -r model bug rule want wantInv <<<"$row"
  n=$((n + 1))
  cfg="$TMP/$n.cfg"
  if [ "$bug" = probe ]; then
    sed -e '/^INVARIANT/d' "donation_$model.cfg" > "$cfg"
    echo "INVARIANT $wantInv" >> "$cfg"
  else
    sed -e "s/Bug = \"none\"/Bug = \"$bug\"/" "donation_$model.cfg" > "$cfg"
  fi
  [ -z "$rule" ] || sed -i -e "s/HomeRule = \"analyser\"/HomeRule = \"$rule\"/" "$cfg"
  out="$("${TLC[@]}" -workers auto -metadir "$TMP/meta-$n" -config "$cfg" \
        "$TMP/donation_$model.tla" 2>&1)"
  if grep -q "No error has been found" <<<"$out"; then got=pass
  elif grep -q "is violated" <<<"$out"; then got=FAIL
  else got=ERROR; echo "$out" | tail -20; fi
  states="$(grep -oE '[0-9,]+ distinct states found' <<<"$out" | tail -1 | tr -d , | grep -oE '^[0-9]+')"
  inv="$(grep -oE 'Invariant [A-Za-z]+ is violated' <<<"$out" | head -1 | awk '{print $2}')"
  mark=ok
  [ "$got" = "$want" ] || mark=MISMATCH
  [ -z "$wantInv" ] || [ "$want" = pass ] || [ "$inv" = "$wantInv" ] || mark=MISMATCH
  [ $mark = ok ] || status=1
  printf '%-5s %-8s %-9s expected %-5s %-16s got %-5s %-16s %6s states  %s\n' \
         "$model" "$bug" "${rule:--}" "$want" "$wantInv" "$got" "${inv:-}" "${states:-?}" "$mark"
done
exit $status
