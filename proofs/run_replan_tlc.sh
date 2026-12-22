#!/bin/bash
# Run TLC on the model of planning a proc again (replan.tla): the four machines, each
# with one register less than it promises, and six bug injections. Each row compares the
# verdict with the expected one; exit status 0 iff every row agrees.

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
cp replan.tla "$TMP/"

# `regs`: one proc, five steps deep, no constants. `state`: two procs, two deep, two
# constants, for what a proc leaves to the next attempt and to the next proc.
check() { # index, row
  local machine bridges callee bound bug what want wantProp depth procs consts
  IFS=: read -r machine bridges callee bound bug what want wantProp <<<"$2"
  if [ "$what" = regs ]; then depth=5 procs=1 consts="{0}"
  else depth=2 procs=2 consts="{0, 1, 2}"; fi
  local cfg="$TMP/$1.cfg" out got states prop="" mark=ok
  sed -e "s/Bridges = .*/Bridges = $bridges/" -e "s/Callee = .*/Callee = $callee/" \
      -e "s/Bound = .*/Bound = $bound/" -e "s/Depth = .*/Depth = $depth/" \
      -e "s/Procs = .*/Procs = $procs/" -e "s/Consts = .*/Consts = $consts/" \
      -e "s/Bug = .*/Bug = \"$bug\"/" replan.cfg > "$cfg"
  out="$("${TLC[@]}" -workers 2 -metadir "$TMP/meta-$1" -config "$cfg" \
        "$TMP/replan.tla" 2>&1)"
  if grep -q "No error has been found" <<<"$out"; then got=pass
  elif grep -qE "is violated|properties were violated|was violated" <<<"$out"; then got=FAIL
  else got=ERROR; echo "$out" | tail -20; fi
  states="$(grep -oE '[0-9,]+ distinct states found' <<<"$out" | tail -1 | tr -d , | grep -oE '^[0-9]+')"
  prop="$(grep -oE 'Invariant [A-Za-z]+ is violated' <<<"$out" | head -1 | awk '{print $2}')"
  # `Termination` is the only temporal property, and TLC does not always name it.
  if [ "$got" = FAIL ] && [ -z "$prop" ]; then prop=Termination; fi
  [ "$got" = "$want" ] || mark=MISMATCH
  [ "$want" = pass ] || [ "$prop" = "$wantProp" ] || mark=MISMATCH
  printf '%-8s bound=%s %-10s %-5s expected %-5s %-12s got %-5s %-12s %7s states  %s\n' \
         "$machine" "$bound" "$bug" "$what" "$want" "$wantProp" "$got" "$prop" \
         "${states:-?}" "$mark" > "$TMP/$1.txt"
}

# machine:bridges:callee-saved:bound:bug:configuration:want:property
# The numbers are those of src/arkham/{x64,risc}/machine*.nim (`bridgeRegs`, on x86-64
# r10 and r11; `intCalleeSaved`; `withheldBound`).
ROWS=(x64:2:6:3:none:regs:pass:      x64:2:6:2:none:regs:FAIL:NeverRefused
      a64:3:10:2:none:regs:pass:     a64:3:10:1:none:regs:FAIL:NeverRefused
      rv32:2:10:3:none:regs:pass:    rv32:2:10:2:none:regs:FAIL:NeverRefused
      cortexm:3:4:2:none:regs:pass:  cortexm:3:4:1:none:regs:FAIL:NeverRefused
      x64:2:6:3:none:state:pass:
      x64:2:6:3:hold:regs:FAIL:NeverRefused
      x64:2:6:3:oneStep:regs:FAIL:NeverRefused
      cortexm:3:4:4:atomic:regs:FAIL:NeverRefused
      x64:2:6:3:keepPool:state:FAIL:Named
      x64:2:6:3:keepLabels:state:FAIL:NoTrace
      x64:2:6:3:sameAgain:regs:FAIL:Termination)
for i in "${!ROWS[@]}"; do
  check "$i" "${ROWS[$i]}" &
  while [ "$(jobs -rp | wc -l)" -ge 4 ]; do wait -n; done
done
wait
status=0
for i in "${!ROWS[@]}"; do
  cat "$TMP/$i.txt"
  grep -q ' ok$' "$TMP/$i.txt" || status=1
done
exit $status
