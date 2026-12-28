#!/bin/bash
# Check the model of the live reload (live_patch.nim writes it) with tlanif. Each row
# compares the verdict with the expected one; exit status 0 iff every row agrees. A row
# names the guard that is switched off, "none" is the real protocol. "probe" rows assert
# that a situation is reached at all: without them the invariants could be vacuous.
#
# Usage: run_live_patch_tlanif.sh      TRACES=<dir> keeps the counterexamples

set -u
cd "$(dirname "$0")"
if [ -x ../../tlanif/bin/tlanif ]; then TLANIF=../../tlanif/bin/tlanif
elif command -v tlanif >/dev/null 2>&1; then TLANIF=tlanif
else echo "tlanif not found: build it with 'nim c -d:release -o:bin/tlanif src/tlanif.nim' in ../../tlanif" >&2; exit 1; fi
"$TLANIF" --help | grep -q -- --check: || { echo "this tlanif has no --check" >&2; exit 1; }

# The rows after none:LOOPS make the proc a loop (the last size), without signals and
# refusals: with them the model has 21,483,888 states and takes 38 minutes.
LOOPS=2,2,0,0,1,1 LOOPSTATES=484912
# The rows after that have a program that calls maybeHotCodeReload.
ASKS=2,2,0,0,1,0,1
ALL=TypeOK,NobodyRuns,WillStop,NoStrayStop,SignalsOnce,SignalsKept,PassiveFinishes,RefusedIsUnchanged,NewCallsAreNew,CountersRight,NobodyIsLeft,SomebodyWaits
TMP="$(mktemp -d)"; trap 'rm -rf "$TMP"' EXIT
nim c --hints:off --nimcache:"$TMP/nimcache" -o:"$TMP/live_patch" live_patch.nim || exit 1
status=0
# name:expected states (pass), or the invariant that breaks
for row in none:776756 newborn:WillStop knownOnly:791564 giveBack:SignalsKept \
           keepsHeld:SignalsOnce stateJumps:PassiveFinishes noJump:NewCallsAreNew \
           noObstacle:CountersRight refuseLate:RefusedIsUnchanged sendAgain:NoStrayStop \
           noWait:NobodyRuns noPassiveJump:NewCallsAreNew \
           probe:NoBirthInStop probe:NoSignalInStop probe:NoLateStop probe:NoMove \
           probe:NoOldPassive probe:NoOldF probe:NoRefusal probe:NoNewPassive \
           none:LOOPS:$LOOPS loopUnseen:CountersRight:$LOOPS noObstacle:CountersRight:$LOOPS \
           probe:NoLoopOn:$LOOPS \
           none:583202:$ASKS noRelease:NobodyIsLeft:$ASKS plainAnswer:NobodyIsLeft:$ASKS \
           probe:NoAnswer:$ASKS probe:NoLateAnswer:$ASKS probe:NoNextAsk:$ASKS; do
  IFS=: read -r name want sizes <<<"$row"
  off=$name; checks=$ALL
  [ "$name" = probe ] && { off=none; checks=$want; }
  [ "$want" = LOOPS ] && want=$LOOPSTATES
  "$TMP/live_patch" "$off" ${sizes//,/ } > "$TMP/m.nif" || exit 1
  start=$SECONDS
  "$TLANIF" --jobs:0 --max-states:5000000 --check:$checks "$TMP/m.nif" > "$TMP/out" 2>&1
  [ -z "${TRACES:-}" ] || cp "$TMP/out" "$TRACES/$name-$want${sizes:+-$sizes}.txt"
  got="$(sed -n -e 's/^ok — explored \([0-9]*\) states$/\1/p' -e 's/^invariant violated: //p' "$TMP/out")"
  mark=ok
  [ "$got" = "$want" ] || { mark=MISMATCH; status=1; tail -3 "$TMP/out"; }
  printf '%-13s expected %-19s got %-19s %4ss  %s %s\n' "$name" "$want" "${got:-ERROR}" $((SECONDS - start)) "$mark" "$sizes"
done
exit $status
