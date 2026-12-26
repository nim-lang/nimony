#!/bin/sh
# Starts an example and changes it while it runs. Works on a copy, so edit that as you like.
#   try.sh run 01-clock        builds step 1 and runs it, until Ctrl-C
#   try.sh step 01-clock 2     from another terminal: brings the program to step 2
#   try.sh reload 01-clock     the same with what you wrote into the copy
set -eu
usage() { sed -n '3,5s/^#   //p' "$0" >&2; exit 2; }
[ $# -ge 2 ] || usage
cd "$(dirname "$0")/../.."
bin=$PWD/bin
from=$PWD/examples/live/$2
dir=$PWD/nimcache/try/$2
for tool in nimony nifexec; do
  [ -x "$bin/$tool" ] || { echo "bin/$tool is missing, see examples/live/README.md" >&2; exit 2; }
done
[ -f "$from/step1.nim" ] || { echo "$2 has no steps; one with only a session.txt is for bin/nifexec repl" >&2; exit 2; }

# The main module is the one whose directory has its name.
main() {
  for f in "$dir"/nimcache/n/*/*.asm.nif; do
    [ "$(basename "$(dirname "$f")").asm.nif" != "$(basename "$f")" ] || echo "$f"
  done
}

case $1 in
  run)
    rm -rf "$dir"
    mkdir -p "$dir"
    cp "$from/step1.nim" "$dir/prog.nim"
    cd "$dir"
    build="'$bin/nimony' n --opt:none --noLinking prog.nim"
    eval "$build"
    echo "the copy to edit: $dir/prog.nim"
    # the arguments are for 13-toolmaker, which reloads itself
    exec "$bin/nifexec" run --build:"$build" "$(main)" -- "$bin/nifexec" "$dir/prog.nim"
    ;;
  step|reload)
    [ -f "$dir/prog.nim" ] || { echo "start it first: try.sh run $2" >&2; exit 2; }
    if [ "$1" = step ]; then
      [ $# -eq 3 ] || usage
      cp "$from/step$3.nim" "$dir/prog.nim"
    fi
    exec "$bin/nifexec" reload "$(main)"
    ;;
  *) usage ;;
esac
