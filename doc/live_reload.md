# Replacing the code of a running program

`nifexec` is an optional last step of the native backend. It runs a program and,
on request, brings the running program up to date with its changed source: the
globals and the heap stay as they are, the code is replaced.

    nimony n --opt:none prog.nim
    nifexec run --build:"nimony n --opt:none prog.nim" nimcache/n/MOD/MOD.asm.nif
    nifexec reload nimcache/n/MOD/MOD.asm.nif      # from another terminal

`reload` prints what happened and exits with 0 (applied), 3 (refused) or 1 (the
build failed). In the last two cases the program runs on, unchanged. Linux x86-64
only.

## How it works

The passes up to the `.asm.nif` files know nothing about this. `nifasm
--live-state` links an ordinary executable in which every proc starts with one
5-byte nop, and records where everything is. For a reload `nifasm --live-patch`
links the whole program again: at a new address, with the old globals in place.
`nifexec` stops the program with all its threads, copies the new code in and turns the nop at the start
of every old proc into a jump to the new version. Code pages are never writable
for the program itself.

## What a reload does not do

- A type that changed is refused, be it a variable's own or a named one: there may
  be values of it anywhere on the heap, and nothing can find and convert them.
  An alias is not a type: `type State = StateV1` may become `StateV2`, as long as
  no variable, field or pointer changes its type with it.
- An enum may get new values, but the ones it had must keep their ordinals.
- Module-level code does not run again. A new global starts at its constant initial
  value, or zeroed if it has none; `reload` says which.
- A call in progress finishes in the code it was started in. A loop that never
  returns therefore never changes; keep it small and have it call procs. `reload`
  names the changed procs that still execute an old version. The same goes for a
  proc that was inlined into such a loop, which `--opt:none` prevents.
- A call of a `.passive` proc that is suspended finishes in the version it was
  started in, with the frame of that version, so locals may come and go.
- There are 4 KB for new thread-local variables. An initial value other than zero
  is only seen by the main thread, as in any native program.
- A proc that changed its signature is only called by new code.
- Superseded code stays in memory, as closures and waiting calls may refer to it.
