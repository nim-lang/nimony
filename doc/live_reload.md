# Replacing the code of a running program

`nifexec` is an optional last step of the native backend. It runs a program and,
on request, brings the running program up to date with its changed source: the
globals and the heap stay as they are, the code is replaced.

    nimony n --opt:none --noLinking prog.nim
    nifexec run --build:"nimony n --opt:none --noLinking prog.nim" nimcache/n/MOD/MOD.asm.nif
    nifexec reload nimcache/n/MOD/MOD.asm.nif      # from another terminal

`reload` prints what happened and exits with 0 (applied), 3 (refused) or 1 (the
build failed). In the last two cases the program runs on, unchanged. It works on
Linux x86-64 and macOS arm64.

The machine that runs the program needs neither the source nor a compiler, only `nifexec`
and `nifasm`. Build elsewhere, for the same system, and copy the `.asm.nif`, `.c.nif` and
`.s.nif` files of `nimcache`. There, start the program without `--build`. For a new version
copy its files over the old ones, and then call `nifexec reload`.

## In production

Hot code reloading is used in production, Erlang is the best known example. `nifexec` was made for
development first and does not have all it takes for that yet. Before others depend on a program
that runs under it, know what is missing and provide for it yourself:

- **Nothing checks who asks for a reload, or what the new code is.** The request is a file in
  `nimcache`, and an empty one is enough. Then `nifexec run` runs the `--build` command and puts the
  code it finds there into the program. Whoever can write to that directory can run code in the
  program, with its rights and its secrets. Let nobody else write there.
- **Nothing records what ran.** After a reload the code in memory is not that of the executable that was
  started, and `nifexec` keeps no log of its reloads. Where someone has to say later which code
  ran, as for payments, keys, access control, audit logs or measurements, keep such a record, or
  restart the program for a new version.
- **Not all that can go wrong is noticed.** An address that the program hides, a value outside the new
  bounds of a range and a `nil` in a local variable are not refused, see below.
- **There is no limit to how long the program is stopped.** The two seconds below are how long `nifexec`
  looks for a moment to change a type. A single stop takes longer the more memory is in use.
- **The program depends on `nifexec`.** If `nifexec` fails while it writes to the program, or is
  terminated, the program ends with it. On Linux it is also the one tracer a process can have, so
  no debugger can be attached.
- **Addresses are easier to guess.** On macOS address randomization is off for the program. On Linux
  it is on for the stack and for what is mapped later, but the code and the globals of a native
  program are at fixed addresses, with `nifexec` or without, and so is what a reload adds.
- **There is no way back but another reload**, with the old source, and the room for new versions is
  used up at some time. Then the program has to be restarted, so plan for that.

## How it works

The passes up to the `.asm.nif` files know nothing about this. `nifasm
--live-state` links an ordinary executable in which every proc starts with one
nop, and records where everything is. For a reload `nifasm --live-patch`
links the whole program again: at a new address, with the old globals in place.
`nifexec` stops the program with all its threads, copies the new code in and turns the nop at the start
of every old proc into a jump to the new version. Code pages are never writable
for the program itself.

On Linux `nifexec` traces the program and writes through `/proc/PID/mem`. On macOS
it holds the program's task port, which the program sends it while it starts, so
neither root nor a debugger entitlement is involved. There `nifexec` ends the program
when it is terminated itself, but cannot do so when it is killed with `SIGKILL`. It
also turns address randomization off for the program.

## Types with new fields

A global keeps its value when its object type, or the type of an object inside of it,
gets new fields or another order of fields. It gets a new place that starts with the
initial value the source gives it; then the fields it had are copied there by name.
A new field is therefore zeroed, unless the initial value is a constant; `reload` says so. That
the type has a default value for the field makes no difference. If zero is no
value of its type (see below) and there is no constant, it is refused. A field that is gone or has another type is refused, and
so is another type for the elements of an array.
An array may get more elements, for example when its index is an enum with a new value. They
are zeroed, as the values of an array are not a constant for this. An array that gets shorter,
or an index that starts somewhere else, is refused. So is a new value below 0 for the elements of a `set`.
The fields in the branches of a `case` share their place, and the record does not say which of
them are in use. A new layout is refused if they would not all move by the same distance, or if
a new field came to lie over an old one. A new field in front of the `case` is fine.

This is only possible while nobody looks at the old place. `nifasm` records for every
proc after which instruction it no longer mentions which globals and types.
`nifexec` stops the program and looks for addresses of the old place in the
registers, the stacks, the globals and the heap, and for procs that are being
executed and go on to use it. If there are any it lets the program run on and tries
again, for up to two seconds; then the reload is refused and says what was in the
way. A `main` that keeps such a value in a local across its loop is always in the way.

A program can also say where it is ready, such as a game at the end of a frame:

    import std/livereload

    proc main() =
      while true:
        frame()
        maybeHotCodeReload()

If there is a new version the call returns after the reload, else it does nothing. `nifexec`
waits up to two seconds for the call; if it does not come the reload is done as if the program had none,
and `reload` says so. With
`nifexec reload --at-call` it is refused then instead, and so it is for a program that does not
import `std/livereload`: the new version takes over at a call or not at all. What is described above still applies: the caller must not keep
such a value across the call, and other threads are stopped wherever they are, unless they
wait in a call of their own.

To do something only when there is a new version, such as closing what the new code is to
open again, ask first:

    if hotCodeReloadPending():
      close()
      maybeHotCodeReload()
      open()

`hotCodeReloadPending` is true while a new version waits for the program, and `open` is then
the new one. Both can run although the reload is refused after the call, and neither runs if
the program does not ask within the two seconds: the program has to stay right either way.

Every word is taken for an address, so a number that looks like one can cause a
refusal without need. So can what a call that is over left on the stack, with one
exception: `nifasm` also records how large the frame of every proc is, and return addresses count
only where the calls in progress keep theirs. In a thread that is stopped in a system library they
all count, as the frames of that are not known. The search does not know about addresses the program hides, as
in the low bits of a word, at an address that is not a multiple of 8, beyond the first 16 bytes of an x86-64 vector register, or in a file.
The program is stopped while its memory is read, which takes longer the more it uses.

## Values that are not zero

After a reload every variable and every field still has a value of its type, or the new code
would trust the type and crash. What is new starts zeroed, as no code runs that could give it a
value. This is refused if zero is no value of the type:

- a `ref`, `ptr`, `cstring` or proc type that is not `nil`;
- a range without 0, such as `range[1..5]`;
- an enum without a value that has the ordinal 0;
- an object, tuple or array that has one of these in it. A `seq` is fine, it is empty.

These are the types nimony wants an initial value for when a global has none. `reload` names the
field or the variable. Make it a `nil ref`, or give a new global, or the global that has the new
field, a constant initial value: that one is there. A default value of the field does not count, and neither do the values
of an array.
An element of a tuple that is a `nil` closure is refused, too: after the lowering it cannot be told
from one that is not `nil`.

A pointer that may be nil cannot become one that is not, wherever it is in a type, as it can be nil
already: `nil Leaf` cannot become `Leaf`. The other way is possible, and `reload` says so, as code
that is already running does not check for it. The bounds of a range are not compared like this,
see below. Neither are local variables of a proc that is being executed, nor what a proc takes and
returns: if a loop goes on in the new version with a local that is nil, or older code passes nil,
the new code gets it.

## What a reload does not do

- A type may only change while all its values are in globals, see above. If a `ref`,
  a `seq` or a pointer can lead to one, a changed type is refused: there may be
  values of it anywhere on the heap, and nothing can find and convert them.
  An alias is not a type: `type State = StateV1` may become `StateV2`, as long as
  no pointer changes its type with it.
- An enum may get new values, but the ones it had must keep their ordinals. If the enum gets
  larger by that, as with a 257th value, or a set or an array of it does, then this is another
  type for what has it, and refused. Something can get another enum for its type only if that has
  all the ordinals of the one before. A number cannot become an enum.
- A class keeps its methods and the classes it inherits from, as an object points to
  the method table its class had when it was made. A method may get another body, and
  there may be new classes. A class may start to override a method it inherits, or stop to;
  objects that are there call the new one, too. A new method is refused, and so is one that
  takes or returns something else.
- Module-level code does not run again. A new global starts at its constant initial
  value, or zeroed if it has none and zero is a value of its type; `reload` says which. It also says when the source has
  another constant initial value for a global, or other module-level code, than what the
  program ran when it started. For a value
  that module-level code assigns to a global, the procs that compute it count, too.
- A range type may get other bounds, and an integer may become a range. The values the program
  already has are not checked against them; `reload` says so. It also says when a `distinct`
  type became another one with the same base type: a length in metres does not turn into feet.
- A proc from a `dynlib` that
  the program did not use before is bound when it is called for the first time. So is
  one whose library or whose name in it is another one now; the old library stays
  loaded, with the state it has. Neither is done for a `.varargs` proc: a new one must
  not be called, and one that is bound stays bound to what it was. A library that cannot
  be loaded, or has no such proc, is refused: `nifexec` tries it in a process of its own
  first, which runs the library's initialization code there once. A library whose file
  was replaced under the same name is not loaded again; `reload` says so. Put the version in the name.
  On Linux all this takes a program that is built with `-d:useLibc`; the default one is
  static and cannot load a library.
- A call in progress finishes in the code it was started in, unless it is in a loop or comes
  to one: the next round of that, also the first one, can be in the new version, with the
  local variables as they are. This
  takes the same code before the loop and a frame of the same size, which has some room
  for new variables in the loop. `reload` names the procs that are in such a loop as `soon in
  effect`, and the other changed procs that go on with an old version as `NOT in effect yet`;
  it says so when one of these can still come to such a loop.
  So keep what comes before a loop that never returns small. `--noLinking` makes a proc with a
  loop save all registers at its start, or a change in the loop that needs one more would
  change the code before it. Files that an earlier build without it left in `nimcache` are not made
  again, so do the first build with `-f` then. A proc that was inlined
  changes together with the code it was inlined into; `--opt:none` prevents inlining.
- What a call in progress calls from its old code is the new version, if that has the same
  signature. The compiler has checked the old caller with the old callee and the new one with
  the new one, but nobody checks these two together. If the old caller relies on more than the
  signature it can go wrong: a loop up to `limit(x)` without a bounds check reads past the end
  when the new `limit` returns more, and a view can dangle when the new callee frees what it
  points into. `reload` has a note for each proc that code which is `NOT in effect yet` can still
  call directly and gets in a new version. There is none for what is called by way of another
  proc or of a proc value, nor for the rest of the round of a loop that is `soon in effect`. To
  have no such call in progress, call `maybeHotCodeReload` where none of the procs that change
  together is being executed, in no thread, and use `--at-call`. Or give the new callee another name.
- A call of a `.passive` proc that is suspended finishes in the version it was
  started in, with the frame of that version, so locals may come and go. That
  includes one that is queued in the thread pool or waits for the I/O ring. A type
  that such a call uses cannot change as long as its address is found in memory, and
  that can be long after it has finished, as memory that is out of use is searched,
  too. Give the changed type a new name instead: then the old calls keep the old type.
- There are 4 KB for new thread-local variables. They start zeroed.
- A proc that changed its signature is only called by new code.
- Procs with the same name in a module, and those without a name, are only numbered. The
  new version of one is found by what is in it, or by its signature. If several with the
  same signature change at once, they are paired in the order of the source, so do not
  move them in the same reload. If one of them changes while another with the same signature comes or goes this is not enough, and the
  reload is refused; do it in two steps. When one is replaced by another they count as
  one that changed. If a new one has the same content as one that is there, nobody can tell
  which of them an address the program already has belongs to: it stays with one of them, also when
  only the other one changes. `reload` says so when the copy comes. It cannot see that a
  proc was copied and the original changed in the same reload: the copy counts as the original then.
- Variables with the same name in a module, such as the `{.global.}` ones of two procs, are
  numbered, too. A reload that would give one the value of another is refused: put a new
  one behind the others, or give it a name of its own. The latter is the only way if one
  proc has several of them, in blocks.
- Superseded code stays in memory, as closures and waiting calls may refer to it. Every
  reload takes room for all the code of the program: there is 1 GB for this on Linux and
  640 MB on macOS, and 256 MB for globals that are new or moved. When it is used up the
  reload is refused, and the program must be restarted.
