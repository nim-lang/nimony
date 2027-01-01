# Replacing the code of a running program

`nifexec` is an optional last step of the native backend. It runs a program and,
on request, brings the running program up to date with its changed source: the
globals and the heap stay as they are, the code is replaced.

    nimony n --opt:none --noLinking prog.nim
    nifexec run --build:"nimony n --opt:none --noLinking prog.nim" nimcache/n/MOD/MOD.asm.nif
    nifexec reload nimcache/n/MOD/MOD.asm.nif      # from another terminal

`reload` prints what happened and exits with 0 (applied), 3 (refused) or 1 (the
build failed). In the last two cases the program runs on, unchanged. It works on
Linux x86-64, Windows x86-64 and macOS arm64.

The machine that runs the program needs neither the source nor a compiler, only `nifexec`
and `nifasm`. Build elsewhere, for the same system, and copy the `.asm.nif`, `.c.nif` and
`.s.nif` files of `nimcache`. There, start the program without `--build`. For a new version
copy its files over the old ones, and then call `nifexec reload`.

## A REPL

    nifexec repl

reads a declaration, a statement or an expression, runs it and reads the next one. The value of
an expression is printed. Each input is compiled natively, like any other code, and brought into
the running program by a reload; the input so far is one ordinary module, which `:source` shows.
A line that ends with `:` or `=` or leaves a bracket open starts a block, which an empty line ends.

- A routine with the same name and parameters replaces the one before, for its callers, too.
- `var` and `let` become globals. One that is declared again is a new variable, which may
  have another type, and its value may use the old one: `let x = x + 1`.
- A type that is declared again is a new type, and the variables get what their values
  become in it: fields are copied by name, through `ref`, `seq`, `Table`, `array` and
  tuples, and what was shared or a cycle stays so. A field that is new is zeroed, one
  that is gone is dropped, an `int` may become a `float`. Anything else is refused, so is a
  type with inheritance, and one a routine no longer compiles with. Values that no variable
  leads to, as those of a thread, keep the old type. The old values are not freed.
- An enum may get new values at its end.
- Ctrl-C ends what the program does; the variables are as it left them. A call into the
  library, as `echo` or `sleep`, is completed first. What is being assigned at that moment
  can be lost. If there is no safe place to stop within two seconds, as in a generic proc
  that never returns, another Ctrl-C ends the program.
- When the program ends, by `quit` or a failed check, the next input starts it again.
  The declarations are still there, and the variables get the values they were declared with.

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

On Windows it writes to the memory of the program, which ends together with `nifexec`.

## Types that change

A type keeps its layout as long as the program runs. If the fields of an object are others,
have other types or are in another order, the reload is refused and says what is different.
The same goes for a global or a thread-local variable that gets another type, and for a type
that is out of use, as the program can still have values of it. To go on, give the new version
of the type another name, and convert the values in the code that is reloaded:

    type Purse = object      # new, beside the old `Account`
      cents: int
    var purses: seq[Purse] = @[]

    proc step() =            # called in every round
      for a in accounts: purses.add Purse(cents: a.euros * 100)
      accounts.setLen 0

The next reload can remove `Account` and `accounts`.

## What a reload does not do

- Outside of the REPL a type cannot change, see above.
  An alias is not a type: `type State = StateV1` may become `StateV2`, as long as
  no variable and no pointer changes its type with it.
- An enum may get new values, but the ones it had must keep their ordinals.
- A class keeps its methods and the classes it inherits from, as an object points to
  the method table its class had when it was made. A method may get another body, and
  there may be new classes; a new method, or an override where there was none, is refused.
- Module-level code does not run again. A new global starts at its constant initial
  value, or zeroed if it has none; `reload` says which. It also says when the source has
  another constant initial value for a global, or other module-level code, than what the
  program ran when it started. For a value
  that module-level code assigns to a global, the procs that compute it count, too.
- A range type may get other bounds. The values the program already has are not checked
  against them; `reload` says so.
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
- A call in progress finishes in the code it was started in, unless it is in a loop: the
  next round of that can be in the new version, with the local variables as they are. This
  takes the same code before the loop and a frame of the same size, which has some room
  for new variables in the loop. `reload` names the procs where this is so as `soon in
  effect`, and the changed procs that go on with an old version as `NOT in effect yet`.
  So keep what comes before a loop that never returns small. `--noLinking` makes a proc with a
  loop save all registers at its start, or a change in the loop that needs one more would
  change the code before it. Files that an earlier build without it left in `nimcache` are not made
  again, so do the first build with `-f` then. A loop that does
  nothing but call a proc for each round gets every change of that proc.
  To keep an old version on purpose, leave it in the source and give the new one another name.
  Both can be changed from then on. A proc that was inlined
  changes together with the code it was inlined into; `--opt:none` prevents inlining.
- A call of a `.passive` proc that is suspended finishes in the version it was
  started in, with the frame of that version, so locals may come and go. That
  includes one that is queued in the thread pool or waits for the I/O ring.
  A loop in such a call stays in the old version, too. It gets the changes if it calls another
  `.passive` proc for each round.
- There are 4 KB for new thread-local variables. On Linux an initial value other
  than zero is only seen by the main thread, as in any native program; on macOS a
  new one always starts zeroed, and `reload` says so if that matters.
- A proc that changed its signature is only called by new code.
- Procs with the same name in a module, and those without a name, are only numbered. The
  new version of one is found by what is in it, or by its signature. If one of them
  changes while another with the same signature comes or goes this is not enough, and the
  reload is refused; do it in two steps. When one is replaced by another they count as
  one that changed.
- Variables with the same name in a module, such as the `{.global.}` ones of two procs, are
  numbered, too. A reload that would give one the value of another is refused: put a new
  one behind the others, or give it a name of its own.
- Superseded code stays in memory, as closures and waiting calls may refer to it.
