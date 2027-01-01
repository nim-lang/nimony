# Changing a program while it runs

These programs do not end. You change their source, and the running program goes on with the new
code and the values it has. There is also a REPL that works in the same way. How it is done and
what it cannot do is in [doc/live_reload.md](../../doc/live_reload.md).

It runs on Linux x86-64 and macOS arm64.

## Start

Until this is merged it is in a branch. You need Nim, a C compiler, git and curl.

    git clone -b live-examples https://github.com/jasagiri/nimony
    cd nimony
    nim c -r src/hastur/hastur build all
    bin/hastur build nifexec

Then try the first example. The program prints a line 50 times a second.

    examples/live/try.sh run 01-clock

In a second terminal, in the same directory:

    examples/live/try.sh step 01-clock 2

The first terminal changes from `tick 812` to `clock 13:33`: the count went on. Now write something of
your own into `nimcache/try/01-clock/prog.nim`, and

    examples/live/try.sh reload 01-clock

The REPL needs no file:

    bin/nifexec repl

It takes declarations, statements and expressions; `:quit` or Ctrl-D ends it.

## The examples

First what happens in a reload:

| | |
|---|---|
| `01-clock` | the count goes on, only what is shown changes |
| `02-garden` | a type gets new fields, which is refused: the program runs on as it was |
| `03-voices` | two versions side by side, each changed on its own |
| `04-promise` | an order that has begun is finished by its old recipe |
| `05-refused` | two reloads that fail, and the program runs on |
| `06-surgery` | REPL: a new field in objects that point to each other |
| `07-rescue` | REPL: stop an endless search, repair it, go on from there |

Then what it is good for:

| | |
|---|---|
| `08-proposals` | try one idea after the other without the long preparation |
| `09-connection` | a server changes while its client stays connected |
| `10-retry` | a job that failed waits for the bug to be fixed |
| `11-probe` | measure inside a program that must not restart |
| `12-replay` | ask again what the old rules decided |
| `13-toolmaker` | a program that adds what it cannot do yet, and reloads itself |
| `14-moving` | move data to a new type when a reload alone cannot |

In each directory `explained/` has one page about the example, with a figure and what the program printed
in the video, in [English](01-clock/explained/README.md) and [Japanese](01-clock/explained/README.ja.md).
`explained/dist/` has the same as HTML files that need nothing else.

In each directory `session.txt` says what to expect. `step2 1` is a reload that ends with exit
code 1, a line with `>` is how a line of the program starts, a line without it is part of what the
reload answers. For the two REPL examples, type what follows `nim>` and `...>`; `^C` is Ctrl-C.
`bin/hastur live` checks all of them.

## When something goes wrong

- `NOT in effect yet`: a loop goes on with its old code. The answer names it. The document above says
  when that is so.
- `refused`: the program was left as it was, and the answer says why.
- Everything else is worth a report, best with the two versions of the source.
