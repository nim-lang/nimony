# What happens to the counter when the code around it is replaced?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 01](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/01-clock)

**It goes on. The process and its memory stay the same; only what `show` does is new.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `show`, and a new proc `hands` | `ticks` and the process | The old `show` now begins with a jump to the new one. Nothing is written to `ticks` |

## Step by step

### 1. It counts

A clock that never stops. It has counted since it started.

### 2. Show it as a clock

Change how it is shown, save, reload.

<!-- output: diff2 -->
```diff
> proc hands(): string =
>   $(ticks div 60) & ":" & $(ticks mod 60)
...
<   echo "tick ", ticks
>   echo "clock ", hands()
```

Same process, same count. Only the code is new.

<!-- source: recorded.txt -->
```
  8.57 | tick 18
  8.87 $ nifexec reload nimcache/n/clo8qd7k91/clo8qd7k91.asm.nif
         applied in 348.0 ms (build 298.5 ms, link 48.0 ms, program stopped 1.5 ms)
         changed: show.0.clo8qd7k91
         exit code 0
  9.07 | clock 0:19
  9.58 | clock 0:20
```

## Why it goes on

Every proc begins with a nop. A reload copies the code of the whole new program into the process, beside the old one, and turns the nops of the old procs into jumps to the new versions. A loop has such a nop, too, so `main` goes on in the new code with its next round. Nobody has to call anything differently.

## Where it ends

- A global that exists keeps its value, and module-level code does not run again. A new initial value for `ticks` would not reach the running program.
- A call that is in progress finishes in its old code, unless it is in a loop that can go on in the new version (03).
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. You change `var ticks = 0` to `var ticks = 100` and reload. Does the count jump to 100?
<details><summary>Answer</summary>No. A global that exists keeps its value, so the count goes on from where it was. <code>reload</code> says that a program started now would get another value.</details>

2. Does `main` have to be edited so that it reaches the new `show`?
<details><summary>Answer</summary>No. A call of the old <code>show</code> lands in the new one through the jump.</details>

3. The answer names a total and, in brackets, three parts of it. During which part does the program stand still?
<details><summary>Answer</summary>Only during the last, <code>program stopped</code>. It is compiled and linked while the program runs on.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 01-clock
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 01-clock 2
```
