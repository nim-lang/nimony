# Can you look into a program that must not be restarted?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 11](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/11-probe)

**Yes. One reload puts a probe in, the next one takes it out. The program does not stop counting in between.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `handle`, and for a while the global `slow` | `requests`, and the state you want to look into | New code may bring new globals. They start zeroed, or at a constant initial value |

## Step by step

### 1. Some requests are slow

Suppose some requests are slow, but only in the program that has run for days.

### 2. Put a probe in

Put a probe into it.

<!-- output: diff2 -->
```diff
> var slow: seq[int] = @[]
...
>   if result > 50 and slow.len < 3:
>     slow.add request mod 7
>     if slow.len == 3: echo "slow ones, modulo 7: ", slow[0], " ", slow[1], " ", slow[2]
```

It collects the slow ones: every time the number is 3 modulo 7.

<!-- source: recorded.txt -->
```
  9.39 | served 38
  9.45 $ nifexec reload nimcache/n/probc0a6t1/probc0a6t1.asm.nif
         applied in 432.6 ms (build 377.1 ms, link 54.0 ms, program stopped 1.5 ms)
         changed: `ini.0.probc0a6t1
         changed: handle.0.probc0a6t1
         note: new global variable `slow.0.probc0a6t1` starts zeroed: it has no constant initial value, and module-level code does not run again
         note: module-level code of `probc0a6t1` is not what this program ran when it started, and does not run again
         exit code 0
  9.64 | served 39
  9.89 | served 40
```

<!-- source: recorded.txt -->
```
 14.45 | served 58
 14.71 | slow ones, modulo 7: 3 3 3
```

### 3. Take it out again

Take the probe out again.

<!-- output: diff3 -->
```diff
< var slow: seq[int] = @[]
...
<   if result > 50 and slow.len < 3:
<     slow.add request mod 7
<     if slow.len == 3: echo "slow ones, modulo 7: ", slow[0], " ", slow[1], " ", slow[2]
```

The count goes on. Nothing was restarted.

<!-- source: recorded.txt -->
```
 21.84 | served 87
 22.01 $ nifexec reload nimcache/n/probc0a6t1/probc0a6t1.asm.nif
         applied in 535.1 ms (build 469.6 ms, link 64.1 ms, program stopped 1.4 ms)
         changed: `ini.0.probc0a6t1
         changed: handle.0.probc0a6t1
         exit code 0
 22.10 | served 88
 22.35 | served 89
```

## Why it goes on

The probe keeps the numbers of three slow requests, modulo 7, and prints them once. All are 3, so the slow requests are not random. The program that shows the problem is the one that is measured, in the state it is in.

## Where it ends

- The probe is code like any other: a mistake in it is a mistake in the running program.
- `slow` stays in memory after step 3. The same probe put in again finds it full and prints nothing; give the global a new name then.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. `slow` is declared as `@[]`, but module-level code does not run again. Why does it work?
<details><summary>Answer</summary>A new global starts zeroed, and a zeroed <code>seq</code> is an empty one. <code>reload</code> says so in a note.</details>

2. What does `slow.len < 3` do for the running program?
<details><summary>Answer</summary>The probe collects three numbers and then costs only a comparison.</details>

3. Would a restart with the probe in it have found the same?
<details><summary>Answer</summary>Perhaps not. The point is a problem that shows only in the state this program has reached.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 11-probe
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 11-probe 2
examples/live/try.sh step 11-probe 3
```
