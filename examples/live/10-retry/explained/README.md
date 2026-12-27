# Is a job lost when the code cannot handle it?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 10](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/10-retry)

**Not if the program keeps it as data. The next round hands it to the repaired `count`.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `count` learns what a dozen is | The job that waits, and the total so far | The job is in the global `waiting`, not in a call that is over |

## Step by step

### 1. One of four jobs waits

Four jobs. "a dozen eggs" cannot be counted, so it waits.

### 2. Teach it the dozen

Teach the program what a dozen is.

<!-- output: diff2 -->
```diff
>   if job.startsWith("a dozen "): return 12
```

The waiting job is done by the new code. The other three are not counted twice.

<!-- source: recorded.txt -->
```
 10.08 | total 12, waiting 1
 10.08 $ nifexec reload nimcache/n/retmpr8ra1/retmpr8ra1.asm.nif
         applied in 558.2 ms (build 426.4 ms, link 130.7 ms, program stopped 1.1 ms)
         changed: count.0.retmpr8ra1
         exit code 0
 10.58 | total 24, waiting 0
 11.09 | total 24, waiting 0
```

## Why it goes on

`work` puts every job that `count` cannot read back into `waiting`, and tries them all again in the next round. So nothing has to be started again after the reload: the next round simply calls the new `count`.

## Where it ends

- A reload never repeats work by itself. The program has to keep what it wants to try again.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. Why is the new total 24 and not 36?
<details><summary>Answer</summary>The other three jobs have left <code>waiting</code> and are not counted again. 12 + 12 = 24.</details>

2. `work` drops a job that fails instead of keeping it. What does the reload change?
<details><summary>Answer</summary>Nothing for that job. New code cannot bring back what was not kept.</details>

3. Who calls the new `count` for the waiting job?
<details><summary>Answer</summary>The ordinary next round of <code>main</code>, through <code>work</code>.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 10-retry
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 10-retry 2
```
