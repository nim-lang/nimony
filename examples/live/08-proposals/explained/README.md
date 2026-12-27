# Can you try several ideas without repeating a slow preparation?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 08](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/08-proposals)

**Yes. The prepared samples are in a global that a reload does not touch. Only `guess` is replaced.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `guess`, three times (four proposals, one does not compile) | `samples`, and that they were `prepared 1 time` | Module-level code does not run again, and `prepare` is only called while `samples` is empty |

## Step by step

### 1. No idea yet

Find a formula for the sine. The error is printed; preparing the samples stands for minutes of loading.

### 2. First proposal

A first proposal, from a person, a script or a model.

<!-- output: diff2 -->
```diff
<   x
>   x - x ^ 3 / 6.0
```

It does not compile. The exit code says so.

<!-- source: recorded.txt -->
```
  7.05 | error 158529, prepared 1 time
  7.15 $ nifexec reload nimcache/n/pro0hpm831/pro0hpm831.asm.nif
         the build failed, the program runs on unchanged
         proposals.nim(8, 9) Error: Type mismatch at [position]
         x ^ 3
         [left out here: 3 lines with the commands of the build]
         exit code 1
  7.56 | error 158529, prepared 1 time
  8.06 | error 158529, prepared 1 time
```

### 3. Written another way

Written another way.

<!-- output: diff3 -->
```diff
<   x - x ^ 3 / 6.0
>   x - x * x * x / 6.0
```

The error drops from 158529 to 8137.

<!-- source: recorded.txt -->
```
 14.10 | error 158529, prepared 1 time
 14.16   the changed source is saved
 14.53 $ nifexec reload nimcache/n/pro0hpm831/pro0hpm831.asm.nif
         applied in 357.9 ms (build 307.7 ms, link 49.1 ms, program stopped 1.1 ms)
         changed: guess.0.pro0hpm831
         exit code 0
 14.59 | error 8137, prepared 1 time
 15.10 | error 8137, prepared 1 time
```

### 4. Another number

Another number?

<!-- output: diff4 -->
```diff
<   x - x * x * x / 6.0
>   x - x * x * x / 5.0
```

Worse. Go back, and on from there.

<!-- source: recorded.txt -->
```
 22.14 | error 8137, prepared 1 time
 22.34 $ nifexec reload nimcache/n/pro0hpm831/pro0hpm831.asm.nif
         applied in 284.0 ms (build 233.0 ms, link 49.7 ms, program stopped 1.3 ms)
         changed: guess.0.pro0hpm831
         exit code 0
 22.64 | error 41470, prepared 1 time
 23.15 | error 41470, prepared 1 time
```

### 5. One more term

One more term.

<!-- output: diff5 -->
```diff
<   x - x * x * x / 5.0
>   let q = x * x
>   x * (1.0 - q / 6.0 * (1.0 - q / 20.0))
```

195. And the samples were prepared only once.

<!-- source: recorded.txt -->
```
 30.19 | error 41470, prepared 1 time
 30.35   the changed source is saved
 30.62 $ nifexec reload nimcache/n/pro0hpm831/pro0hpm831.asm.nif
         applied in 264.0 ms (build 216.1 ms, link 46.8 ms, program stopped 1.1 ms)
         changed: guess.0.pro0hpm831
         exit code 0
 30.70 | error 195, prepared 1 time
 31.20 | error 195, prepared 1 time
```

## Why it goes on

The program judges each proposal itself: it prints the largest error in millionths. So a person, a script or a model can write `guess`, reload, read the exit code and the error, and go on from the better one.

## Where it ends

- A change of `prepare` has no effect here: the samples are there already, so it is not called again.
- The preparation in this example takes no time. It stands for minutes of loading.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. The third proposal is worse than the second. How do you get back?
<details><summary>Answer</summary>Write the second one again and reload. The samples are still there.</details>

2. How does a script notice that a proposal does not compile?
<details><summary>Answer</summary>By exit code 1. The program goes on with the last version that worked.</details>

3. You double the number of samples in `prepare` and reload. What changes?
<details><summary>Answer</summary>Nothing yet. <code>prepare</code> runs only while <code>samples</code> is empty.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 08-proposals
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 08-proposals 2
examples/live/try.sh step 08-proposals 3
examples/live/try.sh step 08-proposals 4
examples/live/try.sh step 08-proposals 5
```
