# How does a loop that never returns get new code?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 03](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/03-voices)

**With its next round. The loop has a jump of its own and goes on in the new version, with the local variables it has.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `main`, then `singAlto`, then `singBass`, one at a time | Both threads, and the globals they write to | The jump is at the start of the loop, not only at the start of the proc, which nobody calls again |

## Step by step

### 1. One thread sings

A thread sings alto, in a loop that never returns.

### 2. Add a second voice

Add a second voice.

<!-- output: diff2 -->
```diff
> proc singBass(p: pointer) {.nimcall.} =
>   while true:
>     atomicStore(bass, 1)
>     sleep 1
...
>     join 2, singBass
```

A new thread joins. The old one goes on.

<!-- source: recorded.txt -->
```
  8.07 | alto sings verse 1, bass verse 0
  8.39 $ nifexec reload nimcache/n/voi6xh7ss1/voi6xh7ss1.asm.nif
         applied in 360.1 ms (build 313.5 ms, link 45.0 ms, program stopped 1.5 ms)
         changed: main.0.voi6xh7ss1
         soon in effect: `main.0.voi6xh7ss1` goes on in its new version with the next round of its loop
         exit code 0
  8.48 | alto sings verse 1, bass verse 0
  8.88 | alto sings verse 1, bass verse 1
```

### 3. Change only the alto

Change only the alto, in the middle of its loop.

<!-- output: diff3 -->
```diff
<     atomicStore(alto, 1)
>     atomicStore(alto, 2)
```

The next round of the loop runs the new version.

<!-- source: recorded.txt -->
```
 15.35 | alto sings verse 1, bass verse 1
 15.39   the changed source is saved
 15.70 $ nifexec reload nimcache/n/voi6xh7ss1/voi6xh7ss1.asm.nif
         applied in 296.5 ms (build 240.0 ms, link 54.7 ms, program stopped 1.7 ms)
         changed: singAlto.0.voi6xh7ss1
         soon in effect: `singAlto.0.voi6xh7ss1` goes on in its new version with the next round of its loop
         exit code 0
 15.75 | alto sings verse 2, bass verse 1
 16.15 | alto sings verse 2, bass verse 1
```

### 4. Change only the bass

Now only the bass.

<!-- output: diff4 -->
```diff
<     atomicStore(bass, 1)
>     atomicStore(bass, 2)
```

Each voice changes on its own.

<!-- source: recorded.txt -->
```
 23.03 | alto sings verse 2, bass verse 1
 23.05 $ nifexec reload nimcache/n/voi6xh7ss1/voi6xh7ss1.asm.nif
         applied in 325.1 ms (build 265.5 ms, link 58.3 ms, program stopped 1.4 ms)
         changed: singBass.0.voi6xh7ss1
         soon in effect: `singBass.0.voi6xh7ss1` goes on in its new version with the next round of its loop
         exit code 0
 23.43 | alto sings verse 2, bass verse 2
 23.84 | alto sings verse 2, bass verse 2
```

## Why it goes on

`reload` tells which loops can change over: `soon in effect`. In step 2 it is the loop of `main`, which then starts the second thread. After that the loops of the two threads change over, each on its own.

## Where it ends

- The loop can change over only if the code before it is the same and the frame of the proc has the same size. Otherwise the answer is `NOT in effect yet`, and the loop goes on in its old code.
- `step5.nim` in the directory above goes one step further than the video.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. `main` calls `join 1, singAlto` in every round. Why does the reload not start a second alto?
<details><summary>Answer</summary><code>join</code> starts a thread only while <code>singers</code> is too small, and <code>singers</code> is a global that keeps its value.</details>

2. Step 3 changes `singAlto`. What does the thread of the bass notice?
<details><summary>Answer</summary>Nothing but the short stop. Its code is the same in the new version.</details>

3. You add code before the loop of `singAlto`. What does the running thread do?
<details><summary>Answer</summary>It goes on in its old loop, and <code>reload</code> says <code>NOT in effect yet</code>.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 03-voices
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 03-voices 2
examples/live/try.sh step 03-voices 3
examples/live/try.sh step 03-voices 4
```
