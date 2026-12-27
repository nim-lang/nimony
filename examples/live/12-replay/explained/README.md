# When a rule changes, do the old decisions change with it?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 12](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/12-replay)

**No. Stored data does not know which code made it. So each case keeps the number of its rules, and the program asks the outdated ones again.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `rules` and `allowed`: exactly 100 is no longer allowed | The 40 cases, with their old answers | The value of a `const` is compiled into the code, so every proc that uses it is replaced |

## Step by step

### 1. 40 cases, decided by rules 1

40 cases were decided by rules 1. Each case remembers which rules decided it.

### 2. Below 100, as rules 2

Exactly 100 is no longer allowed. This is rules 2.

<!-- output: diff2 -->
```diff
< const rules = 1        # count this up with every change of allowed
> const rules = 2        # count this up with every change of allowed
...
<   age >= 18 and amount <= 100
>   age >= 18 and amount < 100
```

Ten at a time are asked again. One of them is decided differently now.

<!-- source: recorded.txt -->
```
  8.89 | 40 cases, rules 1
  8.95 $ nifexec reload nimcache/n/reprju7tb1/reprju7tb1.asm.nif
         applied in 418.9 ms (build 342.1 ms, link 75.7 ms, program stopped 1.1 ms)
         changed: step.0.reprju7tb1
         changed: allowed.0.reprju7tb1
         changed: decide.0.reprju7tb1
         changed: review.0.reprju7tb1
         exit code 0
  9.29 | rules 2: asked 10 again, 0 changed
  9.69 | rules 2: asked 10 again, 0 changed
 10.09 | age 30, amount 100: true -> false
```

<!-- source: recorded.txt -->
```
 10.50 | rules 2: asked 10 again, 0 changed
 10.90 | 40 cases, rules 2
```

## Why it goes on

`review` compares the number in each case with `rules` and asks up to ten outdated cases per round, so that no single round takes long. New cases are decided once none is outdated. Of the cases it prints only those that are decided differently now, and one line of totals per round.

## Where it ends

- Somebody has to raise `rules` with every change of `allowed`. If it is forgotten, the old answers stay and nothing says so.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. Which of the 40 cases changes, and why only that one?
<details><summary>Answer</summary>Age 30, amount 100. It is the only case with exactly 100.</details>

2. You change `allowed` and forget `rules`. What do you see?
<details><summary>Answer</summary><code>40 cases, rules 1</code>, as before. The old answers stay. New cases would follow the new rule, but this example stops at 40.</details>

3. How many rounds does it take to ask all 40 again?
<details><summary>Answer</summary>Four, ten cases in each.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 12-replay
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 12-replay 2
```
