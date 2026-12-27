# Can a program add to itself what it cannot do yet?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 13](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/13-toolmaker)

**Yes. `nifexec reload` is an ordinary command. The program edits its source, runs the command on itself and asks again.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `solve`: one more operator each time | `answers`, and the call of `ask` that is waiting | `learn` and `ask` finish in their old code, but the next call of `solve` reaches the new one |

## Step by step

### 1. It can only add

<!-- source: recorded.txt -->
```
  0.00 | 2 + 3 = 5 (answer 1)
```

### 2. It writes the line for *

This is how it writes the missing line and reloads itself:

<!-- source: ../step1.nim -->
```nim
    let source = readFile(paramStr(2))
    writeFile paramStr(2), source.replace(place, "  of '" & op & "': $(a " & op & " b)\n" & place)
    let (said, code) = execCmdEx(quoteShell(paramStr(1)) & " reload " &
                                 quoteShell(paramStr(0).changeFileExt("asm.nif")))
    echo said.splitLines[0]
    result = code == 0
```

<!-- source: recorded.txt -->
```
  2.50 | 6 * 7: I cannot do that yet
  5.51 | applied in 484.6 ms (build 357.3 ms, link 124.4 ms, program stopped 2.9 ms)
  7.02 | 6 * 7 = 42 (answer 2)
```

### 3. The same for minus

<!-- source: recorded.txt -->
```
  9.52 | 9 - 4: I cannot do that yet
 12.63 | applied in 584.9 ms (build 343.8 ms, link 238.7 ms, program stopped 2.4 ms)
 14.13 | 9 - 4 = 5 (answer 3)
```

### 4. Now it knows both

<!-- source: recorded.txt -->
```
 16.63 | 5 * 5 = 25 (answer 4)
 19.14 | answers: 5 42 5 25
```

## Why it goes on

While the program waits for the command it has started, its code is replaced. The line it writes is fixed in the program and stands for what a person or a model would write.

## Where it ends

- What is written here runs in the program at once. With lines from a model, check them first.
- If the reload fails, `learn` returns `false` and the answer stays empty.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. Which version of `ask` prints `6 * 7 = 42`?
<details><summary>Answer</summary>The one that began with the question. It is still in progress; only <code>solve</code> is called anew.</details>

2. Why does `5 * 5` need no reload?
<details><summary>Answer</summary>The line for <code>*</code> has been there since the second question.</details>

3. Where are the edits after the program has ended?
<details><summary>Answer</summary>In its source file. The answers in memory are gone.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 13-toolmaker
```

It reloads itself; there is nothing to type.
