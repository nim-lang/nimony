# Can a call that never ends be repaired without losing what it has found?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 07](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/07-rescue)

**Yes. Ctrl-C ends the call, not the program. The variables stay as the call left them, and the repaired proc goes on from there.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step in which a proc or a type was last declared. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `search`: the condition of its loop; it also no longer prints or counts its steps | `left` and `right`: the interval that was reached | They are variables of the REPL, not of the call that was stopped |

## Step by step

### 1. The search does not end

<!-- source: ../session.txt -->
```
nim> import std/syncio
nim> var left = 0.0
nim> var right = 1000.0
nim> var steps = 0
nim> proc search() =
...>   echo "searching for the square root of 2000"
...>   flushFile stdout
...>   while right - left > 0.0:
...>     let mid = (left + right) / 2.0
...>     if mid * mid < 2000.0: left = mid
...>     else: right = mid
...>     steps += 1
...>
nim> search()
> searching
```

### 2. Stop it with Ctrl-C

<!-- source: ../session.txt -->
```
^C
> interrupted
```

### 3. Look at what it has found

<!-- source: ../session.txt -->
```
nim> right - left < 0.001
> true
```

### 4. Repair it and go on

<!-- source: ../session.txt -->
```
nim> proc search() =
...>   while right - left > 0.000001:
...>     let mid = (left + right) / 2.0
...>     if mid * mid < 2000.0: left = mid
...>     else: right = mid
...>
nim> search()
nim> int(left * 1000.0)
> 44721
```

## Why it goes on

The search halves an interval. In the end `left` and `right` are two neighbouring numbers with nothing between them, so their difference never becomes 0. The new condition is content with less than a millionth.

## Where it ends

- What the stopped call had in local variables of its own is gone.
- You cannot choose where the call stops, and a value that is being assigned at that moment can be lost. So look at the variables before you go on. If no safe place to stop is found within two seconds, another Ctrl-C ends the program.
- The REPL is not part of the pull request. It is in the branch `live-examples`.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. Why does the first `search` never end?
<details><summary>Answer</summary>Between two neighbouring floating-point numbers there is no other. The difference stays above 0.</details>

2. `left` and `right` are local variables of `search` instead. What is left after Ctrl-C?
<details><summary>Answer</summary>Nothing. The second search would start from the beginning.</details>

3. How much is left to do for the repaired search?
<details><summary>Answer</summary>Next to nothing. The interval is already smaller than a thousandth, and probably down to two neighbours.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
bin/nifexec repl
```

Then type what stands after `nim>` and `...>` above. An empty line ends a block, `^C` is Ctrl-C. The REPL itself shows `>>>` and `...` there.
