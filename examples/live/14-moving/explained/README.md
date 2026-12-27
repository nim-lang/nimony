# What if the type of values on the heap has to change?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 14](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/14-moving)

**Move them. Add a new type next to the old one, convert once, and remove the old type with the next reload.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `Account` in euros becomes `Purse` in cents | Both accounts and their value | A new type under a new name is always possible. The conversion is a proc that the compiler checks |

## Step by step

### 1. Accounts in euros

Accounts in a seq, counted in euros. We want cents.

### 2. Change the field

Change the field.

<!-- output: diff2 -->
```diff
<   euros: int
>   cents: int
...
<   accounts.add Account(name: name, euros: amount)
>   accounts.add Account(name: name, cents: amount * 100)
...
<   for a in accounts: echo a.name, " ", a.euros, " euros"
>   for a in accounts: echo a.name, " ", a.cents, " cents"
```

Refused: the values are behind a seq, on the heap. Even directly in a global this change would be refused, as the field `euros` is gone.

<!-- source: recorded.txt -->
```
  8.05 | Bob 7 euros
  8.39 $ nifexec reload nimcache/n/movg2pf3/movg2pf3.asm.nif
         refused: type `Account.0.movg2pf3` changed: field `cents.0` is new, field `euros.0` is gone. There can be values of it on the heap, as global variable `accounts.0.movg2pf3` points to it
         exit code 3
  8.56 | Ada 12 euros
  8.56 | Bob 7 euros
```

### 3. New type, and move

So add a new type and a step that moves everything over once.

<!-- output: diff3 -->
```diff
<   cents: int
>   euros: int
...
> type Purse = object
>   name: string
>   cents: int
> var purses: seq[Purse] = @[]
> proc move() =
>   for a in accounts: purses.add Purse(name: a.name, cents: a.euros * 100)
>   echo "moved ", accounts.len
>   accounts.setLen 0
...
<   accounts.add Account(name: name, cents: amount * 100)
>   purses.add Purse(name: name, cents: amount * 100)
...
<   for a in accounts: echo a.name, " ", a.cents, " cents"
>   for p in purses: echo p.name, " ", p.cents, " cents"
...
<   if accounts.len == 0:
>   if accounts.len > 0: move()
>   if purses.len == 0:
```

Both accounts were moved: 1200 and 700 cents.

<!-- source: recorded.txt -->
```
 20.65 | Bob 7 euros
 20.85 $ nifexec reload nimcache/n/movg2pf3/movg2pf3.asm.nif
         applied in 940.6 ms (build 720.3 ms, link 218.7 ms, program stopped 1.6 ms)
         changed: `ini.0.movg2pf3
         changed: open.0.movg2pf3
         changed: step.0.movg2pf3
         changed: show.0.movg2pf3
         note: new global variable `purses.0.movg2pf3` starts zeroed: it has no constant initial value, and module-level code does not run again
         note: module-level code of `movg2pf3` is not what this program ran when it started, and does not run again
         exit code 0
 21.16 | moved 2
 21.16 | Ada 1200 cents
```

### 4. Remove the old type

The old home is empty. Take it away.

<!-- output: diff4 -->
```diff
< type Account = object
<   name: string
<   euros: int
< var accounts: seq[Account] = @[]
...
< proc move() =
<   for a in accounts: purses.add Purse(name: a.name, cents: a.euros * 100)
<   echo "moved ", accounts.len
<   accounts.setLen 0
...
<   if accounts.len > 0: move()
```

Done, and the data is still there.

<!-- source: recorded.txt -->
```
 31.73 | Bob 700 cents
 31.92 $ nifexec reload nimcache/n/movg2pf3/movg2pf3.asm.nif
         applied in 549.4 ms (build 490.5 ms, link 57.7 ms, program stopped 1.2 ms)
         changed: step.0.movg2pf3
         changed: `ini.0.movg2pf3
         note: module-level code of `movg2pf3` is not what this program ran when it started, and does not run again
         exit code 0
 32.23 | Ada 1200 cents
 32.23 | Bob 700 cents
```

## Why it goes on

Only the program knows that a euro has 100 cents. So the conversion is not something a tool could guess: `move` says it. It empties `accounts`, and `step` calls it only while there is something in it, so it runs once.

## Where it ends

- This takes two globals, and the program has to call `move` itself. In 15 there is one `Slot` and the library sees when to convert, but the state has to be in it from the start, and the library is not part of the pull request.
- The REPL (06) carries over fields that keep their name, without a `move`. Here the name changes: as long as `open` and `show` use `euros`, the REPL refuses the new type. Without them `cents` would start at 0 and the amount would be gone.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. Step 2 looks like the simplest way. What would go wrong if it were applied?
<details><summary>Answer</summary><code>cents</code> is where <code>euros</code> was, so the code would read 12 euros as 12 cents. So it is refused.</details>

2. `step` runs again and again. Why are the accounts moved only once?
<details><summary>Answer</summary><code>move</code> empties <code>accounts</code>, and it is called only while that is not empty.</details>

3. Could step 4 be loaded right after step 1?
<details><summary>Answer</summary>It would be applied, but nothing would be moved: <code>purses</code> is empty, so <code>step</code> opens new accounts. Here they happen to show the same amounts, so you would not notice. The old accounts stay in memory, but no code uses them any more.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 14-moving
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 14-moving 2
examples/live/try.sh step 14-moving 3
examples/live/try.sh step 14-moving 4
```
