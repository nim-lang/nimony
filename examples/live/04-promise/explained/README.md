# What happens to work that is waiting when its code is replaced?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 04](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/04-promise)

**It finishes in the version it began with. New orders begin in the new version, so no order mixes the two.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| The recipe in `order`: one more local and one more step | The orders that are waiting, each with its own list of steps done | A waiting call has its local variables in a frame made for the old code. The old code stays in memory for it |

## Step by step

### 1. Orders are baked in steps

Orders are baked in several steps and wait in between.

### 2. Change the recipe

Change the recipe while orders are still waiting.

<!-- output: diff2 -->
```diff
<   var done = "old recipe: bake"
>   var done = "new recipe: mix"
...
<   done.add ", cool"
>   let topping = ", glaze"
>   done.add ", bake"
...
>   done.add topping
>   pause()
```

Old orders finish the old way, new ones the new way. None is mixed.

<!-- source: recorded.txt -->
```
 10.86 | old recipe: bake, cool, pack
 11.02   the changed source is saved
 11.57 $ nifexec reload nimcache/n/prowzjoja1/prowzjoja1.asm.nif
         applied in 539.2 ms (build 399.9 ms, link 134.6 ms, program stopped 4.6 ms)
         changed: takeOrder.0.prowzjoja1
         changed: order
         changed: order.0.prowzjoja1
         note: passive proc `order` changed: calls that are suspended now finish in the old version
         exit code 0
 11.76 | old recipe: bake, cool, pack
 12.67 | old recipe: bake, cool, pack
 14.37 | new recipe: mix, bake, glaze, pack
```

## Why it goes on

A `.passive` proc that waits is not on a stack. Its local variables are in a frame of their own, and the next thread that is free goes on with it. The new version has another frame, with `topping` in it, so an old order could not go on there.

## Where it ends

- The old code is not freed.
- A type that a waiting call uses can only change under a new name.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. The reload was applied, and still `old recipe` is printed. Is something wrong?
<details><summary>Answer</summary>No. These orders were waiting when the recipe changed.</details>

2. Could an order print `old recipe: bake, glaze, pack`?
<details><summary>Answer</summary>No. An order is finished in one version from start to end.</details>

3. A server waits like this all the time. How can it still get new code?
<details><summary>Answer</summary>It calls an ordinary proc for the part that may change. Such a call reaches the newest version (09).</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 04-promise
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 04-promise 2
```
