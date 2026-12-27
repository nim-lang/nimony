# Can a type get new fields while values of it are in use?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 02](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/02-garden)

**Yes, if all values of the type are in global variables. Each of them gets a new place, and the fields are copied there by name.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `Plant` gets `color`, then `fruits`, and another order of its fields | The heights, and later the colors | Fields are matched by name, so their order may change. New fields are zeroed, unless the constant initial value of the variable sets them |

## Step by step

### 1. Two plants grow

Two plants grow. A Plant has one field: its height.

### 2. Add a color, before the height

Give the type a color, in front of the height.

<!-- output: diff2 -->
```diff
< type Plant = object
<   height: int
> type
>   Color = enum green, yellow, red
>   Plant = object
>     color: Color
>     height: int
...
>   if p.height mod 10 == 0 and p.color < red: p.color = succ(p.color)
...
<   $p.height
>   $p.color & " " & $p.height
```

The heights were carried over by name. The plants grow on.

<!-- source: recorded.txt -->
```
  9.19 | fern 28, rose 82
  9.84 | fern green 29, rose green 85
  9.84 $ nifexec reload nimcache/n/garry91ny1/garry91ny1.asm.nif
         applied in 814.7 ms (build 278.3 ms, link 111.1 ms, program stopped 425.2 ms)
         changed: day.0.garry91ny1
         changed: grow.0.garry91ny1
         changed: draw.0.garry91ny1
         note: proc `draw.0.garry91ny1` changed its signature: code that is already running keeps calling the old one
         note: global variable `fern.0.garry91ny1` has a new layout and keeps its value; new: `color.0`
         note: global variable `rose.0.garry91ny1` has a new layout and keeps its value; new: `color.0`
         exit code 0
 10.20 | fern yellow 30, rose green 88
 10.55 | fern yellow 31, rose green 91
```

### 3. Add fruits, change the order

Once more: fruits, and another order of the fields.

<!-- output: diff3 -->
```diff
<     color: Color
>     fruits: int
...
>     color: Color
...
<   if p.height mod 10 == 0 and p.color < red: p.color = succ(p.color)
>   if p.color == red: p.fruits += 1
...
<   $p.color & " " & $p.height
>   $p.color & " " & $p.height & " with " & $p.fruits & " fruits"
```

Height and color are kept, though `fruits` now stands where `color` was.

<!-- source: recorded.txt -->
```
 23.30 | fern red 67, rose red 199
 23.64 $ nifexec reload nimcache/n/garry91ny1/garry91ny1.asm.nif
         applied in 774.6 ms (build 385.1 ms, link 57.2 ms, program stopped 332.0 ms)
         changed: day.0.garry91ny1
         changed: grow.0.garry91ny1
         changed: draw.0.garry91ny1
         note: proc `draw.0.garry91ny1` changed its signature: code that is already running keeps calling the old one
         note: global variable `fern.0.garry91ny1` has a new layout and keeps its value; new: `fruits.0`
         note: global variable `rose.0.garry91ny1` has a new layout and keeps its value; new: `fruits.0`
         exit code 0
 23.66 | fern red 68 with 1 fruits, rose red 202 with 1 fruits
 24.01 | fern red 69 with 2 fruits, rose red 205 with 2 fruits
```

## Why it goes on

`nifexec` stops the program and looks for a moment when no address of the old place is in the registers, the stacks, the globals or the heap. Then it copies the fields and lets the program go on. Reading all that memory is why the program stands still longer than in 01.

## Where it ends

- Values behind a `ref` or in a `seq` cannot be found that way, so the same change is refused for them (05). 06 and 14 show two ways around it.
- If no such moment comes within two seconds, the reload is refused. The loop in `main` must not hold a `Plant` in a local variable.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. Which color does the fern have right after the first reload, and why?
<details><summary>Answer</summary>Green. New fields are zeroed, and <code>green</code> is the first value of the enum.</details>

2. In step 3 `fruits` stands first. Why is it not filled with the old color?
<details><summary>Answer</summary>The fields are matched by name, not by position.</details>

3. The plants are moved from two globals into a `seq`. Does the same edit still work?
<details><summary>Answer</summary>No. Values on the heap cannot be found this way, so it is refused.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 02-garden
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 02-garden 2
examples/live/try.sh step 02-garden 3
```
