# What happens to objects that exist when their type is declared again?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 06](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/06-surgery)

**In the REPL they get the new field, too, and still point to each other.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step in which a proc or a type was last declared. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `Part` gets the field `beats` | The names, and who points to whom | The REPL knows the type of every variable. It follows each `ref` and `seq` from there and copies every object once |

## Step by step

### 1. Two parts point to each other

<!-- source: ../session.txt -->
```
nim> type Part = ref object
...>   name: string
...>   next: nil Part
...>
nim> var heart = Part(name: "heart", next: nil)
nim> var lung = Part(name: "lung", next: heart)
nim> heart.next = lung
nim> var ill = @[lung]
```

### 2. Declare the type again

<!-- source: ../session.txt -->
```
nim> type Part = ref object
...>   name: string
...>   beats: int
...>   next: nil Part
...>
```

### 3. The new field is there

<!-- source: ../session.txt -->
```
nim> heart.beats = 60
nim> heart.beats + lung.beats
> 60
```

### 4. So is the cycle

<!-- source: ../session.txt -->
```
nim> lung.next == heart
> true
```

## Why it goes on

An object that two others point to must not be copied twice, or they would point to different copies. So the REPL remembers what it has copied already. That also ends the walk around a cycle.

## Where it ends

- This works in the REPL only. In a program under `nifexec run` the same change is refused (05).
- The REPL is built on the pull request but is not part of it. It is in the branch `live-examples`.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. Which value does `lung.beats` have after the type is declared again?
<details><summary>Answer</summary>0. New fields are zeroed; only <code>heart.beats</code> was set.</details>

2. `lung` would have been copied twice. What would `heart.next == lung` say?
<details><summary>Answer</summary><code>false</code>: they would be two objects with the same contents.</details>

3. Why can the REPL do what `nifexec reload` refuses?
<details><summary>Answer</summary>It knows its variables and their types, so it can find the objects they lead to and convert them. It refuses a type with inheritance, and a change for which a value cannot be converted. An object that no variable leads to, such as one held by a thread, keeps the old type.</details>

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
