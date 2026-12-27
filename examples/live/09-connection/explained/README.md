# Does a client notice when the server is replaced?

> Written for: someone who can read Nim and has seen the video, or only its title, but has not read the code of the live reload (assumed, not asked). Left out: how a reload works inside, which is in `doc/live_reload.md` of the pull request. Time: 3 minutes.

[日本語](README.ja.md) · [Video 09](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [Source](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/09-connection)

**It gets new answers, over the same connection. It does not have to connect or log in again.**

## On one page

![The steps from top to bottom, beside two lanes that never break: the code in use and the data](figures/story.en.svg)

The left lane is the code: the number is the step whose code new calls reach. The right lane is the data. Both belong to one process, which runs from top to bottom.

| What changes | What stays | Why it can stay |
|---|---|---|
| `answer` | The connection, and `name`: who has logged in | `serve` is waiting and stays old, but it calls `answer`, and a call reaches the newest version |

## Step by step

### 1. Ada is logged in and asks

A client has logged in as Ada and asks again and again, over one connection.

### 2. Change the answer

Change what the server answers.

<!-- output: diff2 -->
```diff
<   result = "hello " & name
>   result = "hello " & name & ", welcome to version 2"
```

The same connection, and the server still knows Ada. Nobody logged in again.

<!-- source: recorded.txt -->
```
  9.58 | hello Ada
  9.81 $ nifexec reload nimcache/n/conm5rge41/conm5rge41.asm.nif
         applied in 780.3 ms (build 467.7 ms, link 304.7 ms, program stopped 8.0 ms)
         changed: answer.0.conm5rge41
         exit code 0
 10.09 | hello Ada, welcome to version 2
 10.59 | hello Ada, welcome to version 2
```

## Why it goes on

04 showed that a waiting call keeps its version. The way out is to keep the waiting part small and to call an ordinary proc for the rest. The socket belongs to the process, and the process is still the same one.

## Where it ends

- `serve` itself keeps its old version as long as this connection lasts.
- `answer` must keep its signature. With another one, the old `serve` goes on calling the old `answer`.
- Client and server are one process here, to keep the example short. 16 has two.
- The outputs are from the recording of the video (macOS arm64). Its pauses are longer than in the published source, so that one can follow. The time at `$` is when the answer came, not when the command was given. Times and counts differ from run to run.

Numbers such as 05 or 16 are other examples: [01 to 14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live), [15 to 22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263).

## Check yourself

1. Why does the server still know Ada?
<details><summary>Answer</summary>Her name is in a global, and a reload does not touch it.</details>

2. You change the loop in `serve` instead. When does this connection notice?
<details><summary>Answer</summary>Never. It is waiting in the old version and finishes there. Only a <code>serve</code> that is started after the reload runs the new one, and this example starts just one.</details>

3. `answer` gets a second parameter. What does the old `serve` call?
<details><summary>Answer</summary>The old <code>answer</code>, since the signature is another one.</details>

## Run it

Linux x86-64 or macOS arm64, with Nim, a C compiler, git and curl:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 09-connection
```

In a second terminal, in the same directory:

```
examples/live/try.sh step 09-connection 2
```
