# ヒープにある値の型を、どうしても変えたいときは

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 14](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/14-moving)

**移す。古い型の横に新しい型を足し、一度だけ変換し、次の差し替えで古い型を外す。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| ユーロの `Account` が、セントの `Purse` になる | 2 つの口座と、その値打ち | 別の名前の新しい型は、いつでも足せる。変換は手続きなので、コンパイラが確かめる |

## 順に見る

### 1. 単位はユーロ

seq の中の口座。単位はユーロ。これをセントにしたい。

### 2. 欄を変えてみる

欄を変えてみる。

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

断られる。値が seq の先、ヒープにあるため。大域変数に直接あっても、`euros` が消えるので断られる。

<!-- source: recorded.txt -->
```
  8.05 | Bob 7 euros
  8.39 $ nifexec reload nimcache/n/movg2pf3/movg2pf3.asm.nif
         refused: type `Account.0.movg2pf3` changed: field `cents.0` is new, field `euros.0` is gone. There can be values of it on the heap, as global variable `accounts.0.movg2pf3` points to it
         exit code 3
  8.56 | Ada 12 euros
  8.56 | Bob 7 euros
```

### 3. 新しい型を足して移す

そこで新しい型を足し、一度だけ全部を移す。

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

2 つの口座が移った。1200 セントと 700 セント。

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

### 4. 古い型を外す

古い入れ物は空になった。消す。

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

終わり。データは残っている。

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

## なぜ続けられるか

1 ユーロが 100 セントだと知っているのは、プログラムだけ。道具には推測できないので、`move` に書く。`move` は `accounts` を空にし、`step` は中身があるときだけ呼ぶので、走るのは 1 回だけ。

## どこまでできるか

- 大域変数が 2 つ要り、`move` を呼ぶのもプログラム自身になる。15 では `Slot` が 1 つで、いつ変換するかはライブラリが見分ける。ただし、状態を初めから `Slot` に入れておく必要があり、そのライブラリは PR には入っていない。
- REPL (06) なら、名前の同じ欄は `move` を書かなくても引き継がれる。ここでは名前が変わる。`open` と `show` が `euros` を使っている間は、REPL も新しい型を断る。それらが無ければ `cents` は 0 から始まり、金額は消える。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. step 2 がいちばん簡単に見える。もし適用されていたら、何が起きるか。
<details><summary>答え</summary><code>cents</code> は <code>euros</code> と同じ位置にあるので、12 ユーロを 12 セントと読む。だから断られる。</details>

2. `step` は何度も走る。口座が一度しか移らないのはなぜか。
<details><summary>答え</summary><code>move</code> が <code>accounts</code> を空にし、空でないときだけ呼ばれるから。</details>

3. step 1 の次に、いきなり step 4 を入れたら。
<details><summary>答え</summary>適用はされるが、何も移らない。<code>purses</code> が空なので、<code>step</code> が新しい口座を開く。この例では金額がたまたま同じなので、表示では気づけない。前の口座はメモリーに残るが、使うコードが無くなる。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 14-moving
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 14-moving 2
examples/live/try.sh step 14-moving 3
examples/live/try.sh step 14-moving 4
```
