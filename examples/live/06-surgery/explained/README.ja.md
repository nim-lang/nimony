# 型を宣言し直すと、前からあるオブジェクトはどうなるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 06](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/06-surgery)

**REPL では、それらにも新しい欄が付く。互いを指していることも変わらない。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は、手続きや型を最後に宣言した段。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `Part` に欄 `beats` が増える | 名前と、どれがどれを指しているか | REPL はどの変数の型も知っている。そこから `ref` と `seq` をたどり、オブジェクトを 1 回ずつ写す |

## 順に見る

### 1. 2 つの部品が互いを指す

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

### 2. 型を宣言し直す

<!-- source: ../session.txt -->
```
nim> type Part = ref object
...>   name: string
...>   beats: int
...>   next: nil Part
...>
```

### 3. 新しい欄がある

<!-- source: ../session.txt -->
```
nim> heart.beats = 60
nim> heart.beats + lung.beats
> 60
```

### 4. 輪も残っている

<!-- source: ../session.txt -->
```
nim> lung.next == heart
> true
```

## なぜ続けられるか

2 か所から指されたオブジェクトを 2 回写すと、指す先が別々の写しになってしまう。そこで REPL は、写したものを覚えておく。輪をたどるときも、それで止まる。

## どこまでできるか

- できるのは REPL の中だけ。`nifexec run` で動かしたプログラムでは、同じ変更は断られる (05)。
- REPL は PR の上に作ったもので、PR には入っていない。枝 `live-examples` にある。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. 型を宣言し直したあと、`lung.beats` の値は何か。
<details><summary>答え</summary>0。新しい欄は 0 で始まる。値を入れたのは <code>heart.beats</code> だけ。</details>

2. もし `lung` が 2 回写されていたら、`heart.next == lung` は何と答えるか。
<details><summary>答え</summary><code>false</code>。中身が同じだけの、別のオブジェクトになるから。</details>

3. `nifexec reload` が断ることを、REPL ができるのはなぜか。
<details><summary>答え</summary>どの変数も型が分かっているので、そこからたどれるオブジェクトを見つけて変換できる。継承のある型と、値を変換できない変更は断る。スレッドが持つものなど、変数からたどれないものは古い型のまま。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
bin/nifexec repl
```

あとは、上の `nim>` と `...>` の後ろを順に打つ。空の行でブロックが終わる。`^C` は Ctrl-C。REPL の画面では、印は `>>>` と `...` になる。
