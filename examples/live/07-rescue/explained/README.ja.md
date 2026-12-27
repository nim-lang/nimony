# 終わらない計算を、途中の結果を残したまま直せるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 07](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/07-rescue)

**直せる。Ctrl-C で終わるのは呼び出しだけで、プログラムは終わらない。変数は途中の値のまま残り、直した手続きがそこから続ける。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は、手続きや型を最後に宣言した段。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `search`。ループの条件が変わり、表示と回数の記録も無くなる | `left` と `right`。たどり着いた範囲 | 止めた呼び出しの変数でなく、REPL の変数だから |

## 順に見る

### 1. 探索が終わらない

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

### 2. Ctrl-C で止める

<!-- source: ../session.txt -->
```
^C
> interrupted
```

### 3. 見つけたものを確かめる

<!-- source: ../session.txt -->
```
nim> right - left < 0.001
> true
```

### 4. 直して続ける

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

## なぜ続けられるか

探索は範囲を半分にしていく。最後には `left` と `right` が隣どうしの数になり、間には何も無い。だから差は 0 にならない。新しい条件は、差が 100 万分の 1 より小さければよしとする。

## どこまでできるか

- 止めた呼び出しの、手元の変数にあったものは失われる。
- どこで止まるかは選べず、その瞬間に代入していた値は失われることがある。続ける前に、変数の中身を見ること。2 秒待っても安全に止められる場所が無ければ、もう一度の Ctrl-C でプログラムごと終わる。
- REPL は PR には入っていない。枝 `live-examples` にある。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. 最初の `search` が終わらないのはなぜか。
<details><summary>答え</summary>隣どうしの浮動小数点数の間には、ほかの数が無い。差は 0 より大きいままになる。</details>

2. `left` と `right` が `search` の手元の変数だったら、Ctrl-C のあとに何が残るか。
<details><summary>答え</summary>何も残らない。2 回目の探索は最初からになる。</details>

3. 直した探索に残っている仕事はどれくらいか。
<details><summary>答え</summary>ほとんど無い。範囲はもう 1000 分の 1 より小さく、おそらく隣どうしの数まで縮んでいる。</details>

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
