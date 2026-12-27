# 使っている最中の型に、欄を足せるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 02](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/02-garden)

**足せる。ただし、その型の値がすべて大域変数にあるときだけ。変数ごとに新しい場所を取り、欄を名前で写す。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `Plant` に `color`、次に `fruits` が増え、欄の順番も変わる | 高さと、途中で足した色 | 欄を名前で対応させるので、順番が変わってもよい。新しい欄は 0 で始まる。変数の定数の初期値に書いてあれば、その値になる |

## 順に見る

### 1. 2 本の草が育つ

2 本の草が育つ。Plant の欄は高さだけ。

### 2. 高さの前に色を足す

型に「色」を足す。場所は高さの前。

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

高さは名前で引き継がれた。草はそのまま育つ。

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

### 3. 実を足し、順番も変える

もう一度。「実」を足し、欄の順番も変える。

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

`color` のあった場所に `fruits` が入っても、高さと色は残っている。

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

## なぜ続けられるか

`nifexec` はプログラムを止め、古い場所の番地がレジスタ・スタック・大域変数・ヒープのどこにも無い瞬間を探す。見つかれば欄を写し、続きを走らせる。メモリーを読んで回るので、止まる時間は 01 より長い。

## どこまでできるか

- `ref` の先や `seq` の中の値は、この方法では見つけられない。その場合は断られる (05)。抜け道は 06 と 14 にある。
- 2 秒待ってもその瞬間が来なければ断られる。`main` のループの中で、`Plant` を手元の変数に持ち続けてはいけない。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. 最初の差し替えの直後、fern は何色か。それはなぜか。
<details><summary>答え</summary>green。新しい欄は 0 で始まり、<code>green</code> は列挙型の最初の値だから。</details>

2. step 3 では `fruits` が先頭にある。古い色の値がそこに入らないのはなぜか。
<details><summary>答え</summary>欄は位置でなく名前で対応させるから。</details>

3. 草を大域変数でなく `seq` に入れていたら、同じ変更は通るか。
<details><summary>答え</summary>通らない。ヒープの値はこの方法では見つけられないので、断られる。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 02-garden
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 02-garden 2
examples/live/try.sh step 02-garden 3
```
