# 差し替えに失敗したら、動いているプログラムはどうなるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 05](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/05-refused)

**何も起きない。書き込む前に確かめ、結果は終了コードで分かる。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| 3 つの編集のうち、最後の `earn` だけ | 財布の中のコイン全部。失敗した 2 回の間も減らない | 0 は適用、1 はビルドの失敗、3 は断ったもの。ここでの理由は、古い形のコインが残っているかもしれず、新しいコードがそれを読めないこと |

## 順に見る

### 1. 財布にコインがたまる

財布にコインがたまっていく。コインはヒープにある。

### 2. 書きまちがい

まず、書きまちがい。

<!-- output: diff2 -->
```diff
<   result = purse.len
>   result = purse.length
...
<     echo "one: ", earn()
>     echo "two: ", earn()
```

コンパイルできない。プログラムは動き続ける。

<!-- source: recorded.txt -->
```
  6.55 | one: 14
  6.64 $ nifexec reload nimcache/n/ref8smyu/ref8smyu.asm.nif
         the build failed, the program runs on unchanged
         refused.nim(11, 17) Error: undeclared field: 'length' for type seq[ref Coin.Obj not nil]
         [left out here: 2 lines with the commands of the build]
         exit code 1
  7.05 | one: 15
  7.55 | one: 16
```

### 3. ヒープのコインに欄を足す

次に、ヒープにあるコインの型に欄を足す。

<!-- output: diff3 -->
```diff
>   shiny: bool
...
<   result = purse.length
>   result = purse.len
...
<     echo "two: ", earn()
>     echo "one: ", earn()
```

理由を言って断られる。何も壊れず、何も失わない。

<!-- source: recorded.txt -->
```
 14.60 | one: 30
 14.65   the changed source is saved
 15.05 $ nifexec reload nimcache/n/ref8smyu/ref8smyu.asm.nif
         refused: type `Coin.Obj.0.ref8smyu` changed: field `shiny.0` is new. There can be values of it on the heap, as the program has a `ref` to it
         exit code 3
 15.10 | one: 31
 15.61 | one: 32
```

### 4. できる変更

できる変更なら。

<!-- output: diff4 -->
```diff
<   shiny: bool
...
<   result = purse.len
>   result = 0
>   for c in purse: result += c.value
```

替わる。財布の中身も残っている。

<!-- source: recorded.txt -->
```
 24.67 | one: 50
 24.92 $ nifexec reload nimcache/n/ref8smyu/ref8smyu.asm.nif
         applied in 356.9 ms (build 304.2 ms, link 51.1 ms, program stopped 1.6 ms)
         changed: earn.0.ref8smyu
         exit code 0
 25.17 | one: 255
 25.68 | one: 260
```

## なぜ続けられるか

まず新しい版をコンパイルする。書きまちがいはここで見つかる。次に、新旧の版の型を比べる。`Coin` は `ref object` なので、古い形のコインがヒープのどこにあってもおかしくない。それだけで断る理由になる。

## どこまでできるか

- 断る理由は「ありうる」こと。今そういう値が本当にあるかまでは調べない。
- 型を変える道はある。別の名前の型を足して移す (14) か、REPL を使う (06)。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. 台本が差し替えを行い、終了コード 3 が返った。何かを元に戻す必要はあるか。
<details><summary>答え</summary>無い。プログラムは前のまま。編集が残っているのは、ソースと、そこから作ったファイルだけ。</details>

2. 02 では型に欄を足せた。ここではなぜ足せないのか。
<details><summary>答え</summary>02 の値はすべて大域変数にあった。ここでは <code>ref</code> の先にあり、どこにあるかの一覧が無い。</details>

3. 最後の編集のあと、数が 5 倍ほどになる。コインが変わったのか。
<details><summary>答え</summary>変わっていない。<code>earn</code> が枚数でなく金額を足すようになり、1 枚は 5 だから。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 05-refused
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 05-refused 2
examples/live/try.sh step 05-refused 3
examples/live/try.sh step 05-refused 4
```
