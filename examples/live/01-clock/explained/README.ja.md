# まわりのコードを替えると、数えていた値はどうなるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 01](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/01-clock)

**そのまま続く。プロセスもメモリーも同じで、変わるのは `show` のすることだけ。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `show` と、新しい手続き `hands` | `ticks` と、プロセス | 古い `show` の先頭が、新しい `show` への jump になる。`ticks` には何も書かない |

## 順に見る

### 1. 数えている

止まらない時計。起動してから数え続けている。

### 2. 表示を時計にする

表示のしかたを書き換えて、保存して、差し替える。

<!-- output: diff2 -->
```diff
> proc hands(): string =
>   $(ticks div 60) & ":" & $(ticks mod 60)
...
<   echo "tick ", ticks
>   echo "clock ", hands()
```

同じプロセスのまま、数も続いている。替わったのはコードだけ。

<!-- source: recorded.txt -->
```
  8.57 | tick 18
  8.87 $ nifexec reload nimcache/n/clo8qd7k91/clo8qd7k91.asm.nif
         applied in 348.0 ms (build 298.5 ms, link 48.0 ms, program stopped 1.5 ms)
         changed: show.0.clo8qd7k91
         exit code 0
  9.07 | clock 0:19
  9.58 | clock 0:20
```

## なぜ続けられるか

どの手続きも nop で始まる。差し替えは、新しいプログラムのコード全体を古いものの横に写し、古い手続きの nop を新しい版への jump に変える。ループの先頭にも nop があるので、`main` も次の周から新しいコードで続く。呼ぶ側を書き換える必要は無い。

## どこまでできるか

- 既にある大域変数は値を保ち、モジュールの直下のコードはもう一度は走らない。`ticks` の初期値を書き換えても、動いているプログラムには届かない。
- 実行中の呼び出しは、古いコードのまま最後まで進む。ただし、新しい版に移れるループの中なら、次の周から移る (03)。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. `var ticks = 0` を `var ticks = 100` に変えて差し替える。数は 100 に飛ぶか。
<details><summary>答え</summary>飛ばない。既にある大域変数は値を保つので、今の数から続く。今から起動すれば別の値になることは、<code>reload</code> が知らせる。</details>

2. 新しい `show` に届くように、`main` も直す必要はあるか。
<details><summary>答え</summary>無い。古い <code>show</code> を呼んでも、先頭の jump で新しい <code>show</code> に着く。</details>

3. 返事には合計の時間と、括弧の中に内訳が 3 つ出ている。プログラムが止まっていたのは、内訳のどれか。
<details><summary>答え</summary>最後の <code>program stopped</code> だけ。コンパイルとリンクの間も、プログラムは動き続けている。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 01-clock
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 01-clock 2
```
