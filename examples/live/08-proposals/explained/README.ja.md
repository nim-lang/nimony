# 時間のかかる準備をやり直さずに、案をいくつも試せるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 08](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/08-proposals)

**試せる。準備した標本は大域変数にあり、差し替えはそれに触らない。替わるのは `guess` だけ。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `guess` を 3 回 (案は 4 つ、1 つはコンパイルできない) | `samples` と、「準備は 1 回」という記録 | モジュールの直下のコードはもう走らず、`prepare` は `samples` が空のときだけ呼ばれる |

## 順に見る

### 1. まだ案が無い

sin を近似する式を探す。誤差が出る。標本の準備は、何分もかかる読み込みの代わり。

### 2. 最初の案

最初の案。人でも、台本でも、モデルでもよい。

<!-- output: diff2 -->
```diff
<   x
>   x - x ^ 3 / 6.0
```

コンパイルできない。終了コードで分かる。

<!-- source: recorded.txt -->
```
  7.05 | error 158529, prepared 1 time
  7.15 $ nifexec reload nimcache/n/pro0hpm831/pro0hpm831.asm.nif
         the build failed, the program runs on unchanged
         proposals.nim(8, 9) Error: Type mismatch at [position]
         x ^ 3
         [left out here: 3 lines with the commands of the build]
         exit code 1
  7.56 | error 158529, prepared 1 time
  8.06 | error 158529, prepared 1 time
```

### 3. 書き方を変える

書き方を変える。

<!-- output: diff3 -->
```diff
<   x - x ^ 3 / 6.0
>   x - x * x * x / 6.0
```

誤差が 158529 から 8137 に減った。

<!-- source: recorded.txt -->
```
 14.10 | error 158529, prepared 1 time
 14.16   the changed source is saved
 14.53 $ nifexec reload nimcache/n/pro0hpm831/pro0hpm831.asm.nif
         applied in 357.9 ms (build 307.7 ms, link 49.1 ms, program stopped 1.1 ms)
         changed: guess.0.pro0hpm831
         exit code 0
 14.59 | error 8137, prepared 1 time
 15.10 | error 8137, prepared 1 time
```

### 4. 数を変える

数を変えてみると?

<!-- output: diff4 -->
```diff
<   x - x * x * x / 6.0
>   x - x * x * x / 5.0
```

悪くなった。前の案に戻って、続ける。

<!-- source: recorded.txt -->
```
 22.14 | error 8137, prepared 1 time
 22.34 $ nifexec reload nimcache/n/pro0hpm831/pro0hpm831.asm.nif
         applied in 284.0 ms (build 233.0 ms, link 49.7 ms, program stopped 1.3 ms)
         changed: guess.0.pro0hpm831
         exit code 0
 22.64 | error 41470, prepared 1 time
 23.15 | error 41470, prepared 1 time
```

### 5. 項を 1 つ増やす

項を 1 つ増やす。

<!-- output: diff5 -->
```diff
<   x - x * x * x / 5.0
>   let q = x * x
>   x * (1.0 - q / 6.0 * (1.0 - q / 20.0))
```

195 まで減った。準備は 1 回だけで済んでいる。

<!-- source: recorded.txt -->
```
 30.19 | error 41470, prepared 1 time
 30.35   the changed source is saved
 30.62 $ nifexec reload nimcache/n/pro0hpm831/pro0hpm831.asm.nif
         applied in 264.0 ms (build 216.1 ms, link 46.8 ms, program stopped 1.1 ms)
         changed: guess.0.pro0hpm831
         exit code 0
 30.70 | error 195, prepared 1 time
 31.20 | error 195, prepared 1 time
```

## なぜ続けられるか

良し悪しはプログラムが自分で測り、最大の誤差を 100 万分の 1 の単位で出す。だから人でも台本でもモデルでも、`guess` を書いて差し替え、終了コードと誤差を読み、良かったほうから続けられる。

## どこまでできるか

- `prepare` を直しても効かない。標本はもうあるので、呼ばれないから。
- この例の準備は一瞬で終わる。何分もかかる読み込みの代わりに置いてある。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. 3 つめの案は 2 つめより悪い。どうやって戻るか。
<details><summary>答え</summary>2 つめの案を書き直して差し替える。標本は残っている。</details>

2. 案がコンパイルできなかったことを、台本はどうやって知るか。
<details><summary>答え</summary>終了コード 1 で分かる。プログラムは、最後に動いた版のまま続く。</details>

3. `prepare` の標本の数を 2 倍にして差し替えた。何が変わるか。
<details><summary>答え</summary>何も変わらない。<code>prepare</code> は <code>samples</code> が空のときしか走らない。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 08-proposals
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 08-proposals 2
examples/live/try.sh step 08-proposals 3
examples/live/try.sh step 08-proposals 4
examples/live/try.sh step 08-proposals 5
```
