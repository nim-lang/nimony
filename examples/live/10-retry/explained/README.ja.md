# コードが扱えなかった仕事は、失われるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 10](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/10-retry)

**データとして残しておけば失われない。次の周に、直した `count` に渡される。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `count` が「a dozen」を覚える | 待っている仕事と、ここまでの合計 | 仕事は大域変数 `waiting` にある。終わってしまった呼び出しの中ではない |

## 順に見る

### 1. 4 件のうち 1 件が待つ

仕事は 4 件。「a dozen eggs」は数えられず、待っている。

### 2. 「a dozen」を教える

「a dozen」の意味を教える。

<!-- output: diff2 -->
```diff
>   if job.startsWith("a dozen "): return 12
```

待っていた仕事が、新しいコードで済んだ。ほかの 3 件を数え直してはいない。

<!-- source: recorded.txt -->
```
 10.08 | total 12, waiting 1
 10.08 $ nifexec reload nimcache/n/retmpr8ra1/retmpr8ra1.asm.nif
         applied in 558.2 ms (build 426.4 ms, link 130.7 ms, program stopped 1.1 ms)
         changed: count.0.retmpr8ra1
         exit code 0
 10.58 | total 24, waiting 0
 11.09 | total 24, waiting 0
```

## なぜ続けられるか

`work` は、`count` が読めなかった仕事を `waiting` に戻し、次の周にまた試す。だから差し替えのあとに何かを始め直す必要はない。次の周が、新しい `count` を呼ぶだけ。

## どこまでできるか

- 差し替えが仕事をやり直すことはない。もう一度試したいものは、プログラムが残しておく。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. 新しい合計が 36 でなく 24 なのはなぜか。
<details><summary>答え</summary>ほかの 3 件はもう <code>waiting</code> に無く、数え直されない。12 + 12 で 24 になる。</details>

2. 失敗した仕事を `work` が捨てていたら、差し替えで何が変わるか。
<details><summary>答え</summary>その仕事については何も変わらない。残していないものは、新しいコードでも取り戻せない。</details>

3. 待っている仕事のために、新しい `count` を呼ぶのは誰か。
<details><summary>答え</summary>いつもどおりの <code>main</code> の次の周。<code>work</code> を通して呼ぶ。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 10-retry
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 10-retry 2
```
