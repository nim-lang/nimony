# 再起動できないプログラムの中を、調べられるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 11](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/11-probe)

**調べられる。1 回の差し替えで調べるコードを入れ、次の差し替えで外す。その間も番号は数え続けている。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `handle` と、その間だけある大域変数 `slow` | `requests` と、調べたい状態 | 新しいコードは、新しい大域変数を持ってこられる。0 か、定数の初期値で始まる |

## 順に見る

### 1. 遅い要求がある

遅い要求があり、何日も動いているプログラムでだけ起きる、とする。

### 2. 調べるコードを入れる

調べるための表示を足す。

<!-- output: diff2 -->
```diff
> var slow: seq[int] = @[]
...
>   if result > 50 and slow.len < 3:
>     slow.add request mod 7
>     if slow.len == 3: echo "slow ones, modulo 7: ", slow[0], " ", slow[1], " ", slow[2]
```

遅い要求を集める。どれも、番号を 7 で割ると 3 余る。

<!-- source: recorded.txt -->
```
  9.39 | served 38
  9.45 $ nifexec reload nimcache/n/probc0a6t1/probc0a6t1.asm.nif
         applied in 432.6 ms (build 377.1 ms, link 54.0 ms, program stopped 1.5 ms)
         changed: `ini.0.probc0a6t1
         changed: handle.0.probc0a6t1
         note: new global variable `slow.0.probc0a6t1` starts zeroed: it has no constant initial value, and module-level code does not run again
         note: module-level code of `probc0a6t1` is not what this program ran when it started, and does not run again
         exit code 0
  9.64 | served 39
  9.89 | served 40
```

<!-- source: recorded.txt -->
```
 14.45 | served 58
 14.71 | slow ones, modulo 7: 3 3 3
```

### 3. 外す

表示を外す。

<!-- output: diff3 -->
```diff
< var slow: seq[int] = @[]
...
<   if result > 50 and slow.len < 3:
<     slow.add request mod 7
<     if slow.len == 3: echo "slow ones, modulo 7: ", slow[0], " ", slow[1], " ", slow[2]
```

番号は続いている。一度も再起動していない。

<!-- source: recorded.txt -->
```
 21.84 | served 87
 22.01 $ nifexec reload nimcache/n/probc0a6t1/probc0a6t1.asm.nif
         applied in 535.1 ms (build 469.6 ms, link 64.1 ms, program stopped 1.4 ms)
         changed: `ini.0.probc0a6t1
         changed: handle.0.probc0a6t1
         exit code 0
 22.10 | served 88
 22.35 | served 89
```

## なぜ続けられるか

調べるコードは、遅い要求 3 件の番号を 7 で割った余りを取っておき、1 度だけ表示する。どれも 3 なので、遅さは偶然ではない。問題の起きているプログラムそのものを、今の状態のまま測れる。

## どこまでできるか

- 入れたコードも普通のコードなので、まちがいがあれば、動いているプログラムのまちがいになる。
- `slow` は step 3 のあともメモリーに残る。同じコードをもう一度入れても、もう 3 件あるので何も出ない。そのときは変数の名前を変える。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. `slow` の宣言は `@[]` だが、モジュールの直下のコードはもう走らない。それでも動くのはなぜか。
<details><summary>答え</summary>新しい大域変数は 0 で始まり、0 の <code>seq</code> は空だから。<code>reload</code> の返事にもそう出る。</details>

2. `slow.len < 3` は、動いているプログラムにとって何の役に立つか。
<details><summary>答え</summary>3 件集めたら、あとは比べるだけになり、負担が残らない。</details>

3. 調べるコードを入れて再起動しても、同じことが分かったか。
<details><summary>答え</summary>分からないかもしれない。今の状態でしか起きない問題を調べるための例だから。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 11-probe
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 11-probe 2
examples/live/try.sh step 11-probe 3
```
