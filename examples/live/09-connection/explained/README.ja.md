# サーバーを替えると、つながっているクライアントは気づくか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 09](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/09-connection)

**返ってくる答えは新しくなるが、接続は同じまま。つなぎ直しもログインし直しもいらない。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `answer` | 接続と、ログインした人の名前 `name` | `serve` は待っているので古いまま。ただし `answer` を呼ぶので、その呼び出しは最新の版に届く |

## 順に見る

### 1. Ada がログインして尋ねる

クライアントが Ada としてログインし、1 本の接続で何度も尋ねている。

### 2. 答えを変える

サーバーの答えを変える。

<!-- output: diff2 -->
```diff
<   result = "hello " & name
>   result = "hello " & name & ", welcome to version 2"
```

接続は同じまま、Ada も覚えている。ログインし直していない。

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

## なぜ続けられるか

04 で見たとおり、待っている呼び出しは版が変わらない。そこで、待つ部分は小さくし、残りは普通の手続きを呼ぶ。ソケットはプロセスのもので、プロセスは同じままなので、閉じない。

## どこまでできるか

- `serve` 自体は、この接続が続く限り古い版のまま。
- `answer` の引数と戻り値の型は変えないこと。変えても差し替えは通るが、古い `serve` は古い `answer` を呼び続ける。
- 例を短くするため、ここではクライアントとサーバーが 1 つのプロセスにある。16 では 2 つに分かれる。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. サーバーが Ada を覚えているのはなぜか。
<details><summary>答え</summary>名前は大域変数にあり、差し替えはそれに触らないから。</details>

2. 代わりに `serve` のループを変えたら、この接続にはいつ効くか。
<details><summary>答え</summary>効かない。古い版で待っていて、そのまま終わる。新しい版で走るのは差し替えのあとに始めた <code>serve</code> だけで、この例では 1 つしか始めない。</details>

3. `answer` に引数を 1 つ足したら、古い `serve` は何を呼ぶか。
<details><summary>答え</summary>古い <code>answer</code>。引数の型の並びが違うので、別の手続きとして扱われる。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 09-connection
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 09-connection 2
```
