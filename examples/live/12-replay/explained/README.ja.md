# 規則を変えると、前に下した判定も変わるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 12](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/12-replay)

**変わらない。保存したデータは、どのコードが作ったかを知らない。そこで 1 件ごとに規則の番号を持たせ、古いものを聞き直す。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `rules` と `allowed`。ちょうど 100 は認めなくなる | 40 件と、その前の答え | `const` の値はコードに埋め込まれる。使っている手続きは、すべて差し替わる |

## 順に見る

### 1. 40 件を規則 1 で判定した

40 件を規則 1 で判定した。どの規則で決めたかも、1 件ごとに残してある。

### 2. 規則 2: 100 未満だけ

ちょうど 100 は、もう認めない。これが規則 2。

<!-- output: diff2 -->
```diff
< const rules = 1        # count this up with every change of allowed
> const rules = 2        # count this up with every change of allowed
...
<   age >= 18 and amount <= 100
>   age >= 18 and amount < 100
```

10 件ずつ聞き直す。答えが変わったのは 1 件。

<!-- source: recorded.txt -->
```
  8.89 | 40 cases, rules 1
  8.95 $ nifexec reload nimcache/n/reprju7tb1/reprju7tb1.asm.nif
         applied in 418.9 ms (build 342.1 ms, link 75.7 ms, program stopped 1.1 ms)
         changed: step.0.reprju7tb1
         changed: allowed.0.reprju7tb1
         changed: decide.0.reprju7tb1
         changed: review.0.reprju7tb1
         exit code 0
  9.29 | rules 2: asked 10 again, 0 changed
  9.69 | rules 2: asked 10 again, 0 changed
 10.09 | age 30, amount 100: true -> false
```

<!-- source: recorded.txt -->
```
 10.50 | rules 2: asked 10 again, 0 changed
 10.90 | 40 cases, rules 2
```

## なぜ続けられるか

`review` は、1 件ごとの番号を `rules` と比べ、古いものを 1 周に 10 件まで聞き直す。だから 1 周が長くならない。新しい分の判定は、古いものが無くなってから始まる。1 件ずつ表示するのは答えが変わったものだけで、ほかに 1 周ごとの件数を 1 行出す。

## どこまでできるか

- `allowed` を変えるたびに、人が `rules` を増やす必要がある。忘れると前の答えが残り、それを知らせるものは何も無い。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. 40 件のうち、変わったのはどれか。なぜ 1 件だけなのか。
<details><summary>答え</summary>30 歳、100 の 1 件。ちょうど 100 なのは、これだけだから。</details>

2. `allowed` だけを変えて `rules` を忘れた。何が見えるか。
<details><summary>答え</summary>前と同じ <code>40 cases, rules 1</code>。前の答えは残ったまま。新しい分があれば新しい規則に従うが、この例は 40 件で止まる。</details>

3. 40 件を聞き直すのに、何周かかるか。
<details><summary>答え</summary>4 周。1 周に 10 件ずつ。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 12-replay
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 12-replay 2
```
