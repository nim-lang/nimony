# 待っている仕事のコードを替えると、その仕事はどうなるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 04](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/04-promise)

**始めた版のまま終わる。新しい注文は新しい版で始まるので、1 つの注文に 2 つの版は混ざらない。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `order` の手順。手元の変数と段が 1 つずつ増える | 待っている注文と、それぞれの済んだ段 | 待っている呼び出しの変数は、古いコード用の枠に入っている。そのために古いコードもメモリーに残る |

## 順に見る

### 1. 注文を何段かで焼く

注文は何段かで焼かれ、段の間は待っている。

### 2. 手順を変える

待っている注文があるうちに、手順を変える。

<!-- output: diff2 -->
```diff
<   var done = "old recipe: bake"
>   var done = "new recipe: mix"
...
<   done.add ", cool"
>   let topping = ", glaze"
>   done.add ", bake"
...
>   done.add topping
>   pause()
```

前の注文は前の手順で、新しい注文は新しい手順で終わる。混ざらない。

<!-- source: recorded.txt -->
```
 10.86 | old recipe: bake, cool, pack
 11.02   the changed source is saved
 11.57 $ nifexec reload nimcache/n/prowzjoja1/prowzjoja1.asm.nif
         applied in 539.2 ms (build 399.9 ms, link 134.6 ms, program stopped 4.6 ms)
         changed: takeOrder.0.prowzjoja1
         changed: order
         changed: order.0.prowzjoja1
         note: passive proc `order` changed: calls that are suspended now finish in the old version
         exit code 0
 11.76 | old recipe: bake, cool, pack
 12.67 | old recipe: bake, cool, pack
 14.37 | new recipe: mix, bake, glaze, pack
```

## なぜ続けられるか

待っている `.passive` の手続きは、スタックには無い。手元の変数は専用の枠に入っていて、手の空いたスレッドが続きを進める。新しい版の枠には `topping` があり、形が違うので、古い注文は新しい版では続けられない。

## どこまでできるか

- 古いコードの場所は解放されない。
- 待っている呼び出しが使う型は、別の名前を付けないと変えられない。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. 差し替えは済んだのに、まだ `old recipe` が出る。何かおかしいか。
<details><summary>答え</summary>おかしくない。手順が変わったとき、すでに待っていた注文の分である。</details>

2. `old recipe: bake, glaze, pack` という注文が出ることはあるか。
<details><summary>答え</summary>無い。1 つの注文は、始めから終わりまで 1 つの版で進む。</details>

3. サーバーはいつもこうして待っている。それでも新しいコードに届かせるには。
<details><summary>答え</summary>変わりうる部分を普通の手続きにして呼ぶ。その呼び出しは最新の版に届く (09)。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 04-promise
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 04-promise 2
```
