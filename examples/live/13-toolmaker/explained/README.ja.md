# できないことを、プログラムが自分で足せるか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 13](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098281118) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/13-toolmaker)

**足せる。`nifexec reload` は普通のコマンドなので、自分のソースを直し、自分に向けて実行し、もう一度尋ねればよい。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `solve`。1 回に演算子が 1 つ増える | `answers` と、途中の `ask` の呼び出し | `learn` と `ask` は古いコードのまま終わるが、次に呼ぶ `solve` は新しい版に届く |

## 順に見る

### 1. 足し算しかできない

<!-- source: recorded.txt -->
```
  0.00 | 2 + 3 = 5 (answer 1)
```

### 2. 「*」の行を自分で書く

足りない行を書き、自分を差し替えるところ:

<!-- source: ../step1.nim -->
```nim
    let source = readFile(paramStr(2))
    writeFile paramStr(2), source.replace(place, "  of '" & op & "': $(a " & op & " b)\n" & place)
    let (said, code) = execCmdEx(quoteShell(paramStr(1)) & " reload " &
                                 quoteShell(paramStr(0).changeFileExt("asm.nif")))
    echo said.splitLines[0]
    result = code == 0
```

<!-- source: recorded.txt -->
```
  2.50 | 6 * 7: I cannot do that yet
  5.51 | applied in 484.6 ms (build 357.3 ms, link 124.4 ms, program stopped 2.9 ms)
  7.02 | 6 * 7 = 42 (answer 2)
```

### 3. 引き算でも同じ

<!-- source: recorded.txt -->
```
  9.52 | 9 - 4: I cannot do that yet
 12.63 | applied in 584.9 ms (build 343.8 ms, link 238.7 ms, program stopped 2.4 ms)
 14.13 | 9 - 4 = 5 (answer 3)
```

### 4. もう両方できる

<!-- source: recorded.txt -->
```
 16.63 | 5 * 5 = 25 (answer 4)
 19.14 | answers: 5 42 5 25
```

## なぜ続けられるか

プログラムが自分で始めたコマンドを待っている間に、そのコードが替わる。書き足す行はプログラムに決め打ちしてあり、人やモデルが書く分の代わりである。

## どこまでできるか

- 書いた行は、すぐにそのプログラムの中で動く。モデルに書かせるなら、先に確かめること。
- 差し替えに失敗すると `learn` は `false` を返し、答えは空のままになる。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. `6 * 7 = 42` を表示するのは、どの版の `ask` か。
<details><summary>答え</summary>問いを受けたときの版。まだ途中で、新しく呼ばれたのは <code>solve</code> だけ。</details>

2. `5 * 5` で差し替えが要らないのはなぜか。
<details><summary>答え</summary>「*」の行は、2 つめの問いのときに足してあるから。</details>

3. プログラムが終わったあと、書き足した行はどこにあるか。
<details><summary>答え</summary>ソースのファイルにある。メモリーにあった答えは消える。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 13-toolmaker
```

自分で自分を差し替えるので、ほかに打つものは無い。
