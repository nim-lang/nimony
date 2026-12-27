# 終わらないループは、どうやって新しいコードに移るか

> 想定読者: Nim を読めて、動画か題名だけを見た人。live reload のコードは読んでいない (聞いて確かめたのではなく、そう想定した)。省いたもの: 差し替えの内部のしくみ (PR の `doc/live_reload.md` にある)。目安: 3 分。

[English](README.md) · [動画 03](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8098186573) · [ソース](https://github.com/jasagiri/nimony/tree/live-examples/examples/live/03-voices)

**次の周から移る。ループにも jump があり、手元の変数を持ったまま新しい版で続く。**

## 一枚で

![上から下へ順に並べた手順と、途切れない 2 本の帯 (使っているコードと、データ)](figures/story.ja.svg)

左の帯はコードで、数字は「これから呼ぶと、どの段のコードに届くか」。右の帯はデータ。どちらも、上から下まで動き続ける 1 つのプロセスのもの。

| 変わるもの | 残るもの | なぜ残せるか |
|---|---|---|
| `main`、`singAlto`、`singBass` を 1 つずつ | 2 本のスレッドと、書き込み先の大域変数 | jump は手続きの先頭だけでなく、ループの先頭にもある。手続きのほうは、もう誰も呼ばない |

## 順に見る

### 1. 1 本のスレッドが歌う

スレッドがアルトを歌う。ループは終わらない。

### 2. 2 つめの声を足す

2 つめの声を足す。

<!-- output: diff2 -->
```diff
> proc singBass(p: pointer) {.nimcall.} =
>   while true:
>     atomicStore(bass, 1)
>     sleep 1
...
>     join 2, singBass
```

新しいスレッドが加わり、前のスレッドも続いている。

<!-- source: recorded.txt -->
```
  8.07 | alto sings verse 1, bass verse 0
  8.39 $ nifexec reload nimcache/n/voi6xh7ss1/voi6xh7ss1.asm.nif
         applied in 360.1 ms (build 313.5 ms, link 45.0 ms, program stopped 1.5 ms)
         changed: main.0.voi6xh7ss1
         soon in effect: `main.0.voi6xh7ss1` goes on in its new version with the next round of its loop
         exit code 0
  8.48 | alto sings verse 1, bass verse 0
  8.88 | alto sings verse 1, bass verse 1
```

### 3. アルトだけを変える

アルトだけを、ループの途中で変える。

<!-- output: diff3 -->
```diff
<     atomicStore(alto, 1)
>     atomicStore(alto, 2)
```

ループの次の周から、新しい版になる。

<!-- source: recorded.txt -->
```
 15.35 | alto sings verse 1, bass verse 1
 15.39   the changed source is saved
 15.70 $ nifexec reload nimcache/n/voi6xh7ss1/voi6xh7ss1.asm.nif
         applied in 296.5 ms (build 240.0 ms, link 54.7 ms, program stopped 1.7 ms)
         changed: singAlto.0.voi6xh7ss1
         soon in effect: `singAlto.0.voi6xh7ss1` goes on in its new version with the next round of its loop
         exit code 0
 15.75 | alto sings verse 2, bass verse 1
 16.15 | alto sings verse 2, bass verse 1
```

### 4. バスだけを変える

次はバスだけ。

<!-- output: diff4 -->
```diff
<     atomicStore(bass, 1)
>     atomicStore(bass, 2)
```

声ごとに、別々に変えられる。

<!-- source: recorded.txt -->
```
 23.03 | alto sings verse 2, bass verse 1
 23.05 $ nifexec reload nimcache/n/voi6xh7ss1/voi6xh7ss1.asm.nif
         applied in 325.1 ms (build 265.5 ms, link 58.3 ms, program stopped 1.4 ms)
         changed: singBass.0.voi6xh7ss1
         soon in effect: `singBass.0.voi6xh7ss1` goes on in its new version with the next round of its loop
         exit code 0
 23.43 | alto sings verse 2, bass verse 2
 23.84 | alto sings verse 2, bass verse 2
```

## なぜ続けられるか

どのループが移れるかは、`reload` の返事に `soon in effect` と出る。step 2 では `main` のループが移り、2 本目のスレッドを始める。その後は、2 本のスレッドのループが別々に移る。

## どこまでできるか

- 移れるのは、ループより前のコードが同じで、手続きの枠 (frame) の大きさも同じとき。違えば返事は `NOT in effect yet` になり、ループは古いコードのまま続く。
- 上のフォルダの `step5.nim` は、動画の続きの 1 手。
- 出力は動画の収録そのもの (macOS arm64)。目で追えるように、公開しているソースより間隔を長くしてある。`$` の行の時刻は、打った時でなく、答えが出た時。時間や回数は、動かすたびに変わる。

05 や 16 のような番号は、ほかの例を指す: [01〜14](https://github.com/jasagiri/nimony/tree/live-examples/examples/live)、[15〜22](https://github.com/nim-lang/nimony/pull/3651#issuecomment-8109041263)。

## 理解度チェック

1. `main` は毎周 `join 1, singAlto` を呼ぶ。差し替えのあとに、アルトが 2 本にならないのはなぜか。
<details><summary>答え</summary><code>join</code> は <code>singers</code> が足りないときだけスレッドを始める。<code>singers</code> は大域変数なので、値が残っている。</details>

2. step 3 は `singAlto` を変える。バスのスレッドに変化はあるか。
<details><summary>答え</summary>短く止まるほかは無い。新しい版でも、コードは同じ。</details>

3. `singAlto` のループの前にコードを足したら、動いているスレッドはどうなるか。
<details><summary>答え</summary>古いループのまま続き、<code>reload</code> は <code>NOT in effect yet</code> と答える。</details>

## 動かしてみる

Linux x86-64 か macOS arm64 で、Nim・C コンパイラ・git・curl を使う:

```
git clone -b live-examples https://github.com/jasagiri/nimony
cd nimony
nim c -r src/hastur/hastur build all
bin/hastur build nifexec
examples/live/try.sh run 03-voices
```

2 つ目の端末で、同じフォルダから:

```
examples/live/try.sh step 03-voices 2
examples/live/try.sh step 03-voices 3
examples/live/try.sh step 03-voices 4
```
