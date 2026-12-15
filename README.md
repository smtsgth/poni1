# ぷるぷるゼリー

2個ずつ落ちてくるゼリーを積んで、同じ色を4つ以上つなげて消す落ち物パズルゲームです。
1〜4人で対戦でき、人間とCPU（よわい・ふつう・つよい）を自由に組み合わせられます。
1人目もCPUにできるので、全員CPUにして対戦を眺めることもできます。

`index.html` をブラウザで開くだけで遊べます（サーバー不要）。

## 遊び方

- 同じ色が4つ以上つながると消えます。消えたあとに落ちたゼリーがまたそろうと連鎖。
- 対戦では、連鎖で得点すると相手に「おじゃまゼリー」が降ります。おじゃまは隣のゼリーが消えると一緒に消えます。
- 自分におじゃまが予告されているときに連鎖すると、相殺できます。
- 真ん中上の × の位置がふさがったら負けです。

## 操作

| 人数 | 操作 |
| --- | --- |
| 1人 | ←→ 移動 / ↓ はやく / ↑・X 右回転 / Z 左回転 / スペース 一気に落とす |
| 人間2人以上の1人目 | A D 移動 / S はやく / W 右回転 / Q 左回転 / スペース 一気 |
| 人間2人以上の2人目 | ←→ 移動 / ↓ はやく / ↑ 右回転 / . 左回転 / Enter 一気 |
| 3人目・4人目 | ゲームパッド（十字キー移動、A 右回転、B 左回転、上 一気） |

P で一時停止。スマホでは画面下のボタン（盤面タップで回転）。

## 構成（PureScript）

ゲームは PureScript で書かれています。ブラウザの機能（描画・音・画面部品）を呼ぶ部分だけ、小さな JavaScript（FFI）です。

| ファイル | 内容 |
| --- | --- |
| `src/Main.purs` | 画面・入力・対戦の進行・BGM 操作をつなぐ |
| `src/Jelly/Core.purs` | 型、盤面の基本操作、つながり判定 |
| `src/Jelly/Logic.purs` | ゲームのルール（落下・連鎖・おじゃま・得点） |
| `src/Jelly/AI.purs` | CPU（AI） |
| `src/Jelly/Render.purs` | ゼリーと盤面の描画 |
| `src/Jelly/Background.purs` | 盤面背景10種類 |
| `src/Jelly/Music.purs` | BGM（オリジナル5曲、各5〜7分）の作曲と演奏 |
| `src/FFI/*.js` | Canvas・Web Audio・DOM への窓口 |
| `js/app.js` | ビルド結果（これを `index.html` が読み込む） |
| `sounds/*.js` | BGM 用の楽器サンプル |

### ビルド

```sh
npm install
npm run build   # spago bundle → js/app.js
```

## クレジット

BGM の楽器音は FluidR3 GM サウンドフォント（Frank Wen 作、[CC BY 3.0](https://creativecommons.org/licenses/by/3.0/)）を
[gleitz/midi-js-soundfonts](https://github.com/gleitz/midi-js-soundfonts) から取得し、一部の音だけを収録しています。
