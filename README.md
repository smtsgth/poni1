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

ゲームは PureScript で書かれています。描画（Canvas）と画面部品（DOM）は PureScript のライブラリで扱います。PureScript のライブラリがない Web Audio とゲームパッドだけ、1行ずつの小さな JavaScript（FFI）を通します。

| ファイル | 内容 |
| --- | --- |
| `src/Main.purs` | 起動と毎フレームの流れ |
| `src/Jelly/App.purs` | 動作中の状態（盤・設定・画面の大きさ）と共通の小道具 |
| `src/Jelly/Game.purs` | 対戦の進行（盤づくり・開始・操作・攻撃・勝ち負け・一時停止） |
| `src/Jelly/Setup.purs` | 始まりの画面（人数・席の選択） |
| `src/Jelly/Input.purs` | キーボード・ゲームパッド・画面ボタン |
| `src/Jelly/SidePanel.purs` | サイドパネル（背景・BGM・音量・一時停止） |
| `src/Jelly/Core.purs` | 型、盤面の基本操作、つながり判定、消える範囲 |
| `src/Jelly/Logic.purs` | ゲームのルール（落下・連鎖・おじゃま・着地予想・危険判定） |
| `src/Jelly/Score.purs` | 得点の計算と、対戦で送るおじゃまの数 |
| `src/Jelly/Effects.purs` | はじけた粒と連鎖の文字の動き |
| `src/Jelly/AI.purs` | CPU（AI）と強さごとの性格 |
| `src/Jelly/Render.purs` | 盤面の描画（つながったゼリー・落下中の組・粒・文字）と次の組 |
| `src/Jelly/Render/Blob.purs` | ゼリー1個の描画（色・顔・つぶれ・まばたき） |
| `src/Jelly/Background.purs` | 盤面背景10種類 |
| `src/Jelly/Background/Paint.purs` | 背景の部品（グラデーション・雲・花・泡）と動きの乱数表 |
| `src/Jelly/Music.purs` | BGM の再生（オリジナル5曲、各5〜7分） |
| `src/Jelly/Music/Songs.purs` | 5曲の楽譜データ（テンポ・調・楽器・コード進行・リズム） |
| `src/Jelly/Music/Compose.purs` | 作曲（音階と和音、メロディの自動生成、曲の構成） |
| `src/Jelly/Players.purs` | 席（にんげん／CPU）とキー割り当て |
| `src/Jelly/Settings.purs` | 次回も残る設定の読み書き |
| `src/Jelly/View.purs` | 盤面の部品・大きさ合わせ・画面の重ね表示 |
| `src/Jelly/Gfx.purs` | 描画の道具（canvas ライブラリを使用） |
| `src/Jelly/Dom.purs` | ページ部品・入力・タイマー・保存の道具（web-dom / web-html などを使用） |
| `src/Jelly/Sound.purs` | 効果音・楽器音の読み込みと再生・ドラム |
| `src/Jelly/Sound/Font.purs` | 楽器サンプルの取得と復号 |
| `src/Jelly/Base64.purs` | 楽器音データ（base64）の復号 |
| `src/FFI/WebAudio.*` `src/FFI/Browser.*` | Web Audio とゲームパッドへの1行ずつの窓口 |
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
