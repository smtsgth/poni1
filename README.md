# ぷるジェリー

2個ずつ落ちてくるゼリーを積んで、同じ色を4つ以上つなげて消す落ち物パズルゲームです。
1〜4人で対戦でき、人間とCPU（よわい・ふつう・つよい・ニューラル）を自由に組み合わせられます。
1人目もCPUにできるので、全員CPUにして対戦を眺めることもできます。

`index.html` をブラウザで開くだけで遊べます（サーバー不要）。

## 遊び方

- 消えるときは、ゼリーが縮みながら光の粒になって飛んでいきます。粒の数は連鎖数と同じで、連鎖が進むほど軌道・輪・星・時間差が加わって派手になります。
- 「消えるまでの時間」と「落ちる時間（1マス）」は、ゲーム画面の横のスライダーで 0 秒から変えられます（0 にするとその場で消える・着地します）。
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

## ニューラルCPU

「CPU ニューラル」は、小さなニューラルネットワーク（入力24 → 隠れ16 → 出力1）で盤面の良し悪しを採点して手を選びます。
最初は人が決めた大まかな採点（同じ色が隣り合うと良い、高く積むのは悪い）を土台にして、そこに足りない部分をネットワークが学びます。

- **対戦しながら学習**：ニューラルCPUが遊ぶと、1手ごとに「このあとどうなったか」から採点を直します（設定画面でオン・オフ）。
- **自己対戦で練習**：設定画面の「自己対戦で練習」（試合数はスライダーで 1〜100万 から選べます）で、画面を描かずに計算だけでニューラルCPU同士（2〜4人から選べます）を対戦させ、速く学習します（途中で止められます）。ページをサーバー経由で開いた場合は 複数の Web Worker（空いているプロセッサ数ぶん、最大6つ）で並列に動くので、遊んでいる間も練習が続きます（ファイルを直接開いた場合は Worker が使えないブラウザがあり、その場合は設定画面で開いている間だけ練習します）。
- 学習したものはブラウザに保存され、次に開いたときも使えます。「学習をリセット」で最初に戻せます。
- 学習のしくみ：「次の盤面の評価 ＋ 得た点」を目標に、いまの盤面の評価を近づけていきます（TD学習）。おじゃまで負けた対戦は大きく減点します。

## 構成（PureScript）

ゲームは PureScript で書かれています。描画（Canvas）と画面部品（DOM）は PureScript のライブラリで扱います。PureScript のライブラリがない Web Audio とゲームパッドだけ、1行ずつの小さな JavaScript（FFI）を通します。

| ファイル | 内容 |
| --- | --- |
| `src/Main.purs` | 起動と毎フレームの流れ |
| `src/Jelly/App.purs` | 動作中の状態（盤・設定・画面の大きさ）と共通の小道具 |
| `src/Jelly/Game.purs` | 対戦の進行（盤づくり・開始・操作・攻撃・勝ち負け・一時停止） |
| `src/Jelly/Setup.purs` | 設定画面（人数・席・ニューラルCPUの学習カード） |
| `src/Jelly/Input.purs` | キーボード・ゲームパッド・画面ボタン |
| `src/Jelly/SidePanel.purs` | サイドパネル（背景・BGMとBGM/効果音の音量・一時停止） |
| `src/Jelly/Core.purs` | 型、盤面の基本操作、つながり判定、消える範囲 |
| `src/Jelly/Logic.purs` | ゲームのルール（落下・連鎖・おじゃま・着地予想・危険判定） |
| `src/Jelly/Logic/Piece.purs` | 落ちてくる組の動き（移動・回転・着地位置） |
| `src/Jelly/Score.purs` | 得点の計算と、対戦で送るおじゃまの数 |
| `src/Jelly/Effects.purs` | 消えたゼリーから飛んでいく光（連鎖ごとに増えて複雑になる）と連鎖の文字の動き |
| `src/Jelly/AI.purs` | CPU（AI）と強さごとの性格 |
| `src/Jelly/AI/Sim.purs` | 盤面を試しに置いて連鎖まで進める（AI共通） |
| `src/Jelly/AI/Neural.purs` | ニューラルCPU（盤面の特徴・手の選び方・学習のしかた） |
| `src/Jelly/Net.purs` | 小さなニューラルネットワーク（計算・勾配降下・保存形式） |
| `src/Jelly/Train.purs` | 画面なしの自己対戦と、強さの測定 |
| `src/Worker.purs` `src/FFI/Worker.*` | 練習用の Web Worker（`js/worker.js`）。1試合ぶんの自己対戦を受け持つ |
| `src/Jelly/Brain.purs` | 学習の記録（対戦中の学習・試合数の保存）と、設定画面の表示 |
| `src/Jelly/Brains.purs` | 重みの保存場所（複数のスロットを localStorage に保存。新規・複製・削除・名前変更・切り替え） |
| `src/Jelly/Practice.purs` | 自己対戦の練習の進め方（複数 Worker の並列実行・ページ上） |
| `src/Jelly/Render.purs` | 盤面の描画（つながったゼリー・落下中の組・粒・文字）と次の組 |
| `src/Jelly/Render/Pile.purs` | 積み上がったゼリーのつながり判定と、つながった体の描画 |
| `src/Jelly/Render/Blob.purs` | ゼリー1個の描画（色・顔・つぶれ・まばたき） |
| `src/Jelly/Background/Patterns.purs` | 図案の絵10種類（あおぞら・ソーダ・いちごミルク など） |
| `src/Jelly/Background/Scenes.purs` | 風景の絵10種類（にじ・さくら・ひまわり・もり・ゆうやけ・こうよう・ふじさん・ぼくじょう・くさはら・みかん） |
| `src/Jelly/Background/Paint.purs` | 絵の部品（グラデーション・丘・木・雲・花） |
| `src/Jelly/Backgrounds.purs` | 背景の選択：盤面の柄15種類と、全体の背景に使う絵20種類（静止画として敷く） |
| `src/Jelly/Music.purs` | BGM の再生（オリジナル5曲、各5〜7分） |
| `src/Jelly/Music/Songs.purs` | 5曲の楽譜データ（テンポ・調・楽器・コード進行・リズム） |
| `src/Jelly/Music/Compose.purs` | 作曲（音階と和音、メロディの自動生成、曲の構成） |
| `src/Jelly/Players.purs` | 席（にんげん／CPU）とキー割り当て |
| `src/Jelly/Settings.purs` | 次回も残る設定の読み書き |
| `src/Jelly/View.purs` | 盤面の部品・大きさ合わせ・画面の重ね表示 |
| `src/Jelly/Gfx.purs` | 描画の道具（canvas ライブラリを使用） |
| `src/Jelly/Dom.purs` | ページ部品・入力・タイマー・保存の道具（web-dom / web-html などを使用） |
| `src/Jelly/Sound.purs` | 効果音・楽器音の読み込みと再生・ドラム |
| `src/Jelly/Sound/Font.purs` | 楽器サンプルの取得と復号（base64 の復号を含む） |
| `src/FFI/WebAudio.*` `src/FFI/Browser.*` | Web Audio とゲームパッドへの1行ずつの窓口 |
| `js/app.js` `js/worker.js` | ビルド結果（`index.html` が `app.js` を、練習時に `worker.js` を読み込む） |
| `sounds/*.js` | BGM 用の楽器サンプル |

### ビルド

```sh
npm install
npm run build   # spago bundle → js/app.js
```

## クレジット

BGM の楽器音は FluidR3 GM サウンドフォント（Frank Wen 作、[CC BY 3.0](https://creativecommons.org/licenses/by/3.0/)）を
[gleitz/midi-js-soundfonts](https://github.com/gleitz/midi-js-soundfonts) から取得し、一部の音だけを収録しています。
