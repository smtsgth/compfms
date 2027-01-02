# compfms

ブラウザで動く 4 オペレータ FM 音源と MML プレイヤーです。音源エンジンを含め、すべて PureScript で書かれています。
ビルド済みの `dist/app.js` をリポジトリに入れてあるので、動かすだけならビルドは不要です。

## 収録曲管理

再生の欄の「収録曲管理」で、曲の追加 (MML 欄の内容)、曲情報 (曲名・作曲者・グループ・読み) の変更、削除ができます。変更はブラウザに保存され、JSON に書き出してほかの端末で読み込めます (仕組みは `src/App/Library.purs`)。作曲者とグループは、登録済みの名前から選ぶことも、新しい名前を打つこともできます。読みは、曲名を日本語入力で打つと自動で入ります (貼り付けた漢字の読みは入りません。`src/Web/kana.js`)。

## MIDI 鍵盤

「鍵盤」の「MIDI 鍵盤をつなぐ」で、接続した鍵盤から演奏できます (強さ・サステインペダル・10 チャンネルのドラムに対応)。楽譜の「MIDI で入力」を入れると、打鍵がカーソルの位置に音符として入ります (押さえたまま弾くと和音)。Web MIDI に対応したブラウザ (Chrome・Edge・Firefox など。iPhone の Safari は非対応) が必要です。

## オフラインで使う

一度開くと、画面と内蔵曲がブラウザに保存され (約 20 MB)、回線がなくても使えます。スマホでは、ブラウザのメニューの「ホーム画面に追加」でアプリのように開けます。回線があるときは最新の版を読みます (仕組みは `sw.js`)。

## 起動

`index.html` をブラウザ (Chrome / Edge / Firefox) で開くか、任意の静的サーバー (GitHub Pages など) に置くだけで動きます。
ファイルとして直接開いた場合は、`songs/` の曲 (全曲版と acid jazz) だけが一覧に出ません (ブラウザが、別のファイルの読み込みを許さないため)。

## ビルド (ソースを変更したとき)

Node.js が必要です。

```sh
npm install
npm run build    # src/*.purs → output-es/ (purs-backend-es) → WebAssembly の音源 (wasm/) → dist/app.js (esbuild)
npm test            # MML・楽譜・MIDI・MusicXML・SoundFont の動作が変わっていないか確かめる (30 秒ほど)
npm run test:wasm   # 音源の出力が、JS 版と WebAssembly 版 (SIMD あり・なし) で一致するか確かめる
```

`package.json` の scripts (JSON にはコメントを書けないので、ここに説明します):

| コマンド | 内容 |
|---|---|
| `npm run build` | 次の 6 つを順に実行する (これだけでよい): `build:data` → `spago build` で PureScript をコンパイル → 字形データを `output-es/` へコピー → `build:wasm` → `bundle:worklet` → `bundle:app` |
| `npm run build:data` | `tools/gen_data.mjs`。内蔵曲 (`src/Songs/`)・アイコン (`src/Icons.json`)・プリセット音色 (`src/Presets.json`)・楽器の対応表 (`src/Instruments.json`)・TeX のひな形 (`src/Score/sheet.tex`)・紙面の設定 (`src/Score/layout.json`)・曲名の変更表 (`src/Songs/renamed.json`) をまとめて `output-es/` に書き出し、表示文字列 (`src/UiText.json`) から `src/UiText.purs` を作る (ファイルの不足、名前の取り違え、範囲の外の値はここで止まる)。`spago build` はこのモジュールを使うので、単独で実行するときは先にこれを実行する |
| `npm run build:wasm` | WebAssembly の音源だけ作り直す (定数を `spago build` の結果から読むので、その後に実行する)。`wasm/gen.mjs` が AssemblyScript のソース 2 つ (`wasm/assembly/engine.ts` = SIMD あり、`engine-scalar.ts` = SIMD なし) を書き出し、`asc` が `output-es/engine-simd.wasm` と `output-es/engine.wasm` にする |
| `npm run bundle:worklet` | 音源ワークレット (`src/Synth/Worklet.purs`) を 1 つの JS (`output-es/fm-worklet.txt`) にまとめる。アプリはこれを文字列として埋め込み、その文字列から作った URL で読み込む |
| `npm run bundle:app` | アプリ本体を `dist/app.js` にまとめる。`.txt` (ワークレットの JS・字形データ) は文字列として、`.wasm` はバイト列として埋め込む (`--loader:.txt=text --loader:.wasm=binary`) |
| `npm test` | `tools/test.mjs`。MML の決まりと SoundFont の鳴らし方を短い例で、内蔵の全曲の変換結果を記録 (`tools/data/test_songs.json`) との比較で確かめる (`build` のあとに実行する) |
| `npm run test:update` | 内蔵曲の記録と、曲の一覧に載せる長さ (`seconds`) を、いまの出力で書き直す。曲を足したり変えたりしたときと、意図して動作を変えたときに実行する |
| `npm run test:wasm` | `tools/test_wasm.mjs`。JS・WebAssembly (SIMD なし)・WebAssembly (SIMD) の出力が一致するか確かめる (`build` のあとに実行する) |
| `npm run bench:wasm` | `bench/wasm/bench.mjs`。3 つの音源の速さを比べる。引数でブロック数を変えられる (`node bench/wasm/bench.mjs 3000`) |

`build:wasm` の `asc` の指定: `--use Math=JSMath` (pow / exp を JS の `Math` から取り込み、JS 版と結果をビット単位で一致させる)、
`--runtime stub` (確保したメモリを解放しない最小の実行環境。この音源はメモリを確保しないので、実質的に何も入らない)、`--noAssert` (assert を取り除く)、`--optimizeLevel 3 --shrinkLevel 0` (大きさより速さを優先)、
`--initialMemory 16` (メモリ 16 ページ = 1 MiB。使うのは約 400 KB で、増やさない)、`--enable simd` (SIMD 版だけ)。

音源ワークレット (`src/Synth/Worklet.purs`) は別に束ねて文字列として `dist/app.js` に埋め込み、Blob URL で読み込みます。
`index.html` をファイルとして直接開いた場合 (file://)、Chromium 系のブラウザ (Chrome・Edge など) は Blob URL のワークレットを読み込めないので、data: URL で読み直します。

音の計算 (ボイスごとのオペレータの処理) は、WebAssembly 版 (`wasm/`、AssemblyScript で書いたもの) で行います。
SIMD 版・SIMD なし版の 2 つをバイト列として `dist/app.js` に埋め込み、ワークレットが SIMD 版 → SIMD なし版の順に試します。
どちらも使えない環境では、従来どおり JS (`src/Synth/Engine.purs`) で計算します。ページの URL に `?wasm=0` を付けると JS だけで動くので、
聞き比べや負荷の比較ができます。使っている音源は、画面上部の「音声」の表示にカーソルを合わせると分かります (title)。
WebAssembly 版と JS 版の出力はビット単位で一致します (`npm run test:wasm`)。曲を WAV に書き出した結果も同じです。

`dist/app.js` を作り直したら、それもコミットしてください (GitHub Pages はビルドせずにそのまま配信します)。

## 機能

- **FM 音源エンジン** (`src/Synth/`、AudioWorklet)
  - OPN (YM2203/YM2612) 系をモデルにした 4 オペレータ・8 アルゴリズム・OP1 フィードバック
  - AR/DR/SL/SR/RR エンベロープ、TL、KS、MUL、DT、LFO (ビブラート / トレモロ)
  - オペレータ波形: サイン / ハーフサイン / 絶対値サイン / 矩形 / ノコギリ / **ノイズ**
  - ピッチエンベロープ (キックやタムのピッチ下降)
  - 状態は Float64Array に持ち、オペレータごとに区間をまとめて計算 (サンプルごとの処理で割り当てをしない)
  - 264 ボイス (0〜223: メロディのトラック最大 64 と和音、224〜247: リズムトラック R、248〜263: 鍵盤・パッド)、サンプル単位で正確な発音タイミング
- **音色**: GM の並びに準拠したメロディ楽器 128 音色 (`@0`〜`@127`) + 拡張音色 32 (`@128`〜`@159`: FM エレピ・ベル、FM ベース・リード、チップチューン、パッド・効果) + ドラムキット 18 音色
- **再生** (MML プレイヤー): 再生 / 停止 / ループ、同時発音数の上限 (スライダー)、曲リスト一覧 (曲の作曲者と長さ、リスト全体の長さを表示。リストごとに曲を開閉でき、一覧の全体も折り畳めます。そこから再生できます)、トラックモニタ、オシロスコープ、WAV 書き出し、MML ファイルの保存 / 読み込み (編集中の曲は自動保存)、サンプル曲 37 曲 + テスト用 5 曲
- **MIDI** (`src/Midi.purs`): スタンダード MIDI ファイルの読み込み (MML / 楽譜に変換。和音のまとめ、ドラムの対応づけ、テンポ・拍子・調) と書き出し
- **MusicXML** (`src/MusicXml.purs`): 楽譜ソフト (MuseScore・Finale・Sibelius など) の `.musicxml` / `.xml` / `.mxl` (圧縮) の読み込みと、`.musicxml` (4.0) への書き出し
  - 読み込み: 声部ごとにパートを分け、移調楽器は実音に直します。繰り返し・1 番かっこ・D.C.・D.S.・Coda・Fine は展開し、強弱記号・スタッカート・スラー・テンポの変化も演奏に反映します
  - 装飾音 (小さな音符) は、短いものは 32 分音符、斜線のない長い前打音は書かれた長さで、次の音の頭に入れます (次の音がその分短くなります。半分まで)。後打音は前の音の終わりに入れます
  - クレッシェンド・ディミヌエンドは、次の強弱記号に向けて音ごとに音量を変えます (1 つの長い音の途中では変わりません)
  - トリル・モルデント・ターン・トレモロは、実際に弾く音に展開します。細かさはテンポに合わせて決めます
  - 歌詞・アルペジオ・グリッサンドなどは読み込みません。拍子は曲の先頭のものだけを使います
  - 書き出し: 1 パート = 1 段。音色 (近い GM 楽器)・音量・パン・テンポ・調・拍子を書きます。ビブラートは書きません
- **楽譜の PDF / TeX 出力** (`src/Score/Print.purs`): 楽譜を A4 の PDF か、MusiXTeX の `.tex` に書き出し (TeX は LuaLaTeX か pdfLaTeX で組みます。手順はファイルの先頭に書いてあります)
  - 題名は日本語・原題・英語、作曲者名は日本語・原名・英語から選べます (内蔵のクラシック曲・民謡。対訳の表は `songs/titles.json`)
  - PDF では、2 段目から、その段で全部休みのパートを省きます。強弱記号・スラー・歌詞は書きません
- **曲リストの一括出力**: 曲リスト一覧の「一括出力…」で、リストの曲を全部 MML / MIDI / MusicXML / PDF / TeX / WAV にして、1 つの ZIP で保存します (途中で中止できます)
- **楽譜** (`src/Score/Editor/`): MML の曲を五線譜で表示・編集
  - メロディ 64 パート + リズム 1 パート。パートごとに楽器 (160 音色)・音量・パン・ビブラート・音の長さ・音部記号を設定
  - 和音の入力 (和音モード / Alt)、調号 (♯・♭ 7 つまで。音名は調に合わせて綴る)、拍子記号、連桁の表示
  - 楽器のアイコン、縦 (パート一覧。「右の小地図」で隠せる) と横 (曲全体) のミニマップ
  - クリックで音符を置く / ドラッグで移動 / 右クリックで削除、範囲選択、キーボードでのステップ入力 (C〜B、1〜6 で音長、R で休符)
  - スマートフォン・タブレットのタッチ操作 (タップで入力、指でスクロール、2 本指で拡大縮小)
  - 元に戻す / やり直し、コピー / 貼り付け、拍子・テンポ (途中のテンポ変更も可)、カーソル位置からの再生と再生位置の表示
  - 楽譜を編集すると MML 欄が書き換わり、MML 欄を書き換えると楽譜に反映される
- **音色編集**: 系統別の音色一覧、アルゴリズム図、エンベロープ表示、コピー / 貼り付け、JSON 書き出し / 読み込み (編集内容は localStorage に自動保存)
- **ピアノロール**: 演奏中の音符が鍵盤へ落ちて表示される。濃さは強弱。描き直しの回数 (15〜60 fps) と縦の長さを変えられる
- **鍵盤**: マウス・タッチ (ドラッグでグリッサンド)、PC キーボード (Z〜/ 下段、Q〜P 上段)、ドラムパッド (右クリックでドラム音色を編集)
- **SoundFont 再生**: 手元の `.sf2` ファイルや SFZ (いくつでも重ねられます) を開くと、FM 音源のかわりにその波形で演奏 (再生・鍵盤・WAV 書き出し)。音色番号は GM の楽器・ドラムに対応させます。SFZ はファイル名から割り当てを推し量り、金管全体・木管全体・弦全体のように仲間の音色をまとめて受け持つこともできます。LFO (ビブラートなど) は SoundFont の指定どおりに付きます。モジュレータと SF3 には非対応。波形は使う分だけをファイルから読むので、1GB 近い大きなファイルも開けます。SoundFont は同梱していません。開いたファイルはどこにも送信しません。端末のファイルを直接読めるブラウザ (パソコンと Android の Chrome・Edge など) では、元のファイルの場所だけを覚えて次回も使い (読む許可を聞き直すことがあります)、それ以外では写しをブラウザ (IndexedDB) に保存します。写しを保存しないもの (「写しを保存」が切か、上限を超えた分) は名前・割り当て・順番だけを覚え、同じファイルを選び直すと元の状態で読み込みます

## MML

行頭にトラック名 + 空白、続けて MML。トラック名は大文字 1 文字か大文字 + 数字 (`A` `B` … `A2` `C10`) で、メロディは 64 トラックまで (`R` はリズム)。`;` 以降はコメント、`#` で始まる行は楽譜エディタ用の設定 (`#meter 3/4` 拍子、`#key -2` 調号、`#section 384 3/4 -1 第 2 楽章` 区切り: 始まりの位置 (4 分音符の数)・拍子・調号・名前)。`'ceg'4` のように ' で囲むと和音。詳しくは画面の「MML の書き方」を参照。

```
A t132 @4 v12 o4 l8 e4 a b >c4< b a 'a>ce'2
B @38 v13 l8 [o2a a o3a o2a]2
R l8 [BH H SH H BH BH SH H]2
```

リズムトラック `R` では大文字 1 文字がドラム 1 種類で、並べて書くと同時に鳴ります。
`B` バスドラム / `S` スネア / `H` クローズHH / `O` オープンHH / `C` クラッシュ / `Y` ライド /
`T` `M` `L` タム (高・中・低) / `P` クラップ / `W` リムショット / `K` カウベル /
`F` フロアタム / `G` `U` コンガ (高・低) / `N` タンバリン / `X` シェイカー / `Q` クラベス。

| コマンド | 意味 |
|---|---|
| `c d e f g a b` (`+ # -`) | 音符と音長 (`c4` `e8.` `g%24`) |
| `'ceg'` | 和音 (中の `> < o` はその和音の中だけ) |
| `r` | 休符 |
| `&` `^` | タイ / スラー |
| `l` `o` `>` `<` | 既定音長、オクターブ |
| `t` `@` `v` `(` `)` `q` `p` `k` | テンポ、音色、音量、ゲート、パン、移調 |
| `m` | ビブラートの深さ 0〜127 (以降の音符。127 で ±50 セント)。MIDI のモジュレーション (CC1) として読み書き。FM 音源と SoundFont の両方に効く |
| `[ … : … ]n` | 繰り返し |

## ファイル構成

| ファイル | 内容 |
|---|---|
| `index.html` / `css/style.css` | 画面。canvas に描く色 (楽譜エディタ・ピアノロール・エンベロープ図・パートの色) も `style.css` の CSS 変数で決める |
| `dist/app.js` | `src/` から作ったビルド済みの本体 (`npm run build`) |
| `src/Main.purs` | 入口 (アプリ本体と楽譜エディタをつなぐ) |
| `src/App.purs` | アプリ本体の初期化 (画面の組み立て、曲の読み込み・保存) |
| `src/App/Bank.purs` | 音色バンク (定数、音色パラメータの定義、保存データの JSON の読み書き・検証・移行) |
| `src/App/Env.purs` | アプリの状態 |
| `src/App/Player.purs` | MML プレイヤー (先読みスケジューラ・トラックモニタ)、WAV 書き出し |
| `src/App/PatchEditor.purs` | 音色エディタ (パラメータ、アルゴリズム図、エンベロープ図) と、音色を選ぶダイアログ |
| `src/App/Visuals.purs` / `.js` | オシロスコープ (大きさが変わったときだけ測り、無音が続く間は描き直さない) とピアノロール |
| `src/App/SongPicker.purs` | タブ付きの曲選択画面 (「収録曲…」ボタン。上段は作曲者、下段はその作曲者のグループ。曲名・読み・作曲者で絞り込み。曲の長さも表示。読みの表示は「読み」の釦で切り替え) と曲リスト (プレイリスト。先頭の「★ 曲リスト」タブ。曲の ＋ または「このタブの曲を全て追加」で追加、行の ⠿ をドラッグまたは ▲▼ で並べ替え、🔀 でシャッフル、✕ で削除。ブラウザに保存。「名前を付けて保存」で複数の曲リストを名前付きで残せる。「JSON で書き出す」「JSON を読み込む」でファイルにも保存・復元できる。保存した曲リストや JSON は「追加で読み込む」でいまのリストの後ろに足せる。「リスト再生」で続けて再生) |
| `tools/make_readings.py` | `songs/index.json` の、まだ読み (`reading`) か作曲者のない曲に書き足す。すでにある読みは書き換えない (`--check` で漢字の残りと表との違いを確かめる。内蔵曲の分は `src/Songs/index.json` に直接書く) |
| `tools/make_titles.py` | `songs/titles.json` (曲名・作曲者名の原題と英語。楽譜の PDF / TeX で使う) を作る。クラシック曲を足したら `tools/data/titles.json` に題名を書き足して実行する |
| `tools/data/` | 上の 2 つと `make_credits.py` が使う表。`composers.json` 作曲者 (読み・正式名・生没年・原名・英語)、`readings.json` 曲名の言葉の読み、`titles.json` 原題と英語の題、`sources.json` 出典と権利。ほかに `corpus.json` (`corpus_to_midi.py` が取り出す曲) 、`test_songs.json` (`test.mjs` が比べる内蔵曲の記録) |
| `src/App/Keyboard.purs` | 鍵盤・ドラムパッド・PC キーボードでの演奏 |
| `src/SoundFont.purs` / `.js` | SoundFont (`.sf2`) の読み込みと、その波形での演奏 (Web Audio のノードで鳴らす)。開くときは一覧表だけを読み、波形は鳴らす前に必要な分だけを読む |
| `src/Audio.purs` / `.js` | オーディオグラフの組み立てとワークレットへの接続、オシロスコープ、WAV 書き出し (16bit PCM への変換を含む)。JS は Web Audio API の呼び出しと、束ねたワークレットの JS・`.wasm` の埋め込み |
| `src/Synth/Engine.purs` / `.js` | FM 音源エンジン (エンベロープ・アルゴリズム・LFO・予約の処理)。ボイスの計算 (`render`) は、WebAssembly が使えるときはそちらに任せる (その接続もここにある) |
| `wasm/` | WebAssembly の音源。`gen.mjs` が `Engine.purs` の `render` を写した AssemblyScript を生成する (詳しくは `wasm/README.md`) |
| `bench/wasm/` | JS 版と WebAssembly 版の速度比べ (`npm run bench:wasm`) |
| `src/App/Library.purs` / `.js` | 曲の一覧と「収録曲管理」(内蔵曲の追加・削除・曲情報の変更と、その保存) |
| `src/Web/idb.js` | IndexedDB の共通の操作 (追加した曲と、開いた SoundFont の保存) |
| `src/Web/kana.js` | 日本語入力で変換する前のかなから、曲名の読みを作る (「曲情報を変更」の入力欄) |
| `src/App/Soundfonts.purs` | 開いた SoundFont / SFZ の一覧 (重ねる順・SFZ の割り当て・保存) |
| `tools/test.mjs` | アプリの計算部分のテスト (MML・楽譜・MIDI・MusicXML・SoundFont)。画面の動作は含まない |
| `tools/test_wasm.mjs` | 音源ワークレットのテスト (3 つの音源の出力の一致) |
| `src/Synth/Worklet.purs` / `.js` | ワークレットの入口。JS は AudioWorkletProcessor を継承したクラスの登録と、WebAssembly の読み込み |
| `src/Synth/Types.purs` | ワークレットとやりとりするメッセージ・イベントの型と、型付き配列の操作 (`arraybuffer` パッケージ) |
| `src/Mml.purs` | MML パーサ |
| `src/Midi.purs` | MIDI ファイルの読み込み・書き出し |
| `src/MusicXml.purs` / `.js` | MusicXML ファイルの読み込み・書き出し。JS は ZIP (`.mxl`) の伸長と XML の解析だけ |
| `src/Score/Model.purs` | 楽譜モデル (MML ⇄ 楽譜の変換、重なりの解決、テンポ) |
| `src/Score/Editor.purs` | 楽譜エディタのパネル (ツールバー・パート一覧・設定) の組み立て、初期化、MML 欄との同期 |
| `fonts/JetBrainsMono-Regular.woff2` | MML の欄の等幅フォント (JetBrains Mono。ライセンスは `fonts/JetBrainsMono-OFL.txt`) |
| `src/Score/Editor/Base.purs` / `.js` / `glyphs.txt` | 楽譜エディタの状態・定数・座標の計算と、記号用フォント (Bravura の必要な記号だけを抜き出して埋め込み。ライセンスは `fonts/Bravura-OFL.txt`) |
| `src/Score/Editor/Draw.purs` | 五線譜・音符・ミニマップの描画 |
| `src/Score/Editor/Edit.purs` | 編集操作・元に戻す・MML への書き出し、ステータス行やパート一覧などの表示 |
| `src/Score/Editor/Input.purs` | マウス・タッチ・キーボード操作、再生位置の追従 |
| `src/Score/Print.purs` / `.js` | 楽譜の PDF・TeX 出力 (段組みと、MusiXTeX への変換)。JS は PDF ファイルの組み立て (画面と同じ描画の命令を PDF の命令に直す。記号用フォントを埋め込む) と、ZIP の書き出し |
| `src/Presets.purs` / `.js` | 音色の型と定数、アルゴリズム (つなぎ方) の定義 |
| `src/Presets.json` | プリセット音色 178 種の値 (並び順が音色番号) |
| `src/Algorithms.json` | アルゴリズム 8 種のつなぎ方・出力するオペレータ・図での位置 (並び順が番号。オペレータは 1〜4) |
| `src/Params.json` | 音色の各項目の範囲と刻み。つまみ、読み込みの検査、プリセットの検査が同じ表を使う |
| `src/Keys.json` | PC キーの割り当て (鍵盤の下段・上段と、楽譜の音名入力) |
| `src/Instruments.json` | 楽器の対応表。打楽器 (MML の文字・GM のドラム番号・五線上の位置・符頭) と、MusicXML を読むときの楽器名 → GM の番号、強弱記号 → ベロシティ |
| `src/Songs.purs` / `.js` | 内蔵のサンプル曲の組み立て (全音色を順番に鳴らす 2 曲はここで作る) |
| `src/Songs/` | 内蔵曲。1 曲 1 ファイルの `.mml` と、一覧 `index.json` (分類・曲名・読み・作曲者・長さ。この順に並ぶ) |
| `songs/` | 全曲版の MML 966 曲と、このアプリのオリジナル曲 (acid jazz 50 曲、`aj-*.mml`)、一覧 `index.json`。曲を選んだときに読み込む。全曲版は music21 のコーパス、Mutopia Project、DCMLab、ASAP、NIFC などの公開データから `tools/` のスクリプトで作った (下記) |
| `tools/compose_acid_jazz.mjs` / `acid_jazz_songs.mjs` | オリジナル曲 (acid jazz) を作るスクリプトと、曲ごとの内容 (コード進行・メロディ・編成・伴奏の型) |
| `tools/corpus_to_midi.py` / `tools/midi_to_mml.mjs` | `songs/` を作る手順: music21 のコーパス → MIDI → (アプリの MIDI 読み込みと同じ変換で) MML |
| `src/Icons.purs` / `.js` | 楽器のアイコンの描画 |
| `src/Icons.json` | 楽器のアイコンの図形 (SVG パスと色) と、音色の系統・GM 104〜127・ドラムとの対応表。`ui` は釦のアイコン (`index.html` の `<svg data-icon="名前">` に入る) |
| `src/Score/layout.json` | 楽譜の PDF・TeX の紙面の設定 (紙の大きさ・余白・文字の大きさ・倍率・音符と段の間隔)。項目の意味は `src/Score/Print.purs` の `Layout` に書いてある |
| `src/Songs/renamed.json` | 曲名を直した曲の、前の名前と今の名前。保存済みの曲リストを読むときに使う |
| `src/Score/sheet.tex` | TeX 出力のひな形 (前書きと、曲の値が入る場所) |
| `src/UiText.json` | 画面に出す文字列 (ボタンの説明・確認の文・エラー文など) と、波形・音色の系統・ドラム・調の名前の表。`src/UiText.purs` はここから作る (コミットしない) |
| `src/Util.purs` / `.js` | 共有の補助 (数値の書式・音名・トラックの色・楽譜エディタとアプリ本体の窓口など) |
| `src/Web/Dom.purs` / `.js` | DOM と Canvas 2D への薄い接続 (FFI。1 つの API を呼ぶだけで、判断や計算は PureScript 側) |
| `spago.yaml` / `package.json` | PureScript (spago) と npm の設定 |
| `icons/` | ファビコン (`favicon.svg` と 16・32・180px の PNG) |
| `tools/make-icons.js` | 上の PNG を作る開発用スクリプト (Playwright を使う) |
| `tools/merge_movements.mjs` | 楽章ごとに分かれた曲を 1 曲につなぎ、楽章の頭に区切り (`#section`) を付ける |
| `tools/simplify_tempo.mjs` | 演奏を記録した MIDI から作った曲の、細かく刻まれたテンポ変更をまとめる。音の時刻のずれは既定で 0.03 秒以内 (`node tools/simplify_tempo.mjs [--tolerance 秒] songs/曲.mml …`。1 曲に 1 回だけ使う) |
| `tools/gen_data.mjs` | `src/Songs/`・`src/Icons.json`・`src/Presets.json`・`src/Instruments.json`・`src/Score/sheet.tex`・`src/UiText.json` を、ビルドのときにアプリに取り込める形にまとめる |

## 内蔵曲・音色・表示文字列・色・アイコンの直し方

| 直すもの | 場所 | 反映のしかた |
|---|---|---|
| 内蔵曲 | `src/Songs/*.mml`。曲を足すときは `.mml` を置き、`src/Songs/index.json` に 1 行足す (`group`・`name`・`file`・`reading`・`composer`) | `npm run build`、続けて `npm run test:update` (曲の長さ `seconds` が一覧に書かれる) と、もう一度 `npm run build` |
| プリセット音色 | `src/Presets.json` (項目は下の表)。「音色編集」の「JSON 書き出し」と同じ形式なので、アプリで作った音色のファイル (`fm-bank.json`) で置き換えてもよい | `npm run build` (値が範囲の外だと、ビルドがそこで止まる) |
| 表示文字列 | `src/UiText.json` (画面ごとに分けてある。`{name}` のような部分には値が入る)。`index.html` に書いてある見出し・ボタン・ヘルプの文は `index.html` を直接直す | `npm run build` (キーや `{…}` の名前を書き間違えると、ビルドがそこで止まる)。`index.html` は再読み込みするだけ |
| 色 | `css/style.css` の先頭の CSS 変数 | 再読み込みするだけ (ビルド不要) |
| 音色の項目の範囲 / PC キーの割り当て | `src/Params.json` / `src/Keys.json` (キーは `KeyboardEvent.code` の名前) | `npm run build` |
| 楽器のアイコン | `src/Icons.json` の `icons` (48×48 の枠の SVG パスを、書いた順に重ねて描く) | `npm run build` |
| 釦のアイコン | `src/Icons.json` の `ui` (`size` は枠の一辺、`svg` は中身の図形。色は文字の色になる) | `npm run build` |
| 打楽器の対応・楽器名 | `src/Instruments.json` | `npm run build` (番号の重なりや範囲の外は、ビルドがそこで止まって知らせる) |
| TeX のひな形 | `src/Score/sheet.tex` | `npm run build` |
| PDF の紙面 (余白・文字の大きさなど) | `src/Score/layout.json` | `npm run build` |
| 曲名を直したとき | `src/Songs/renamed.json` に前の名前と今の名前を足す (保存済みの曲リストから曲が消えないように) | `npm run build` |
| 曲名の読み・原題・作曲者・出典 | `tools/data/*.json` | 対応する `tools/make_*.py` を実行する (ビルド不要) |

内蔵曲・音色・表示文字列・アイコンはビルドのときに `dist/app.js` へ取り込むので、`index.html` を直接開いた場合も使えます。

### プリセット音色 (`src/Presets.json`) の項目

並び順が音色番号になります (`@0` から 178 個。数は変えられません)。
小数を使えるのは `lfo` の 3 項目と `pitch` の `time` だけで、ほかの数は整数です。

| 項目 | 範囲 | 意味 |
|---|---|---|
| `name` | 1〜24 文字 | 音色の名前 |
| `alg` / `fb` | 0〜7 / 0〜7 | アルゴリズム (オペレータのつなぎ方) / OP1 のフィードバック |
| `lfo` | `freq` 0〜20、`pmd` 0〜100、`amd` 0〜24 | LFO の周波数 (Hz)、ビブラートの深さ (cent)、トレモロの深さ (dB) |
| `pitch` | `start` -48〜48、`time` 0.005〜1 | 発音直後の音程のずれ (半音) と、ずれが約 1/3 に戻るまでの時間 (秒) |
| `ops` | 4 つ | OP1〜OP4。それぞれに次の項目を書く |
| `ar` `dr` `sr` / `rr` | 0〜31 / 0〜15 | アタック・ディケイ・サスティン / リリースの速さ (大きいほど速い。`ar` が 0 だと発音せず、`sr` が 0 だと減衰しない) |
| `sl` / `tl` | 0〜15 / 0〜127 | サスティンレベル / 出力の減衰 (どちらも 0 が最も大きい音) |
| `ks` | 0〜3 | キースケール (高い音ほどエンベロープを速くする度合い) |
| `mul` / `dt` | 0〜15 / -7〜7 | 周波数の倍率 (0 は 0.5 倍。ノイズ波形では明るさ) / デチューン |
| `am` | true / false | LFO のトレモロを掛けるか |
| `wave` | 0〜5 | 波形: 0 サイン、1 ハーフサイン、2 絶対値サイン、3 矩形、4 ノコギリ、5 ノイズ |
| `gm` | 0〜127 | 拡張音色 (`@128`〜`@159`) だけ。MIDI に書き出すときの楽器番号 (0 から数える) |
| `note` / `pan` | 0〜127 / 0〜127 | ドラム (`@160`〜`@177`) だけ。鳴らす音程 (ノート番号) / 定位 (64 が中央) |

音色を編集したことのあるブラウザでは、そのブラウザに保存した音色が優先されます。直したプリセットに切り替えるには、「音色編集」の「全て初期化」を押します (自分で作った音色も消えるので、残したいときは先に「JSON 書き出し」で保存します)。

## Acid Jazz のオリジナル曲 (`songs/aj-*.mml`)

収録曲の画面の「オリジナル・テスト」の「Acid Jazz」タブの 50 曲は、このアプリ用に作ったオリジナル曲です。
コード進行・メロディ・編成は `tools/acid_jazz_songs.mjs` に書いてあり、伴奏 (和音・ベース・ギター・管の合いの手・ドラム)、
ハモり、ソロは `tools/compose_acid_jazz.mjs` が組み立てます。直したら次のように作り直します (ビルドは不要です)。

```sh
node tools/compose_acid_jazz.mjs   # songs/aj-*.mml と songs/index.json、CREDITS.md を書き直す
```

`.mml` を直接直した場合は、このスクリプトを実行すると上書きされます。

## 全曲版の曲 (`songs/`)

取り込んだ曲の出典・権利は [CREDITS.md](CREDITS.md) にまとめています (画面の「曲の出典」ボタンでも見られます)。
`node tools/midi_to_mml.mjs` で曲を追加すると、最後に `tools/make_credits.py` が走り、CREDITS.md と画面の曲数が自動で更新されます
(MML の先頭コメント「(… より)」から出典を判定します。手で MML を足したときは `python3 tools/make_credits.py` を実行します)。

バッハのコラール 189 曲・平均律前奏曲、ベートーヴェン・モーツァルト・ハイドンの弦楽四重奏曲などを、
[music21](https://github.com/cuthbertLab/music21) に同梱の楽譜データ (コーパス) から変換して入れています。
music21 は「各曲は米国で著作権が切れているか、利用を許諾されたもの」としています (商用利用に制限のある符号化が含まれる場合があります。
詳しくは music21 の `corpus/license.txt` を参照)。

作り直すには (music21 が必要):

```sh
pip install music21
python3 tools/corpus_to_midi.py /tmp/mid          # コーパス → MIDI
npm run build
node tools/midi_to_mml.mjs /tmp/mid/manifest.json /tmp/mid songs --reset --credit "music21 コーパスより"   # MIDI → MML と songs/index.json
node tools/compose_acid_jazz.mjs                  # --reset で消えた Acid Jazz の曲を一覧に戻す
```

### Mutopia Project の曲

バッハのインヴェンション 15 曲 (BWV 772–786)、シンフォニア 15 曲 (BWV 787–801)、平均律クラヴィーア曲集 (第 1 巻・第 2 巻のうち Mutopia にある 36 曲)
は、[Mutopia Project](https://www.mutopiaproject.org/) の MIDI から変換しています (パブリックドメイン)。
平均律は Mutopia に揃っていない曲は入っていません。追加するには MIDI を取得して一覧 JSON を作り、
`node tools/midi_to_mml.mjs list.json <MIDI のディレクトリ> songs --credit "Mutopia Project より"` を実行します (`index.json` に追記します。`--reset` を付けると作り直します)。
曲の長さ (`seconds`) は、曲を足した後に `npm run test:update` で書きます。

シンフォニア 15 曲は、各パートを平均音高の高い順に右から左へ振り分けた「定位つき」版も別の曲として入れています
(元の MML は変更していません。`songs/bach-bwv787-pan.mml` のように `-pan` が付きます)。

`songs/` の曲は `fetch` で読み込むため、`index.html` をファイルとして直接開いた場合は一覧に出ません (サーバー経由か GitHub Pages で使います)。
