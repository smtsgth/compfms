-- | 楽譜エディタの状態・定数・座標の計算などの共通部分
module Score.Editor.Base where

import Prelude

import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as N
import Data.Set as Set
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Effect.Ref as Ref
import Mml as Mml
import Presets (drumOf, instruments)
import Score.Model as SM
import Score.Model (Part, SNote, Score)
import Util (AppApi, at, cssVar, divF, memoArray, modP, toN, truncI)
import Web.Dom as D

-- | 1 四分音符のティック数 (Number 版)
tpq :: Number
tpq = toN Mml.tpq

-- | 全音符の長さ (ティック)
whole :: Number
whole = Mml.whole

-- | 入力の最初の音長 (8 分音符)
eighth :: Number
eighth = whole / 8.0

-- | 五線の間隔
ls :: Number
ls = 7.0

-- | 五線の本数と、第 1 線から第 5 線までの高さ
staffLines :: Int
staffLines = 5

-- | 五線の高さ (px)
staffSpan :: Number
staffSpan = toN (staffLines - 1) * ls

-- | 第 n 線の五線上の位置 (第 1 線 = 0、線と間で 1 ずつ)
linePos :: Int -> Int
linePos n = (n - 1) * 2

-- | 中央の線 (第 3 線) と一番上の線の位置
midLine :: Int
midLine = linePos 3

-- | 一番上の線 (第 5 線) の五線上の位置
topLine :: Int
topLine = linePos staffLines

-- | 1 パートの高さ
staffH :: Number
staffH = 104.0

-- | 行の上端から第 5 線まで (上にパート名を出す)
staffTop :: Number
staffTop = 42.0

-- | 上の小節番号の帯
header :: Number
header = 28.0

-- | 拍の位置から符頭までのずれ
headOff :: Number
headOff = 11.0

-- | 2 度でぶつかる符頭を符尾の反対側へずらす幅 (符頭の幅)
headShift :: Number
headShift = 8.6

-- | 左の帯の配置 (px): 五線の左端、音部記号・調号の書き始め、調号 1 つ分の幅
staffLeft :: Number
staffLeft = 6.0

-- | 音部記号の左端
clefX :: Number
clefX = 9.0

-- | 調号の最初の記号の左端
keySigX :: Number
keySigX = 32.0

-- | 調号の記号 1 つ分の幅
keySigStep :: Number
keySigStep = 6.6

-- | 拍子記号の中心の x。調号が多いほど右へずれる
meterX :: Int -> Number
meterX accs = if accs == 0 then 44.0 else keySigX + 15.0 + toN accs * keySigStep

-- 色は css/style.css の変数から読む (色を変えるときは CSS を直す)
-- 楽譜・帯
colLine = cssVar "--score-line" :: String
colLinePast = cssVar "--score-line-past" :: String
colBar = cssVar "--score-bar" :: String
colNote = cssVar "--score-note" :: String
colOther = cssVar "--score-other" :: String
colSel = cssVar "--score-sel" :: String
colSelBg = cssVar "--score-sel-bg" :: String
colCursor = cssVar "--score-cursor" :: String
colCursorBg = cssVar "--score-cursor-bg" :: String
colCurRow = cssVar "--score-cur-row" :: String
colGhost = cssVar "--score-ghost" :: String
colRest = cssVar "--score-rest" :: String
colBg = cssVar "--score-bg" :: String
colRowSep = cssVar "--score-row-sep" :: String
colBand = cssVar "--score-band" :: String
colBandLine = cssVar "--score-band-line" :: String
colBarNum = cssVar "--score-bar-num" :: String
colBarNumPast = cssVar "--score-bar-num-past" :: String
colGutter = cssVar "--score-gutter" :: String
-- パートの見出し
colLabelBg = cssVar "--score-label-bg" :: String
colLabelBgCur = cssVar "--score-label-bg-cur" :: String
colLabelEdge = cssVar "--score-label-edge" :: String
colLabelEdgeCur = cssVar "--score-label-edge-cur" :: String
colChipText = cssVar "--chip-text" :: String
colLabelText = cssVar "--score-label-text" :: String
-- ミニマップ
colMapBar = cssVar "--map-bar" :: String
colMapBarMajor = cssVar "--map-bar-major" :: String
colMapStripe = cssVar "--map-stripe" :: String
colMapSep = cssVar "--map-sep" :: String
colMapNameBg = cssVar "--map-name-bg" :: String
colMapName = cssVar "--map-name" :: String
colMapShade = cssVar "--map-shade" :: String
colMapCur = cssVar "--map-cur" :: String

-- フォントの指定 (canvas の font)。引数は太さや大きさ ("bold 15px" など)
monoFont :: String -> String
monoFont size = size <> " ui-monospace, Consolas, monospace"

-- | 文字用のフォント (画面のほかの部分と同じ、OS の標準の書体)
uiFont :: String -> String
uiFont size = size <> " system-ui, sans-serif"

-- | 打楽器の五線上の位置の下端 (src/Instruments.json の "line" の最小)
drumPosMin :: Int
drumPosMin = foldl min 0 (map _.line instruments.drums)

-- | 打楽器の五線上の位置の上端
drumPosMax :: Int
drumPosMax = foldl max 0 (map _.line instruments.drums)

-- | 打楽器の五線上の位置 (ト音記号の第 1 線 = 0、1 つ上の間 = 1 …)
drumPosOf :: String -> Int
drumPosOf = maybe 0 _.line <<< drumOf

-- | 打楽器の符頭の形: "n" ふつうの黒丸、"x" ×印、"xo" 丸の付いた×印、"d" ひし形、"t" 三角
drumHeadOf :: String -> String
drumHeadOf = maybe "n" _.head <<< drumOf

-- | ドラム番号 → 打楽器用の 1 線譜の上の位置
drumPos :: Int -> Int
drumPos d = drumPosOf (Mml.drumChar d)

-- | 調号の位置 (ト音記号の五線上。ヘ音記号は 2 つ下)
sharpPos :: Array Int
sharpPos = [ 8, 5, 9, 6, 3, 7, 4 ]

-- | ♭ の調号を五線に書く位置 (si mi la re sol do fa の順)
flatPos :: Array Int
flatPos = [ 4, 7, 3, 6, 2, 5, 1 ]

-- | 楽譜エディタの編集の状態。
-- | score 楽譜、cur 編集中のパートの番号、cursor 入力位置 (ティック)、sel 選択中の音符の id、
-- | mode 操作のモード ("input" 入力 / "select" 選択)、baseLen 入力する基本の音長 (ティック。付点と 3 連符は含まない)、
-- | dotted 付点か、triplet 3 連符か、chordMode 和音入力か
type St =
  { score :: Score
  , cur :: Int
  , cursor :: Number
  , sel :: Set.Set Int
  , mode :: String
  , baseLen :: Number
  , dotted :: Boolean
  , triplet :: Boolean
  , chordMode :: Boolean
  }

-- | 「元に戻す」の履歴 1 件。値は書き換えずに作り直しているので、楽譜を丸ごと持っても、変わらない部分は共有される
type Snap = { score :: Score, cur :: Int, cursor :: Number }

-- | マウスの下に薄く出す、置く位置の予告。
-- | row パートの行、tick 時刻、value 音高 (リズムのパートではドラム番号)、join 今ある音に重ねて和音にするか
type Hover = { row :: Int, tick :: Number, value :: Int, join :: Boolean }

-- | 範囲選択の枠 (canvas の中の座標、px)。x0・y0 が押した位置、x1・y1 がいまの位置
type Rubber = { x0 :: Number, y0 :: Number, x1 :: Number, y1 :: Number }

-- | 音符のドラッグの状態。
-- | x0・y0・raw0 押した位置 (px とティック)、moved 動かし始めたか (わずかな動きは無視する)、
-- | fresh 置いた直後の音か (このときは音高だけを動かす)、undoPushed 「元に戻す」の履歴に積んだか、
-- | orig 動かす音符の元の位置 (いつも元の位置から計算するので、丸めの誤差がたまらない)、
-- | lastPreview 直前に試聴した音 (同じ音を何度も鳴らさないため)
type Drag =
  { x0 :: Number
  , y0 :: Number
  , raw0 :: Number
  , moved :: Boolean
  , fresh :: Boolean
  , undoPushed :: Boolean
  , orig :: Array { id :: Int, tick :: Number, note :: Int, drum :: Int, pos :: Int }
  , lastPreview :: Maybe Int
  }

-- | 押した位置。x・y canvas の中の座標 (px)、row パートの行 (どの行でもなければ -1)、rawTick 時刻 (格子に丸める前のティック)
type Loc = { x :: Number, y :: Number, row :: Int, rawTick :: Number }

-- | 指の操作の状態。
-- | mode "pending" (まだ決まらない) / "pan" (スクロール) / "drag" (音符を動かす) / "pinch" (拡大縮小)、
-- | id 指の番号、x0・y0 触れた位置、sl・st そのときのスクロール位置、loc 触れた所の楽譜の位置、
-- | d0・z0 ピンチを始めたときの指の間隔と拡大率
type Touch =
  { mode :: String, id :: Int, x0 :: Number, y0 :: Number, sl :: Number, st :: Number, loc :: Loc, d0 :: Number, z0 :: Number }

-- | 小地図 1 つ (下の横の図と、右の縦の図)。
-- | kind "h" 横 / "v" 縦、cv・ctx 見えている canvas、base・baseCtx 曲の中身だけを描いておく裏の canvas
-- | (スクロールでは、これを写して枠だけ描き直す)、dims 大きさと画面の倍率
type MapView =
  { kind :: String
  , cv :: D.Element
  , ctx :: D.Ctx
  , base :: D.Element
  , baseCtx :: D.Ctx
  , dims :: Ref.Ref { w :: Number, h :: Number, dpr :: Number }
  }

-- | 楽譜エディタの部品と状態。最初に 1 回だけ作り、各関数に渡す。
-- | 【楽譜】 api アプリ本体との窓口、st 編集の状態、undoStack・redoStack 元に戻す・やり直しの履歴、
-- |   clip コピーした音符 (rhythm リズムのパートのものか、notes 先頭を 0 とした音符、span 全体の長さ)、
-- |   nextId 次に作る音符の id、exportTimer MML への書き戻しを待つタイマー (0 は待ちなし)、
-- |   lastExported 最後に書き戻した (または読んだ) MML。MML 欄が手で書き換えられたかを見分ける
-- | 【表示】 canvas・ctx 楽譜を描く canvas、scroller スクロールする枠、inner その中身 (曲の長さに合わせた大きさ)、
-- |   ppt 1 ティックの幅 (px。拡大率)、viewW・viewH 見えている範囲の大きさ、dpr 画面の倍率、
-- |   playTick 再生中の位置 (止まっていれば Nothing)、playhead その位置の線、playArea 線を出す範囲、mapPlayhead 横の全体図の線、
-- |   renderQueued 次のフレームで描き直す予約をしたか (何度頼まれても 1 フレームに 1 回だけ描く)
-- | 【操作】 hover 置く位置の予告、rubber 範囲選択の枠、drag 音符のドラッグ、
-- |   touches 触れている指の位置 (番号ごと)、touch 指の操作の状態
-- | 【小地図】 maps 小地図、mapDirty 中身を描き直す必要があるか
type Env =
  { api :: AppApi
  , st :: Ref.Ref St
  , undoStack :: Ref.Ref (Array Snap)
  , redoStack :: Ref.Ref (Array Snap)
  , clip :: Ref.Ref (Maybe { rhythm :: Boolean, notes :: Array SNote, span :: Number })
  , nextId :: Ref.Ref Int
  , exportTimer :: Ref.Ref Int
  , lastExported :: Ref.Ref String
  -- MML の音符が多すぎて楽譜にしていない (編集と MML への書き戻しを止める)
  , locked :: Ref.Ref Boolean
  , canvas :: D.Element
  , ctx :: D.Ctx
  , playArea :: D.Element
  , playhead :: D.Element
  , mapPlayhead :: D.Element
  , scroller :: D.Element
  , inner :: D.Element
  , ppt :: Ref.Ref Number
  , viewW :: Ref.Ref Number
  , viewH :: Ref.Ref Number
  , dpr :: Ref.Ref Number
  , hover :: Ref.Ref (Maybe Hover)
  , rubber :: Ref.Ref (Maybe Rubber)
  , playTick :: Ref.Ref (Maybe Number)
  , renderQueued :: Ref.Ref Boolean
  , drag :: Ref.Ref (Maybe Drag)
  -- 楽譜をつかんで左右に送っている途中 (押した位置と、そのときのスクロール位置。moved は動かしたか)
  , pan :: Ref.Ref (Maybe { x0 :: Number, left :: Number, moved :: Boolean })
  , touches :: Ref.Ref (Map.Map Int { x :: Number, y :: Number })
  , touch :: Ref.Ref (Maybe Touch)
  , maps :: Ref.Ref (Array MapView)
  , mapDirty :: Ref.Ref Boolean
  }

-- | 1 小節の長さ (ティック)
barTicks :: Score -> Number
barTicks s = SM.barTicksOf s.meter

-- | 楽譜の調号 (♯ の数。未設定は 0)
curKeyOf :: Score -> Int
curKeyOf s = fromMaybe 0 s.key

-- | 曲の中で一番記号の多い調号。左の帯の幅は、区切りで調が変わっても動かないように、これに合わせる
widestKey :: Score -> Int
widestKey s = A.foldl (\m x -> if abs x.key > abs m then x.key else m) (curKeyOf s) s.sections
  where
  abs k = if k < 0 then -k else k

-- | いま選んでいる入力の音長 (ティック)。付点なら 1.5 倍、3 連符なら 2/3 倍にする
curLen :: St -> Number
curLen st =
  let
    t1 = if st.dotted then st.baseLen * 1.5 else st.baseLen
    t2 = if st.triplet then (t1 * 2.0) / 3.0 else t1
  in
    max 1.0 (N.round t2)

-- | リズムでないパート (メロディのパート) の数
melodicCount :: Score -> Int
melodicCount s = A.length (A.filter (not <<< _.rhythm) s.parts)

-- | 曲の終わりの時刻 (楽譜の終端と、最後の音符の終わりのうち遅い方)
songEnd :: Score -> Number
songEnd s = max s.endTick (SM.notesEnd s.parts)

-- | いま選んでいるパート (範囲外なら仮のパート)
curPart :: St -> Part
curPart st = fromMaybe (SM.newPart "A" false 0) (A.index st.score.parts st.cur)

-- | 今のパートを書き換える
modifyPart :: (Part -> Part) -> St -> St
modifyPart f st = st { score = st.score { parts = fromMaybe st.score.parts (A.modifyAt st.cur f st.score.parts) } }

-- | 選択中の音符 (いまのパートの中で)
selected :: St -> Array SNote
selected st = A.filter (\n -> Set.member n.id st.sel) (curPart st).notes

-- | カーソルが楽譜の終端を越えたら、終端を小節の区切りまで延ばす
extendEnd :: St -> St
extendEnd st =
  if st.cursor > st.score.endTick then st { score = st.score { endTick = SM.barCeil st.score st.cursor } } else st

-- | ベースの音色の系統 (GM の 32〜39)
bassFirst :: Int
bassFirst = 32

-- | ベースの系統の終わりの次の番号
bassEnd :: Int
bassEnd = 40

-- | 自動の音部記号: 音の高さの中央値がこれ (A3) より低ければヘ音記号
clefSplit :: Int
clefSplit = 57

-- | パートの音部記号を決める。リズムは打楽器記号、指定があればそれ。
-- | 自動のときは、音がなければ音色 (ベースの系統ならヘ音記号) で、あれば音高の中央値 (clefSplit) で決める
clefOf :: Part -> String
clefOf p
  | p.rhythm = "perc"
  | p.clef == "treble" || p.clef == "bass" = p.clef
  | A.null p.notes = if p.patch >= bassFirst && p.patch < bassEnd then "bass" else "treble"
  | otherwise = if medianNote p.notes < clefSplit then "bass" else "treble"

-- | 音の高さの中央値。並べ替えが要るので、音符の配列ごとに覚えておく (描くたびに何度も使うため)
medianNote :: Array SNote -> Int
medianNote = memoArray \notes -> let arr = A.sort (map _.note notes) in at 0 (A.length arr / 2) arr

-- | 第 1 線の音 (全音階番号): G2 / E4
clefRef :: String -> Int
clefRef c = if c == "bass" then 18 else 30

-- | 全音階番号 → 変化記号の付かない音 (白鍵) のノート番号
naturalOf :: Int -> Int
naturalOf d = Mml.noteOfC (divF d 7) + at 0 (modP d 7) SM.naturalPC

-- | 全音階番号 d の音を、調号どおりの高さにする
keyedOf :: Int -> Int -> Int
keyedOf k d = naturalOf d + at 0 (modP d 7) (SM.keyAccs k)

-- | 音符の五線上の位置 (第 1 線を 0 として、線・間ごとに 1 ずつ)。ドラムは打楽器用の位置、それ以外は音の綴り (調号 k による) と音部記号から計算する
posOfNote :: Int -> Part -> SNote -> Int
posOfNote k p n = if p.rhythm then drumPos n.drum else (SM.spell n.note k).d - clefRef (clefOf p)

-- | 五線の左端から最初の音符までの余白 (px)。音部記号と調号 (数が多いほど広い) の分
gutterOf :: Int -> Number
gutterOf k = meterX (if k < 0 then -k else k) + 13.0

-- | 描画・位置計算に使う今の見え方
-- | (x は、ティック → x 座標。画面では一定の幅で並べるが、印刷用の楽譜では音の数に合わせて幅を変える)
type View = { x :: Number -> Number, sl :: Number, sTop :: Number, gutter :: Number, ppt :: Number, w :: Number, h :: Number, dpr :: Number }

-- | いまの見え方 (スクロール・拡大・幅・余白) をまとめて読む。描画や座標の計算はこれを使う
getView :: Env -> Effect View
getView env = do
  st <- Ref.read env.st
  sl <- D.scrollLeft env.scroller
  sTop <- D.scrollTop env.scroller
  ppt <- Ref.read env.ppt
  w <- Ref.read env.viewW
  h <- Ref.read env.viewH
  dpr <- Ref.read env.dpr
  let gutter = gutterOf (widestKey st.score)
  pure { x: \tick -> gutter + tick * ppt - sl, sl, sTop, gutter, ppt, w, h, dpr }

-- | ティック → 画面の x 座標
xOf :: View -> Number -> Number
xOf v tick = v.x tick

-- | パート (行) の上端の y 座標
rowTop :: View -> Int -> Number
rowTop v row = header + toN row * staffH - v.sTop

-- | 行の五線の一番下の線の y 座標
staffBottom :: View -> Int -> Number
staffBottom v row = rowTop v row + staffTop + staffSpan

-- | 行の五線上の位置 → 画面の y 座標 (位置 1 つで線間の半分だけ動く)
yOfPos :: View -> Int -> Int -> Number
yOfPos v row pos = staffBottom v row - toN pos * (ls / 2.0)

-- 調号に合わせた音名 (例: B♭4)
noteLabel :: Int -> Int -> String
noteLabel k midi =
  let sp = SM.spell midi k
  in SCU.slice (modP sp.d 7) (modP sp.d 7 + 1) "CDEFGAB" <> (if sp.acc > 0 then "♯" else if sp.acc < 0 then "♭" else "") <> show (divF sp.d 7)

-- | 音符 1 つの形。ticks 長さ、typ 何分音符か (1・2・4・8 …)、dots 付点の数、tri 3 連符か
type Shape = { ticks :: Number, typ :: Int, dots :: Int, tri :: Boolean }

-- | 音符の形の一覧 (全音符〜64 分音符、付点、3 連符)。長さ (ティック)・音価・付点の数・3 連符かを持つ
shapes :: Array Shape
shapes = A.concatMap
  ( \typ ->
      let t = whole / toN typ
      in [ { ticks: t, typ, dots: 0, tri: false } ]
        <> (if typ <= 32 then [ { ticks: t * 1.5, typ, dots: 1, tri: false } ] else [])
        <> (if typ >= 2 && typ <= 32 then [ { ticks: (t * 2.0) / 3.0, typ, dots: 0, tri: true } ] else [])
  )
  Mml.noteValues

-- | 3 連符を除いた形を長い順に並べたもの (長さを分割するとき、長い方から切り出す)
shapeGreedy :: Array Shape
shapeGreedy = A.reverse (A.sortWith _.ticks (A.filter (not <<< _.tri) shapes))

-- | 長さがちょうど 1 つの形で表せるなら、その形
shapeExact :: Number -> Maybe Shape
shapeExact t = A.find (\s -> s.ticks == t) shapes

-- | 一番短い形 (64 分音符、3 ティック)。分割した端数がこれより短いときの代わり
shape3 :: Shape
shape3 = { ticks: whole / 64.0, typ: 64, dots: 0, tri: false }

-- | 1 つの長さを分けて書くときの、形の数の上限
maxPieces :: Int
maxPieces = 6

-- | 音長 (tick) を音符の形に分解
shapesOf :: Number -> Array Shape
shapesOf ticks = case shapeExact ticks of
  Just s -> [ s ]
  Nothing ->
    let
      go rem out
        | rem >= shape3.ticks && A.length out < maxPieces = case A.find (\g -> g.ticks <= rem) shapeGreedy of
            Just s -> go (rem - s.ticks) (A.snoc out s)
            Nothing -> out
        | otherwise = out
      r = go ticks []
    in
      if A.null r then [ shape3 ] else r

-- | 整数の 2 を底とする対数の切り捨て (符尾の数を求めるのに使う)
log2i :: Int -> Int
log2i n = if n <= 1 then 0 else 1 + log2i (n / 2)

-- | 画面の y 座標 → 行の五線上の位置 (クリック位置から音高を決める)
posAt :: View -> Int -> Number -> Int
posAt v row y = truncI (N.round ((staffBottom v row - y) / (ls / 2.0)))

-- | 条件を満たす最後の要素
findLast :: forall a. (a -> Boolean) -> Array a -> Maybe a
findLast f xs = A.find f (A.reverse xs)

-- ================================================================== 記号用フォント
-- | 楽譜の記号は SMuFL の Bravura から使う記号だけを取り出して埋め込んだもの (glyphs.txt。SIL OFL 1.1。読み込みは Base.js)。
-- | OS のフォントに頼ると、環境によって音部記号・臨時記号・休符の字形が変わってしまうため。
-- | 記号は SMuFL の符号位置で指定する。大きさはフォントサイズ = 五線の間隔 × 4。

-- | 記号のフォントを読み込む本体 (実体は Base.js)
foreign import loadGlyphFontImpl :: Effect Unit -> Effect Unit

-- | フォントを読み込む。読み込めたら onLoaded を呼ぶ (再描画のため)
loadGlyphFont :: Effect Unit -> Effect Unit
loadGlyphFont = loadGlyphFontImpl

-- | 記号用フォントの指定 (読み込み前は代わりのフォントで描かれる)
glyphFontSpec :: Number -> String
glyphFontSpec space = show (space * 4.0) <> "px ScoreGlyphs, Bravura, \"Noto Music\", serif"

-- | これから音楽記号を書く設定にする (五線の間隔、横の基準 "left"・"center"・"right")。縦の基準は、記号の原点の決まり (SMuFL) に合わせる
useGlyphs :: D.Ctx -> Number -> String -> Effect Unit
useGlyphs c space align = do
  D.setFont c (glyphFontSpec space)
  D.setTextAlign c align
  D.setTextBaseline c "alphabetic"

-- | ト音記号 (SMuFL の文字。音楽記号用フォント ScoreGlyphs の U+E050)
gClef :: String
gClef = "\xE050"

-- | ヘ音記号 (U+E062)
fClef :: String
fClef = "\xE062"

-- | ♭ (U+E260)
flatG :: String
flatG = "\xE260"

-- | ♮ (U+E261)
naturalG :: String
naturalG = "\xE261"

-- | ♯ (U+E262)
sharpG :: String
sharpG = "\xE262"

-- | 全音符の符頭 (U+E0A2)
headWhole :: String
headWhole = "\xE0A2"

-- | 2 分音符の符頭 (白抜き。U+E0A3)
headHalf :: String
headHalf = "\xE0A3"

-- | 4 分音符以下の符頭 (黒。U+E0A4)
headBlack :: String
headBlack = "\xE0A4"

-- | 休符 (typ は 1, 2, 4, 8, 16, 32, 64)
restG :: Int -> String
restG typ = case typ of
  1 -> "\xE4E3"
  2 -> "\xE4E4"
  4 -> "\xE4E5"
  8 -> "\xE4E6"
  16 -> "\xE4E7"
  32 -> "\xE4E8"
  _ -> "\xE4E9"

-- | 符尾 (typ は 8, 16, 32, 64。up は符幹が上向き)
flagG :: Int -> Boolean -> String
flagG typ up = case typ of
  8 -> if up then "\xE240" else "\xE241"
  16 -> if up then "\xE242" else "\xE243"
  32 -> if up then "\xE244" else "\xE245"
  _ -> if up then "\xE246" else "\xE247"

-- | 拍子記号の数字
digitsG :: Int -> String
digitsG n = go n ""
  where
  -- 下の桁から順に、文字列の前へ足していく (12 → "2" → "12")
  go k acc
    | k < 10 = glyph k <> acc
    | otherwise = go (k / 10) (glyph (k `mod` 10) <> acc)
  -- 数字 1 つの字形。音楽記号の文字の規格 (SMuFL) で、拍子の数字は U+E080 から順に並ぶ
  glyph d = case d of
    0 -> "\xE080"
    1 -> "\xE081"
    2 -> "\xE082"
    3 -> "\xE083"
    4 -> "\xE084"
    5 -> "\xE085"
    6 -> "\xE086"
    7 -> "\xE087"
    8 -> "\xE088"
    _ -> "\xE089"
