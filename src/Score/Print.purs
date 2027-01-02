-- | 印刷用の楽譜 (PDF と TeX) と、ファイルをまとめる ZIP の書き出し。
-- |
-- | PDF の作り方 (sheetPdf)
-- |   1. barOf        小節ごとに、各パートの描く要素 (音符・休符) と、必要な幅・上下の広がりを調べる
-- |   2. arrange      幅に入るだけの小節を 1 段にまとめ、段を A4 のページに積む。入りきらなければ全体を縮める
-- |   3. drawSheet    楽譜エディタと同じ描画 (Score.Editor.Draw) を、PDF を書く描画先 (Print.js) に向けて呼ぶ
-- | 描画を共有しているので、音符の形・連桁・タイ・臨時記号の付け方は、画面の楽譜と同じになる。
-- | 画面との違いは音の並べ方で、画面は時間に比例、印刷用は音の数に合わせた幅にする (View の x を差し替える)。
-- |
-- | TeX の作り方 (sheetTex)
-- |   同じ描く要素を、MusiXTeX の命令 (\qu = 上向きの 4 分音符 など) の並びに書き直す。割り付けは TeX が行う。
-- |
-- | どちらも、1 つのパートで音が重なるときは後の音を省く、という画面の楽譜の決まりに従う
module Score.Print (Sheet, sheetPdf, sheetTex, zipFiles, entryName) where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, for_, maximum, sum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as N
import Data.Set as Set
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.Tuple (Tuple(..), snd)
import Effect (Effect)
import Mml as Mml
import Score.Editor.Base (Shape, St, View, clefOf, curKeyOf, eighth, headBlack, header, headOff, keySigStep, keySigX, ls, meterX, midLine, shapesOf, songEnd, staffLines, staffSpan, staffTop, tpq, uiFont, useGlyphs)
import Score.Editor.Draw (Item, beamGroups, drawClefKey, drawItems, drawMeter, drumItems, headShifts, itemUp, lowerBound, melodyItems)
import Score.Model as SM
import UiText as Txt
import Util (at, clampN, fmtNum, toFixed, toN)
import Web.Dom as D

-- | 楽譜 1 曲分: 曲名、作曲者 (分からなければ空)、楽譜、音色番号 → 音色の名前
type Sheet = { title :: String, composer :: String, score :: SM.Score, patchName :: Int -> String }

-- | PDF を作る。draw は、渡された描画先に全部のページを描く。できた PDF は onDone に渡す (圧縮を待つので後から届く)
foreign import makePdfImpl :: { title :: String, composer :: String, width :: Number, height :: Number } -> (D.Ctx -> Effect Unit) -> (D.Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

-- | 描画先に、新しいページを足す (続きはそのページに描かれる)
foreign import newPage :: D.Ctx -> Effect Unit

-- | TeX の文書を作る。ひな形 (src/Score/sheet.tex) の {{名前}} を、その名前の値に置き換える。
-- | 2 つ目の引数は、ロシア語のための設定 (ひな形の {{#russian}} の部分) を入れるか
foreign import texDocument :: forall values. Record values -> Boolean -> String

-- | 曲名を ZIP の中のファイル名にする (長さを抑え、NUL を除く)
foreign import entryName :: String -> String
-- | ファイルを ZIP にまとめる (compress は、中身を圧縮するか。WAV はほとんど縮まないので圧縮しない)
foreign import zipImpl :: Array { name :: String, blob :: D.Blob } -> Boolean -> (D.Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

-- | ファイルを ZIP にまとめる
zipFiles :: Array { name :: String, blob :: D.Blob } -> Boolean -> (D.Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
zipFiles = zipImpl

-- ================================================================== 小節ごとの準備 (PDF と TeX で共通)

-- | 1 小節分: 始まりと終わりの時刻 (ティック) と、パートごとの描く要素
type Bar = { b0 :: Number, b1 :: Number, parts :: Array (Array Item) }

-- | 描画の関数に渡す編集状態。印刷では、選択や入力位置はどこにもない
printState :: SM.Score -> St
printState score =
  { score, cur: 0, cursor: 0.0, sel: Set.empty, mode: "select", baseLen: eighth, dotted: false, triplet: false, chordMode: false }

-- | 楽譜を小節に分け、各パートの描く要素を作る
barsOf :: SM.Score -> Array Bar
barsOf score = map one (A.range 0 (count - 1))
  where
  st = printState score
  count = SM.barAt score (max 0.0 (songEnd score - 1.0)) + 1
  -- 前の小節から続く音も拾えるように、一番長い音の分だけ前から探す
  parts = score.parts <#> \p -> { p, longest: fromMaybe 0.0 (maximum (map _.len p.notes)) }
  one i =
    let
      b0 = SM.barStart score i
      b1 = SM.barStart score (i + 1)
      -- この小節の拍子と調 (区切りで変わる)
      local = SM.localAt b0 score
      here = st { score = local }
      -- この小節で鳴っている音を集めて、画面の楽譜と同じ方法で描く要素にする
      items { p, longest } =
        let
          from = lowerBound p.notes (b0 - longest)
          inBar = A.filter (\n -> n.tick + n.len > b0) (A.takeWhile (\n -> n.tick < b1) (A.drop from p.notes))
        in
          if p.rhythm then drumItems here p inBar b0 b1 true else melodyItems here (curKeyOf local) p inBar b0 b1 true
    in
      { b0, b1, parts: map items parts }

-- | 休みだけの小節か (パートの 1 小節分の要素を見る)
isEmptyBar :: Array Item -> Boolean
isEmptyBar = A.all _.rest

-- | 楽譜に書くテンポ。演奏の揺れを写した曲では 1 小節に何度も変わるので、
-- | 1 小節に 1 つまで、前に書いたものから tempoStep (割合) 以上変わったときだけ書く
tempoMarks :: SM.Score -> Array Mml.Tempo
tempoMarks score = (foldl step { last: Nothing, out: [] } (A.sortWith _.tick score.tempos)).out
  where
  step acc t = case acc.last of
    Just l | SM.barAt score l.tick == SM.barAt score t.tick || N.abs (t.bpm - l.bpm) < l.bpm * tempoStep -> acc
    _ -> { last: Just t, out: A.snoc acc.out t }

-- | 前に書いたテンポからの変化がこの割合より小さければ、テンポを書かない (rit. などの細かい変化で、楽譜が埋まらないように)
tempoStep :: Number
tempoStep = 0.03

-- | テンポの値の書き方 (小数は 1 桁まで)
bpmText :: Number -> String
bpmText bpm = fmtNum (N.round (bpm * 10.0) / 10.0)

-- | パートの名前 (リズムのパートは「ドラム」)
partName :: Sheet -> SM.Part -> String
partName sheet p = if p.rhythm then Txt.score.drumPartLabel else sheet.patchName p.patch

-- ================================================================== PDF: 割り付け
-- 長さの単位: 紙の上は pt (1/72 インチ)、楽譜の中は画面の楽譜と同じ px (五線の間隔 ls = 7 px)。scale は px → pt の倍率

-- | 紙面の設定 (src/Score/layout.json)。単位は、page・title・composer・pageNumber が pt、ほかは px。
-- |   page         紙の大きさ、四辺の余白、最初のページの曲名と作曲者の分の高さ
-- |   title ほか    文字の大きさと、上の余白からの位置
-- |   scales       使う倍率 (大きい順)。0.72 で五線の高さが約 7 mm。1 段がページに入るまで、順に下げる
-- |   startScales  パートの数がこれ以上なら、この倍率から始める (数の多い順に調べる)
-- |   partName     五線の左にパート名を書く幅。最初の段 (音色の名前) と、2 段目から (パートの文字だけ)
-- |   note         4 分音符の幅、いちばん短い音の幅、長さによる広がり方 (1 なら長さに比例、0 ならどれも同じ)
-- |   system       段の上に小節番号とテンポを書く高さ、段の間の空き、残りの高さを配るときの上限、
-- |                パートの間の空き、最後の段を広げる倍率の上限
-- |   tex          A4 で書くパートの数の上限 (超えたら A3) と、ふつうの大きさの五線で書く上限 (超えたら小さい五線)
type Layout =
  { page :: { width :: Number, height :: Number, margin :: Number, titleHeight :: Number }
  , title :: { size :: Number, y :: Number }
  , composer :: { size :: Number, y :: Number }
  , pageNumber :: { size :: Number }
  , scales :: Array Number
  , startScales :: Array { parts :: Int, scale :: Number }
  , partName :: { first :: Number, rest :: Number }
  , note :: { width :: Number, minWidth :: Number, growth :: Number }
  , system :: { head :: Number, gap :: Number, maxSpread :: Number, partGap :: Number, maxStretch :: Number }
  , tex :: { a4Parts :: Int, normalSizeParts :: Int }
  }

-- | 紙面の設定の値。形と範囲は、ビルドのときに tools/gen_data.mjs が確かめてある
foreign import layout :: Layout

-- | 余白を除いた紙の幅 (pt)
innerWidth :: Number
innerWidth = layout.page.width - layout.page.margin * 2.0

-- | 試す倍率。パートが多ければ、はじめから小さい方だけを試す
scalesFor :: Int -> Array Number
scalesFor parts = A.filter (_ <= start) layout.scales
  where
  start = maybe 1.0 _.scale (A.find (\s -> parts >= s.parts) layout.startScales)

-- | 五線の左にパート名を書く幅 (px)。パートが 1 つなら、2 段目からは何も書かない
nameWidth :: Int -> Boolean -> Number
nameWidth parts first
  | first = layout.partName.first
  | parts > 1 = layout.partName.rest
  | otherwise = 0.0

-- | 割り付けのための小節: 音の位置 (時刻と、小節の左端からの x) と、パートごとの五線の上下にはみ出す量 (px)
type Measured = { bar :: Bar, points :: Array { t :: Number, x :: Number }, width :: Number, up :: Array Number, down :: Array Number }

-- | 長さ len (ティック) の音符か休符に使う幅 (px)。長い音ほど広く、ただし長さに比例はさせない (印刷譜の慣例)
noteWidth :: Number -> Number
noteWidth len = max layout.note.minWidth (layout.note.width * N.pow (len / tpq) layout.note.growth)

-- | 和音の左に並ぶ臨時記号の幅 (px)
accWidth :: Item -> Number
accWidth it = 8.0 * toN (min 3 (A.length (A.filter (\h -> h.acc /= "") it.heads)))

-- | 小節の中の音の位置を決める。
-- | どのパートでも、となりの音との間が必要な幅 (need) を下回らないように、左から順に詰めて置く。
-- | pend は、パートごとの「次の音を置いてよい一番左の位置」
measure :: SM.Score -> Bar -> Measured
measure score bar = { bar, points: A.snoc r.points { t: bar.b1, x: width }, width, up: map (extent upOf) indexed, down: map (extent downOf) indexed }
  where
  indexed = A.zip score.parts bar.parts
  events = A.sortWith _.t (A.concat (A.mapWithIndex (\p items -> map (\e -> { t: e.t, need: e.need, p }) (partEvents items)) bar.parts))
  -- 小節の頭に臨時記号があれば、小節線との間を空ける
  lead = fromMaybe 0.0 (maximum (map (\items -> maybe 0.0 (\it -> max 0.0 (accWidth it - 3.0)) (A.head items)) bar.parts))
  r = foldl place { points: [], pend: Map.empty } (A.groupBy (\a b -> a.t == b.t) events)
  place acc g =
    let
      es = A.fromFoldable g
      t = maybe bar.b0 _.t (A.head es)
      x = foldl max (follow acc.points t) (A.mapMaybe (\e -> Map.lookup e.p acc.pend) es)
    in
      { points: A.snoc acc.points { t, x }, pend: foldl (\m e -> Map.insert e.p (x + e.need) m) acc.pend es }
  -- 別のパートの音どうしは、時刻の差の分だけ少し離す
  follow points t = maybe lead (\q -> q.x + min 12.0 ((t - q.t) * 0.3)) (A.last points)
  -- 符頭は時刻の位置から headOff だけ右に描くので、最後の音が小節線に近づきすぎないように、その分を足す
  width = foldl max (follow r.points bar.b1) (Map.values r.pend) + headOff - 2.0
  -- 1 つのパートの、音符と休符の始まりの時刻と、次の音までに必要な幅
  partEvents items = A.concat (A.mapWithIndex (event items) items)
  event items i it =
    let
      next = maybe 0.0 accWidth (A.index items (i + 1))
      restPieces = foldl (\acc sh -> { t: acc.t + sh.ticks, out: A.snoc acc.out { t: acc.t, need: noteWidth sh.ticks + next } }) { t: it.s, out: [] } (shapesOf (it.e - it.s))
    in
      if it.rest then restPieces.out
      else [ { t: it.t, need: noteWidth it.sh.ticks + next + (if it.sh.dots > 0 then 6.0 else 0.0) + (if hasSecond it then 8.0 else 0.0) + (if it.sh.typ >= 8 then 2.0 else 0.0) } ]
  hasSecond it = let ps = A.sort (map _.pos it.heads) in A.any identity (A.zipWith (\a b -> b - a == 1) ps (A.drop 1 ps))
  -- 五線からはみ出す量。符尾の向きは音の高さから見当をつける (低い音は上へ、高い音は下へ伸びる)
  extent f (Tuple p items) = foldl max minExtent (A.concatMap (\it -> map (\h -> f p.rhythm h.pos + (if it.sh.tri then 9.0 else 0.0)) it.heads) (A.filter (not <<< _.rest) items))
  upOf rhythm pos = toN pos * ls / 2.0 - staffSpan + (if rhythm || pos <= midLine + 3 then 4.0 * ls else 10.0)
  downOf rhythm pos = -(toN pos) * ls / 2.0 + (if not rhythm && pos >= midLine - 3 then 4.0 * ls else 10.0)

-- | 1 段: 並べる小節、出すパート (番号と、段の上端から五線の一番下の線までの距離)、段の高さ、左端から最初の小節までの幅
type System = { bars :: Array Measured, first :: Boolean, rows :: Array { part :: Int, y :: Number }, height :: Number, left :: Number }

-- | パートが五線の上下に使う高さの、最小の値 (px)。音がはみ出さなくても、これだけは空ける
minExtent :: Number
minExtent = 6.0

-- | 五線の上に空ける高さの、最小の値 (px)。段のいちばん上のパートの分で、小節番号との間を取るために広くする
minAboveTop :: Number
minAboveTop = 14.0

-- | 2 つ目からのパートの上に空ける高さの、最小の値 (px)
minAbove :: Number
minAbove = 10.0

-- | t が区切りの始まりか
isSectionHead :: SM.Score -> Number -> Boolean
isSectionHead score t = A.any (\x -> x.tick == t) score.sections

-- | 小節を段に分ける。width は段の幅 (px)
systemsOf :: SM.Score -> Number -> Array Measured -> Array System
systemsOf score width ms = map finish (foldl step [] ms)
  where
  -- 区切りの頭の小節は、新しい段にする
  step acc m = case A.unsnoc acc of
    Just { init, last } | not (isSectionHead score m.bar.b0) && last.used + m.width <= width - leftOf (A.null init) m.bar.b0 -> A.snoc init { bars: A.snoc last.bars m, used: last.used + m.width, first: last.first }
    _ -> A.snoc acc { bars: [ m ], used: m.width, first: A.null acc }
  accsAt t = let k = SM.keyAt score t in if k < 0 then -k else k
  -- 拍子記号は最初の段と区切りの段だけに書くので、ほかの段は五線の左の部分が短い
  leftOf first t = nameWidth (A.length score.parts) first
    + (if first || isSectionHead score t then meterX (accsAt t) + 13.0 else keySigX + toN (accsAt t) * keySigStep + 4.0)
  finish s =
    let
      all' = A.range 0 (A.length score.parts - 1)
      used = A.filter (\p -> A.any (\m -> not (isEmptyBar (at [] p m.bar.parts))) s.bars) all'
      -- 2 段目からは、その段でずっと休んでいるパートを省く (管弦楽の総譜の慣例)
      shown = if s.first || A.null used then (if s.first then all' else A.take 1 all') else used
      biggest f p = fromMaybe minExtent (maximum (map (\m -> at minExtent p (f m)) s.bars))
      -- 上のパートの下へのはみ出しと、このパートの上へのはみ出しがぶつからない所に置く
      place acc p =
        let
          top = A.null acc.rows
          y = acc.y + (if top then layout.system.head else layout.system.partGap) + max (if top then minAboveTop else minAbove) (acc.down + biggest _.up p) + staffSpan
        in { y, down: biggest _.down p, rows: A.snoc acc.rows { part: p, y } }
      r = foldl place { y: 0.0, down: 0.0, rows: [] } shown
    in
      { bars: s.bars, first: s.first, rows: r.rows, height: r.y + max minAbove r.down, left: leftOf s.first (maybe 0.0 _.bar.b0 (A.head s.bars)) }

-- | 割り付けの結果: 倍率と、ページごとの段 (ページの上の余白からの位置 y。単位は px)
type Pages = { scale :: Number, pages :: Array (Array { y :: Number, system :: System }) }

-- | 全部の段がページに入る、一番大きな倍率を選んで、段をページに分ける
arrange :: SM.Score -> Array Measured -> Pages
arrange score ms = go (scalesFor (A.length score.parts))
  where
  go scales = case A.uncons scales of
    Just { head, tail } ->
      let systems = systemsOf score (innerWidth / head) ms
      in if A.null tail || A.all (\s -> s.height <= roomOf head s.first) systems then { scale: head, pages: map (spread head) (foldl (stack head) [] systems) } else go tail
    Nothing -> { scale: 1.0, pages: [] }
  -- ページに入る高さ (px)。最初のページは曲名の分だけ低い
  roomOf scale first = (layout.page.height - layout.page.margin * 2.0 - (if first then layout.page.titleHeight else 0.0)) / scale
  stack scale pages s = case A.unsnoc pages of
    Just { init, last } | bottomOf last + layout.system.gap + s.height <= roomOf scale (A.null init) -> A.snoc init (A.snoc last { y: bottomOf last + layout.system.gap, system: s })
    _ -> A.snoc pages [ { y: 0.0, system: s } ]
  bottomOf page = maybe 0.0 (\q -> q.y + q.system.height) (A.last page)
  -- 残りの高さを段の間に配る。配りすぎて間延びしないように、上限を付ける (最後のページは詰めたまま余白を残すことが多い)
  spread scale page =
    let
      firstPage = A.any _.system.first page
      gap = clampN 0.0 layout.system.maxSpread ((roomOf scale firstPage - bottomOf page) / toN (max 1 (A.length page - 1)))
    in A.mapWithIndex (\i q -> q { y = q.y + gap * toN i }) page

-- ================================================================== PDF: 描画

-- | 楽譜を A4 の PDF にする
sheetPdf :: Sheet -> (D.Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
sheetPdf sheet = makePdfImpl { title: sheet.title, composer: sheet.composer, width: layout.page.width, height: layout.page.height } (drawSheet sheet)

-- | 全部のページを描く
drawSheet :: Sheet -> D.Ctx -> Effect Unit
drawSheet sheet c = forWithIndex_ placed.pages \i page -> do
  newPage c
  -- 最初のページの上に題名と作曲者、全ページの下にページ番号
  when (i == 0) do
    -- 長い題名は、紙の幅に収まるまで文字を小さくする
    D.setFont c ("bold " <> fmtNum layout.title.size <> "px serif")
    w <- D.measureText c sheet.title
    let size = layout.title.size * min 1.0 (innerWidth / max 1.0 w)
    text ("bold " <> toFixed 2 size <> "px serif") "center" sheet.title (paper.width / 2.0) (paper.margin + layout.title.y)
    text (fmtNum layout.composer.size <> "px serif") "right" sheet.composer (paper.width - paper.margin) (paper.margin + layout.composer.y)
  text (fmtNum layout.pageNumber.size <> "px serif") "center" (show (i + 1) <> " / " <> show (A.length placed.pages)) (paper.width / 2.0) (paper.height - paper.margin / 2.0)
  D.save c
  -- 余白の分だけ内側に移し、楽譜の大きさ (scale) に合わせてから、段を順に描く
  D.translate c paper.margin (paper.margin + (if i == 0 then paper.titleHeight else 0.0))
  D.scale c placed.scale placed.scale
  for_ page \{ y, system } -> do
    D.save c
    D.translate c 0.0 y
    drawSystem sheet c (innerWidth / placed.scale) lastBar system
    D.restore c
  D.restore c
  where
  bars = barsOf sheet.score
  lastBar = maybe 0.0 _.b0 (A.last bars)
  paper = layout.page
  placed = arrange sheet.score (map (measure sheet.score) bars)
  -- 書体とそろえ方を指定して文字を書く (題名・作曲者・ページ番号)
  text font align s x y = do
    D.setFont c font
    D.setTextAlign c align
    D.setTextBaseline c "alphabetic"
    D.fillText c s x y

-- | 1 段を描く。width は段の幅、lastBar は曲の最後の小節の始まり (終止線を引く)
drawSystem :: Sheet -> D.Ctx -> Number -> Number -> System -> Effect Unit
drawSystem sheet c width lastBar sys = do
  let
    score = sheet.score
    st = printState score
    -- この段の最初の小節の拍子と調
    t0 = maybe 0.0 _.bar.b0 (A.head sys.bars)
    local = SM.localAt t0 score
    parts = A.length score.parts
    names = nameWidth parts sys.first
    natural = sum (map _.width sys.bars)
    room = width - sys.left
    isLast = A.any (\m -> m.bar.b0 == lastBar) sys.bars
    -- 段の幅いっぱいに広げる。曲の最後の段が短いときは、広げすぎない
    stretch = if isLast then min layout.system.maxStretch (room / natural) else room / natural
    right = sys.left + natural * stretch
    placed = (foldl (\acc m -> { x: acc.x + m.width * stretch, out: A.snoc acc.out { m, x: acc.x } }) { x: sys.left, out: [] } sys.bars).out
    line x y w h = D.fillRect c x y w h
  -- 段の左端の縦線 (パートが 2 つ以上のとき、全部の五線をつなぐ)
  case A.head sys.rows, A.last sys.rows of
    Just top, Just bottom | A.length sys.rows > 1 -> line names (top.y - staffSpan) barLineW (bottom.y - top.y + staffSpan)
    _, _ -> pure unit
  for_ sys.rows \{ part, y } -> for_ (A.index score.parts part) \p -> do
    let clef = clefOf p
    for_ (A.range 0 (staffLines - 1)) \i -> line names (y - toN i * ls) (right - names) staffLineW
    drawPartName sheet c sys.first names y p
    D.save c
    D.translate c names 0.0
    drawClefKey c (curKeyOf local) clef y
    when (sys.first || isSectionHead score t0) $ drawMeter c local clef y
    D.restore c
    forWithIndex_ placed \i { m, x } -> do
      let
        lastInSystem = i == A.length placed - 1
        -- 小節線をまたぐタイは、次の小節が同じ段にあれば 1 本の弧でつなぐ (画面では、小節ごとに半分ずつ描く)
        join it = it
          { tieIn = it.tieIn && i == 0
          , tieTo = if it.tieOut && it.tieTo == Nothing && not lastInSystem then Just m.bar.b1 else it.tieTo
          }
        view = viewAt { x, stretch, y } m
      drawItems c (st { score = SM.localAt m.bar.b0 score }) view 0 (map join (at [] part m.bar.parts)) m.bar.b0 m.bar.b1 p.rhythm
      let xEnd = x + m.width * stretch
      if m.bar.b0 == lastBar then do
        -- 終止線 (細い線と太い線)
        line (xEnd - 5.0) (y - staffSpan) barLineW barLineH
        line (xEnd - 2.5) (y - staffSpan) 2.5 barLineH
      else line (xEnd - 0.5) (y - staffSpan) barLineW barLineH
  drawSystemMarks sheet c names stretch placed sys

-- | 段の上の文字: 最初の小節の番号 (最初の段は除く)、区切りの名前、テンポ。
-- | names は五線の左端の x、stretch は段の幅に合わせる横の倍率、placed はこの段の小節とその x
drawSystemMarks :: Sheet -> D.Ctx -> Number -> Number -> Array { m :: Measured, x :: Number } -> System -> Effect Unit
drawSystemMarks sheet c names stretch placed sys = do
  let
    score = sheet.score
    t0 = maybe 0.0 _.bar.b0 (A.head sys.bars)
    marks = tempoMarks score
  -- 段の上に、最初の小節の番号とテンポ
  for_ (A.head placed) \{ m } -> unless sys.first do
    D.setFont c (uiFont "9px")
    D.setTextAlign c "left"
    D.setTextBaseline c "alphabetic"
    D.fillText c (show (SM.barAt score m.bar.b0 + 1)) names aboveY
  -- 区切りの名前は、その段の上に書く
  for_ (A.find (\x -> x.tick == t0) score.sections) \x -> do
    D.setFont c (uiFont "bold 11px")
    D.setTextAlign c "left"
    D.setTextBaseline c "alphabetic"
    D.fillText c x.name sys.left (aboveY - 11.0)
  for_ placed \{ m, x } -> for_ (A.filter (\t -> t.tick >= m.bar.b0 && t.tick < m.bar.b1) marks) \t ->
    -- 段の先頭では、小節番号と重ならない所まで右に寄せる
    drawTempo c (max (names + 26.0) ((viewAt { x, stretch, y: 0.0 } m).x t.tick + 4.0)) aboveY t.bpm

-- | 五線の左のパート名。最初の段は文字と音色の名前、2 段目からは文字だけ (パートが 1 つなら書かない)。
-- | names は五線の左端の x、y は五線の一番下の線
drawPartName :: Sheet -> D.Ctx -> Boolean -> Number -> Number -> SM.Part -> Effect Unit
drawPartName sheet c first names y p = do
  let
    several = A.length sheet.score.parts > 1
    x = names - 6.0 -- 五線との間を少し空ける
    middle = y - staffSpan / 2.0
  D.setTextAlign c "right"
  D.setTextBaseline c "middle"
  if first then do
    D.setFont c (uiFont "bold 11px")
    when several $ D.fillText c p.name x (middle - 7.0)
    let label = partName sheet p
    -- 長い名前は、幅に収まる大きさまで縮める
    D.setFont c (uiFont "10px")
    w <- D.measureText c label
    D.setFont c (uiFont (fmtNum (min 10.0 (10.0 * (names - 8.0) / max 1.0 w)) <> "px"))
    D.fillText c label x (middle + (if several then 7.0 else 0.0))
  else when several do
    D.setFont c (uiFont "bold 10px")
    D.fillText c p.name x middle
  D.setTextAlign c "left"

-- | 五線の線の太さ (px)
staffLineW :: Number
staffLineW = 0.7

-- | 小節線の太さ
barLineW :: Number
barLineW = 1.0

-- | 小節線の長さ (一番下の線の太さまで届かせる)
barLineH :: Number
barLineH = staffSpan + staffLineW

-- | 段の上に書く小節番号とテンポの、文字の下端の高さ (段の上端から)
aboveY :: Number
aboveY = 9.0

-- | テンポ (♩ = 120)。♩ は、符頭の記号と線で描く
drawTempo :: D.Ctx -> Number -> Number -> Number -> Effect Unit
drawTempo c x y bpm = do
  useGlyphs c (ls * 0.7) "left"
  D.fillText c headBlack x (y - 2.0)
  D.fillRect c (x + 5.0) (y - 14.0) 0.8 12.0
  D.setFont c (uiFont "bold 9.5px")
  D.fillText c ("= " <> bpmText bpm) (x + 9.0) y

-- | 1 小節を、段の中の決まった位置に描くための座標の計算。
-- | 音符の描画は「画面の 1 行目」のつもりで呼び、その五線の一番下の線が y に来るように、縦のずれ (sTop) を決める
viewAt :: { x :: Number, stretch :: Number, y :: Number } -> Measured -> View
viewAt o m =
  { x: \t -> o.x + o.stretch * local t, sl: 0.0, sTop: header + staffTop + staffSpan - o.y, gutter: 0.0, ppt: 1.0, w: layout.page.width, h: layout.page.height, dpr: 1.0 }
  where
  -- 音の位置の間は直線で補う。小節の外 (タイの端) は、少しだけはみ出す
  local t
    | t < m.bar.b0 = max (-6.0) (t - m.bar.b0)
    | otherwise = case A.findLastIndex (\p -> p.t <= t) m.points of
        Nothing -> 0.0
        Just i -> case A.index m.points i, A.index m.points (i + 1) of
          Just a, Just b -> a.x + (b.x - a.x) * (t - a.t) / (b.t - a.t)
          Just a, _ -> a.x
          _, _ -> 0.0

-- ================================================================== TeX (MusiXTeX)

-- | TeX の 1 列: 時刻 t に始まる音符か休符の命令と、左に臨時記号があるか
type Cell = { t :: Number, tex :: String, acc :: Boolean }

-- | 楽譜を MusiXTeX の文書にする。
-- |
-- | MusiXTeX は、同時に始まる音を & で区切って横に並べて書く (下のパートから順に)。
-- | どこかのパートで音が始まる時刻ごとに 1 列とし、その時刻に始まる音のないパートには \sk (1 列分の空き) を書く。
-- | 音の高さは、五線の一番下の線を 0 とした位置の数で書く (音部記号によらず、画面の楽譜の位置と同じ)
sheetTex :: Sheet -> String
sheetTex sheet = texDocument
  { heading: oneLine sheet.title
  , paper: if count > layout.tex.a4Parts then "a3paper" else "a4paper"
  , maxParts: show (max defaultPool (count + 1))
  , maxTies: show (max defaultPool (min maxTies (count * tiePool)))
  , title: texText sheet.title
  , composer: texText sheet.composer
  , size: if count > layout.tex.normalSizeParts then "\\smallmusicsize" else "\\normalmusicsize"
  , indent: if count > 1 then "24mm" else "16mm" -- 最初の段の左に、楽器の名前を書く幅
  , count: show count
  , instruments: S.joinWith "\n" (A.concat (A.mapWithIndex instrument (A.reverse parts)))
  , gap: if count > 6 then "1" else if count > 1 then "3" else "0" -- 五線の間に足すすき間 (五線の線の間隔の何倍か)
  , key: show (curKeyOf score)
  , num: show score.meter.num
  , den: show score.meter.den
  , bars: S.joinWith "\n" (A.concat (A.mapWithIndex barTex bars))
  }
  (A.any isCyrillic [ sheet.title, sheet.composer ])
  where
  score = sheet.score
  parts = score.parts
  count = A.length parts
  bars = barsOf score
  marks = tempoMarks score
  -- 1 パート分の設定: 名前、五線の数、音部記号 (MusiXTeX の楽器は下から数えるので、パートを逆の順に渡す)
  instrument i p =
    let n = show (i + 1)
    in
      [ "\\setname{" <> n <> "}{" <> (if count > 1 then texText p.name <> "\\ " else "") <> texText (partName sheet p) <> "}"
      , "\\setstaffs{" <> n <> "}{1}"
      , case clefOf p of
          "bass" -> "\\setclef{" <> n <> "}{\\bass}"
          "perc" -> "\\setclefsymbol{" <> n <> "}{\\drumclef}\\setsign{" <> n <> "}{0}"
          _ -> "\\setclef{" <> n <> "}{\\treble}"
      ]
  -- パートごとに全部の小節を続けて書き (タイの番号を覚えておくため)、最後に小節ごとにまとめ直す
  written = A.reverse (A.mapWithIndex (partCells score bars (min tiePool (maxTies / max 1 count))) parts)
  -- 1 小節分。どこかのパートで音が始まる時刻ごとに 1 列とし、列ごとに全部のパートの音を & で並べる
  barTex i b =
    let
      cells = map (at [] i) written
      times = A.nubEq (A.sort (A.concatMap (map _.t) cells))
      column k t =
        let
          next = fromMaybe b.b1 (A.index times (k + 1))
          accNext = A.any (A.any (\x -> x.t == next && x.acc)) cells
          -- 列の幅。noteWidth と同じ形の式で、8 分音符が MusiXTeX の標準 (\Notes) と同じ 3 になる
          space = max 1.1 (3.0 * N.pow ((next - t) / eighth) 0.55) + (if accNext then 1.1 else 0.0)
          tempo = S.joinWith "" (marks # A.filter (\m -> m.tick >= t && m.tick < next) # map (\m -> "\\Uptext{\\metron{\\qu}{" <> bpmText m.bpm <> "}}"))
          lastPart = count - 1
          cell p xs = (if p == lastPart then tempo else "") <> maybe "\\sk" _.tex (A.find (\x -> x.t == t) xs)
        in
          "\\vnotes" <> toFixed 2 space <> "\\elemskip" <> S.joinWith "&" (A.mapWithIndex cell cells) <> "\\en"
      accFirst = A.any (A.any (\x -> x.t == b.b0 && x.acc)) cells
    in
      [ "% " <> show (i + 1) <> (if accFirst then "\n\\hardspace{1.2\\Interligne}" else "") ]
        <> A.mapWithIndex column times
        <> (if i == A.length bars - 1 then [] else [ barEnd i ])
  -- 小節の終わり。次が区切りなら、拍子と調を変えて小節線を引く
  barEnd i = case A.index bars (i + 1) >>= \n -> A.find (\x -> x.tick == n.b0) score.sections of
    Just x -> "\\generalmeter{\\meterfrac{" <> show x.num <> "}{" <> show x.den <> "}}\\generalsignature{" <> show x.key <> "}"
      <> S.joinWith "" (A.concat (A.mapWithIndex (\j p -> if p.rhythm then [ "\\setsign{" <> show (count - j) <> "}{0}" ] else []) parts))
      <> "\\changecontext\\zcharnote{14}{" <> texText x.name <> "}"
    Nothing -> "\\bar"

-- | MusiXTeX がはじめから用意している、楽器・連桁などの入れ物の数。これより少なくはしない
defaultPool :: Int
defaultPool = 6

-- | 文書全体で同時に使えるタイの番号の数 (MusiXTeX の上限)
maxTies :: Int
maxTies = 100

-- | 1 つのパートで同時に使うタイの番号の数 (和音の音ごとに 1 つ要る)
tiePool :: Int
tiePool = 10

-- | TeX で特別な意味を持つ文字を書き換える
escapeTex :: String -> String
escapeTex s = S.joinWith "" (map one (SCU.toCharArray (oneLine s)))
  where
  one c = case c of
    '\\' -> "\\textbackslash{}"
    '~' -> "\\textasciitilde{}"
    '^' -> "\\textasciicircum{}"
    '♯' -> "$\\sharp$"
    '♭' -> "$\\flat$"
    _ | S.contains (S.Pattern (SCU.singleton c)) "#$%&_{}" -> "\\" <> SCU.singleton c
    _ -> SCU.singleton c

-- | 題名・作曲者名・パート名を、文字の種類に合った命令 (\jptext など。前書きで定義する) で包む。
-- | 欧文を日本語の命令で包むと、引用符が全角になってしまうため分ける
texText :: String -> String
texText s = "\\" <> command <> "{" <> escapeTex s <> "}"
  where
  command
    | A.any (_ >= '\x3000') (SCU.toCharArray s) = "jptext"
    | isCyrillic s = "rutext"
    | otherwise = "lttext"

-- | キリル文字 (ロシア語の原題) を含むか
isCyrillic :: String -> Boolean
isCyrillic s = A.any (\c -> c >= '\x0400' && c <= '\x04ff') (SCU.toCharArray s)

-- | 制御文字と、行・段落の区切り文字を空白にする (コメント行や命令の途中で改行しないように)。
-- | TeX は LF だけでなく CR も行の終わりとみなす
oneLine :: String -> String
oneLine s = S.joinWith "" (map one (SCU.toCharArray s))
  where
  one c
    | c < ' ' || (c >= '\x7f' && c <= '\x9f') || c == '\x2028' || c == '\x2029' = " "
    | otherwise = SCU.singleton c

-- | 1 つのパートの、小節ごとの列。index はパートの番号で、連桁の番号に使う (同時に開く連桁は 1 パートに 1 つ)。
-- | タイの番号は、パートごとに pool 個ずつ割り当てた範囲から、空いているものを使う
partCells :: SM.Score -> Array Bar -> Int -> Int -> SM.Part -> Array (Array Cell)
partCells score bars pool index p = (foldl barStep { open: Map.empty, out: [] } bars).out
  where
  barStep acc b =
    let
      items = at [] index b.parts
      groups = beamGroups score b.b0 p.rhythm items
      -- 1 小節まるごとの休みは、長さによらず全休符 1 つで書く
      whole' = case items of
        [ it ] -> it.rest && it.s == b.b0 && it.e == b.b1
        _ -> false
      r = foldl (\a (Tuple i it) -> let x = itemCells groups items a.open i it in { open: x.open, out: a.out <> x.cells }) { open: acc.open, out: [] } (A.mapWithIndex Tuple items)
    in
      if whole' then { open: Map.empty, out: A.snoc acc.out [ { t: b.b0, tex: "\\pause", acc: false } ] }
      else { open: r.open, out: A.snoc acc.out r.out }
  itemCells groups items open i it
    | it.rest = { open, cells: (foldl (\a sh -> { t: a.t + sh.ticks, out: A.snoc a.out { t: a.t, tex: restTex sh, acc: false } }) { t: it.s, out: [] } (shapesOf (it.e - it.s))).out }
    | otherwise =
        let
          group = A.find (\g -> A.elem i g.idx) groups
          up = maybe (itemUp it) _.up group
          heads = A.sortWith _.pos it.heads
          -- 前の音から続くタイを閉じ、次の音へ続くタイを開く
          closing = S.joinWith "" (map (\n -> "\\ttie" <> num n) (A.fromFoldable (Map.values open)))
          -- このパートが使えるタイの番号 (パートごとに pool 個ずつ分けておく)
          free = A.range (index * pool) (index * pool + pool - 1)
          opened = if it.tieOut then A.zip (map _.pos heads) free else []
          opening = S.joinWith "" (map (\(Tuple pos n) -> "\\itie" <> (if up then "d" else "u") <> num n <> num pos) opened)
          note = noteTex p.rhythm up (it { heads = heads }) (beamTex index up items i <$> group)
        in
          { open: Map.fromFoldable opened, cells: [ { t: it.t, tex: closing <> opening <> note, acc: A.any (\h -> h.acc /= "") heads } ] }

-- | 命令の引数の数
num :: Int -> String
num n = "{" <> show n <> "}"

-- | 休符の命令 (3 連符なら、上に小さく 3 を書く)
restTex :: Shape -> String
restTex sh = (if sh.tri then tripletTex 11 else "") <> (if sh.dots > 0 then "\\pt{5}" else "") <> case sh.typ of
  1 -> "\\pause"
  2 -> "\\hpause"
  4 -> "\\qp"
  8 -> "\\ds"
  16 -> "\\qs"
  32 -> "\\hs"
  _ -> "\\qqs"

-- | 3 連符の「3」を、五線の位置 pos に書く
tripletTex :: Int -> String
tripletTex pos = "\\zchar" <> num pos <> "{\\eightit 3}"

-- | 音符の命令。和音は、符尾の付く音 1 つ (main) を最後に書き、ほかの音は幅を取らない命令 (\zq など) で先に書く。
-- | 2 度でぶつかる音は \rq (右) か \lq (左) でずらす
noteTex :: Boolean -> Boolean -> Item -> Maybe BeamRef -> String
noteTex rhythm up it beam =
  S.joinWith "" (accs <> dots)
    <> maybe (if it.sh.tri then tripletTex (if up then highest + 8 else lowest - 9) else "") _.before beam
    <> S.joinWith "" (A.mapWithIndex other marked)
    <> mainTex
  where
  sh = it.sh
  shifts = headShifts up (map _.pos it.heads)
  marked = A.zip it.heads shifts
  highest = maybe 0 _.pos (A.last it.heads)
  lowest = maybe 0 _.pos (A.head it.heads)
  -- 符尾の付く音: ずらさない音のうち、旗に近い方
  candidates = A.filter (\i -> maybe false (\m -> snd m == 0.0) (A.index marked i)) (A.range 0 (A.length marked - 1))
  main = fromMaybe 0 (if up then A.last candidates else A.head candidates)
  -- 臨時記号は、近い音どうしで重ならないように、1 つおきに左へずらす (上の音から)
  accs = (foldl (\a h -> if h.acc == "" then a else { left: not a.left, out: A.snoc a.out ("\\" <> (if a.left then "l" else "") <> accTex h.acc <> num h.pos) }) { left: false, out: [] } (A.reverse it.heads)).out
  accTex a = case a of
    "♯" -> "sh"
    "♭" -> "fl"
    _ -> "na"
  dots = if sh.dots > 0 then map (\h -> "\\pt" <> num h.pos) it.heads else []
  -- ドラムの符頭は、ふつうの丸か × 印の 2 種類で書く
  kindOf h = if h.kind == "n" then "n" else "x"
  -- 符尾の付かない音: z はその場、l と r は符頭 1 つ分だけ左右にずらして書く命令
  other i (Tuple h dx)
    | i == main = ""
    | otherwise = "\\" <> (if kindOf h == "x" then "xzq" else (if dx > 0.0 then "r" else if dx < 0.0 then "l" else "z") <> headTex) <> num h.pos
  -- 符頭の種類 (w 全音符、h 2 分音符、q 黒い符頭) と、符尾の向き (u 上、l 下)
  headTex = case sh.typ of
    1 -> "w"
    2 -> "h"
    _ -> "q"
  dir = if up then "u" else "l"
  -- 符尾の付く音。連桁に入っていれば連桁の命令、そうでなければ音符の種類ごとの命令。× 印の符頭には全音符と 64 分音符の命令がないので、近いもので代える
  mainTex = case A.index it.heads main of
    Nothing -> "\\sk"
    Just h ->
      let x = if rhythm && kindOf h == "x" then "x" else ""
      in case beam of
        Just b -> "\\" <> x <> "qb" <> num b.ref <> num h.pos
        Nothing -> "\\" <> x <> (case sh.typ of
          1 -> if x == "" then "wh" else "qu"
          2 -> (if x == "" then "h" else "q") <> dir
          4 -> "q" <> dir
          8 -> "c" <> dir
          16 -> "cc" <> dir
          32 -> (if x == "" then "ccc" else "cc") <> dir
          _ -> (if x == "" then "cccc" else "cc") <> dir) <> num h.pos

-- | 連桁の中の音に付けるもの: 音の前に書く命令と、連桁の番号
type BeamRef = { before :: String, ref :: Int }

-- | 連桁の命令 (音の前に書く分)。連桁は水平に引く。
-- |
-- | 組の最初の音で \ibu (8 分の連桁を始める)、最後の音で \tbu (全部を終える)。
-- | 16 分から細かい線 (2 本目から) は、隣の音にも同じ線があればつなぎ、なければ短い線にする:
-- |   \nbbu = 途中から始める、\tbbu = 途中で終える (前の音に線がなければ、左に短い線)、\roff{\tbbu} = 右に短い線
beamTex :: Int -> Boolean -> Array Item -> Int -> { idx :: Array Int, tri :: Boolean, up :: Boolean, beat :: Int } -> BeamRef
beamTex ref up items i g = { before: start <> S.joinWith "" (map inner [ 2, 3, 4 ]) <> finish <> three, ref }
  where
  its = A.mapMaybe (A.index items) g.idx
  k = fromMaybe 0 (A.elemIndex i g.idx)
  lastK = A.length its - 1
  levelAt j = maybe 0 (\it -> levelsOf it.sh.typ) (A.index its j)
  level = levelAt k
  dir = if up then "u" else "l"
  command prefix n = "\\" <> prefix <> S.joinWith "" (A.replicate n "b") <> dir <> num ref
  allPos = A.concatMap (map _.pos <<< _.heads) its
  base = fromMaybe 0 (if up then maximum allPos else map negate (maximum (map negate allPos)))
  -- 最初の音の線は、次の音にもある本数だけ始める (残りは右への短い線にする)
  together = min level (levelAt (k + 1))
  start = if k == 0 then command "i" (max 1 together) <> num base <> "{0}" else ""
  inner n
    | level < n = ""
    | k == 0 = if together >= n then "" else command "n" n <> "\\roff{" <> command "t" n <> "}"
    | levelAt (k - 1) >= n && (k < lastK && levelAt (k + 1) >= n) = ""
    | k < lastK && levelAt (k + 1) >= n = command "n" n
    | k == lastK && levelAt (k - 1) >= n = "" -- \tbu が全部の線を終える
    | otherwise = command "t" n
  finish = if k == lastK then command "t" 1 else ""
  three = if g.tri && k == lastK / 2 then tripletTex (if up then base + 8 else base - 9) else ""

-- | 連桁の線の数 (8 分 = 1、16 分 = 2 …)
levelsOf :: Int -> Int
levelsOf typ = case typ of
  8 -> 1
  16 -> 2
  32 -> 3
  64 -> 4
  _ -> 0
