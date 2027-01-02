-- | 楽譜エディタの描画: 五線譜・音符・ミニマップ
module Score.Editor.Draw where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, for_, maximum, minimum, sum)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number as N
import Data.Set as Set
import Data.String.CodeUnits as SCU
import Data.String.Regex (replace) as Re
import Data.String.Regex.Flags (noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Effect (Effect, foreachE, forE)
import Effect.Ref as Ref
import Icons as Icons
import Mml as Mml
import Score.Editor.Base (Env, Hover, MapView, Rubber, Shape, St, View, widestKey, barTicks, clefOf, clefRef, clefX, colBand, colBandLine, colBar, colBarNum, colBarNumPast, colBg, colChipText, colCurRow, colCursor, colCursorBg, colGhost, colGutter, colLabelBg, colLabelBgCur, colLabelEdge, colLabelEdgeCur, colLabelText, colLine, colLinePast, colMapBar, colMapBarMajor, colMapCur, colMapName, colMapNameBg, colMapSep, colMapShade, colMapStripe, colNote, colOther, colRest, colRowSep, colSel, colSelBg, curKeyOf, curLen, digitsG, drumHeadOf, drumPos, drumPosMax, drumPosMin, fClef, flagG, flatG, flatPos, gClef, getView, glyphFontSpec, gutterOf, useGlyphs, headBlack, headHalf, headOff, headShift, headWhole, header, keySigStep, keySigX, linePos, log2i, ls, meterX, midLine, monoFont, naturalG, noteLabel, restG, rowTop, shape3, shapesOf, sharpG, sharpPos, songEnd, staffBottom, staffH, staffLeft, staffLines, staffSpan, topLine, tpq, uiFont, whole, xOf, yOfPos)
import Score.Model as SM
import Score.Model (Part, SNote, Score)
import Util (at, clampI, clampN, cssVar, divF, fmtNum, memoArray, modP, toN, trackColor, truncI)
import Web.Dom as D
import UiText as Txt

-- | 曲の終わりの後に空ける小節数と、右端・下端の余白 (px)
extraBars :: Int
extraBars = 4

-- | 楽譜の右端の余白
endMargin :: Number
endMargin = 40.0

-- | 楽譜の下端の余白
bottomMargin :: Number
bottomMargin = 12.0

-- | 音符の列の中心から、符頭の左端の少し手前まで (px)。再生位置の線と、前の小節から続くタイの始まりに使う
headLead :: Number
headLead = 6.0

-- | 見えている範囲の左右に、余分に描く幅 (px)。範囲のすぐ外の音符の、はみ出した部分も出すため
drawMargin :: Number
drawMargin = 20.0

-- | テンポの表示を探す範囲を、描く範囲より左へ広げる量 (ティック)。文字が右へ伸びるので、始まりが外でも描く
tempoLookBack :: Number
tempoLookBack = 200.0

-- | 全体図の「パートの一覧」で、音色のアイコンの大きさ (px)
mapIconSize :: Number
mapIconSize = 14.0

-- | 入力位置の印 (カーソル) の上端 (行の上端から) と高さ
cursorTop :: Number
cursorTop = 28.0

-- | カーソルの高さ (上のパート名の部分を避けて、行の高さより短くする)
cursorHeight :: Number
cursorHeight = staffH - 32.0

-- | スクロール領域 (内側の要素) の大きさを、曲の長さ (終わり + extraBars 小節) とパート数に合わせて決める。
-- | 曲の端が変わったので、全体図 (マップ) の描き直しも予約する
updateSize :: Env -> Effect Unit
updateSize env = do
  st <- Ref.read env.st
  ppt <- Ref.read env.ppt
  cw <- D.clientWidth env.scroller
  ch <- D.clientHeight env.scroller
  let
    s = st.score
    g = gutterOf (widestKey s)
    endBars = SM.barAt s (max 0.0 (songEnd s - 1.0)) + 1 + extraBars
  -- canvas (sticky) が表示領域ぶんの高さを占めるので、内側は表示領域より小さくしない
  D.setStyle env.inner "width" (fmtNum (max cw (g + SM.barStart s endBars * ppt + endMargin)) <> "px")
  D.setStyle env.inner "height" (fmtNum (max ch (header + toN (A.length s.parts) * staffH + bottomMargin)) <> "px")
  Ref.write true env.mapDirty

-- | キャンバスの実際の画素数を、表示領域の大きさと画面の倍率 (dpr) に合わせる。くっきり描くため、CSS の大きさより画素を多くする
fitCanvas :: Env -> Effect Unit
fitCanvas env = do
  dpr <- D.devicePixelRatio
  w <- D.clientWidth env.scroller
  h <- D.clientHeight env.scroller
  -- 描くときに毎回測らなくて済むように、倍率と表示領域の大きさを覚えておく
  Ref.write dpr env.dpr
  Ref.write w env.viewW
  Ref.write h env.viewH
  let
    cw = max 1 (truncI (N.round (w * dpr)))
    ch = max 1 (truncI (N.round (h * dpr)))
  -- canvas の画素数を変えると中身が消えるので、最後に描き直す
  D.setCanvasSize env.canvas cw ch
  D.setStyle env.canvas "width" (fmtNum w <> "px")
  D.setStyle env.canvas "height" (fmtNum h <> "px")
  updateSize env
  render env

-- | 全体を描き直す (次のフレームで)
render :: Env -> Effect Unit
render env = do
  q <- Ref.read env.renderQueued
  unless q do
    Ref.write true env.renderQueued
    D.requestAnimationFrame \_ -> do
      Ref.write false env.renderQueued
      draw env

-- | 再生位置の線を、いまの位置に動かす (止まっていれば隠す)。
-- |
-- | 線はキャンバスに描かず、楽譜と横の全体図の上に重ねた細い要素 (#scPlayhead・#scMapPlayhead) にしてある。
-- | 再生中は毎フレーム動くが、transform を変えるだけなので、楽譜も全体図も描き直さずに済む
placePlayhead :: Env -> Effect Unit
placePlayhead env = do
  tick <- Ref.read env.playTick
  D.setHidden env.playhead (isNothing tick)
  D.setHidden env.mapPlayhead (isNothing tick)
  for_ tick \t -> do
    v <- getView env
    contentW <- D.offsetWidth env.inner
    maps <- Ref.read env.maps
    -- 線の左端。親の要素が左の帯 (gutter) の右から始まるので、その分を引く。帯より左に来た線は、親の外なので見えない
    moveTo env.playhead (xOf v t + headOff - headLead - v.gutter)
    for_ (A.find (\m -> m.kind == "h") maps) \m -> do
      dims <- Ref.read m.dims
      -- 拍の位置は、左の帯の分を足して、楽譜全体の中の位置に直してから縮める
      moveTo env.mapPlayhead (((v.gutter + t * v.ppt) / contentW) * dims.w - 1.0)
  where
  moveTo el x = D.setStyle el "transform" ("translateX(" <> fmtNum x <> "px)")

-- | 楽譜 (五線・音符・小節線・調号・入力位置・選択の枠) を、見えている範囲だけ描き、全体図と再生位置の線も合わせる。
-- | 楽譜の編集・スクロール・拡大のときだけ呼ばれ、再生位置が動くだけのときは呼ばれない (placePlayhead を参照)
draw :: Env -> Effect Unit
draw env = do
  st <- Ref.read env.st
  v <- getView env
  rub <- Ref.read env.rubber
  let
    c = env.ctx
    s = st.score
    -- 見えている範囲の時刻 (t0〜t1) と行 (firstRow〜lastRow)。この外は描かない
    t0 = max 0.0 ((v.sl - drawMargin) / v.ppt)
    t1 = (v.sl + v.w) / v.ppt + 1.0
    end = songEnd s
    firstRow = max 0 (Int.floor ((v.sTop - header) / staffH))
    lastRow = min (A.length s.parts - 1) (Int.floor ((v.sTop + v.h) / staffH))
    eachRow f = forE firstRow (lastRow + 1) f
  D.setTransform c v.dpr 0.0 0.0 v.dpr 0.0 0.0
  D.clearRect c 0.0 0.0 v.w v.h
  D.setFill c colBg
  D.fillRect c 0.0 0.0 v.w v.h
  -- 楽譜の本体。左と上の帯にはみ出さないように、範囲を切り抜いて描く
  clipped c v.gutter header (v.w - v.gutter) (v.h - header) do
    eachRow \r -> drawPartRow env st v r t0 t1 end
    drawCursorMark c st v
    for_ rub (drawRubber c)
  drawTopBand c s v { t0, t1, end }
  -- 左の帯: パート名・音部記号・調号・拍子
  D.setFill c colGutter
  D.fillRect c 0.0 header v.gutter (v.h - header)
  clipped c 0.0 header v.gutter (v.h - header) do
    -- 左の帯の調号と拍子は、見えている左端の位置のもの
    let here = st { score = SM.localAt (max 0.0 (v.sl / v.ppt)) st.score }
    eachRow \r -> drawGutter c here v r
  D.setFill c colBandLine
  D.fillRect c (v.gutter - 1.0) 0.0 1.0 v.h
  D.fillRect c 0.0 (header - 1.0) v.w 1.0
  -- パート名 (五線の上。楽譜の側へはみ出してよい)
  clipped c 0.0 header v.w (v.h - header) do
    eachRow \r -> drawPartLabel env c st v r
  -- 区切りの名前は、パート名より手前に描く
  drawSectionMarks c s v
  -- 再生位置の線の親を、左の帯の右から、見えている範囲の端までに合わせる (スクロールバーや帯には重ねない)
  D.setStyle env.playArea "left" (fmtNum v.gutter <> "px")
  D.setStyle env.playArea "width" (fmtNum (max 0.0 (v.w - v.gutter)) <> "px")
  D.setStyle env.playArea "height" (fmtNum v.h <> "px")
  drawMaps env
  placePlayhead env

-- | 矩形の範囲の中だけに f を描く (終わったら、切り抜きと描画の設定を元に戻す)
clipped :: D.Ctx -> Number -> Number -> Number -> Number -> Effect Unit -> Effect Unit
clipped c x y w h f = do
  D.save c
  D.beginPath c
  D.rectPath c x y w h
  D.clip c
  f
  D.restore c

-- | 入力位置 (カーソル): 音長ぶんの帯と、左端の線
drawCursorMark :: D.Ctx -> St -> View -> Effect Unit
drawCursorMark c st v = when (isJust (A.index st.score.parts st.cur)) do
  let
    x = xOf v st.cursor + headOff - 7.0
    y = rowTop v st.cur + cursorTop
  D.setFill c colCursorBg
  D.fillRect c x y (max 3.0 (curLen st * v.ppt)) cursorHeight
  D.setFill c colCursor
  D.fillRect c x y 2.0 cursorHeight

-- | 範囲選択の枠
drawRubber :: D.Ctx -> Rubber -> Effect Unit
drawRubber c rb = do
  D.setStroke c colSel
  D.setFill c colSelBg
  let
    x = min rb.x0 rb.x1
    y = min rb.y0 rb.y1
    w = N.abs (rb.x1 - rb.x0)
    h = N.abs (rb.y1 - rb.y0)
  D.fillRect c x y w h
  D.strokeRect c (x + 0.5) (y + 0.5) w h

-- | 小節番号の 1 桁の幅 (px)。drawTopBand の番号の文字の大きさに合わせる
barDigitWidth :: Number
barDigitWidth = 9.0

-- | 上の帯: 小節番号・テンポ
drawTopBand :: D.Ctx -> Score -> View -> { t0 :: Number, t1 :: Number, end :: Number } -> Effect Unit
drawTopBand c s v { t0, t1, end } = do
  D.setFill c colBand
  D.fillRect c 0.0 0.0 v.w header
  clipped c v.gutter 0.0 (v.w - v.gutter) header do
    D.setFont c (monoFont "bold 16px")
    D.setTextBaseline c "middle"
    let
      bw = SM.barTicksOf s.meter * v.ppt
      -- 番号を書く間隔 (小節)。小節の幅が狭いほど飛ばす
      every
        | bw < 22.0 = 8
        | bw < 44.0 = 4
        | bw < 64.0 = 2
        | otherwise = 1
      b0 = SM.barAt s t0
      b1 = SM.barAt s t1 + 1
    forE b0 (b1 + 1) \b -> when (SM.barStart s b < t1 && b `mod` every == 0) do
      D.setFill c (if SM.barStart s b < end then colBarNum else colBarNumPast)
      D.fillText c (show (b + 1)) (xOf v (SM.barStart s b) + 4.0) (header / 2.0 + 1.0)
    D.setFill c colCursor
    D.setFont c (monoFont "bold 11px") -- 小数まで書いても 1 小節に収まりやすいように、小節番号より小さく
    -- テンポは何万個も書けるので foreachE を使う (for_ は多いと呼び出しがあふれる)
    foreachE s.tempos \tp -> unless (tp.tick < t0 - tempoLookBack || tp.tick > t1) do
      -- 変わる位置に書く。小節番号に重ならないように、小節の頭の近くなら番号の右へ、
      -- 小節の終わりの近くなら次の小節線の手前へ寄せる。
      let
        text = "♩=" <> fmtNum tp.bpm
        b = SM.barAt s tp.tick
        numberEnd = xOf v (SM.barStart s b) + 4.0 + barDigitWidth * toN (SCU.length (show (b + 1))) + 4.0
      width <- D.measureText c text
      D.fillText c text (max numberEnd (min (xOf v tp.tick + 2.0) (xOf v (SM.barStart s (b + 1)) - width))) (header / 2.0 + 1.0)

-- | 区切り: その位置に縦の線を引き、名前と、そこからの拍子・調を書く
drawSectionMarks :: D.Ctx -> Score -> View -> Effect Unit
drawSectionMarks c s v = clipped c v.gutter header (v.w - v.gutter) (v.h - header) do
  D.setFont c (monoFont "bold 12px")
  D.setTextBaseline c "top"
  D.setTextAlign c "left"
  foreachE s.sections \x -> do
    let px = N.round (xOf v x.tick)
    when (px > v.gutter - 240.0 && px < v.w) do
      D.setFill c colCursor
      D.fillRect c (px - 2.0) header 2.0 (v.h - header)
      D.fillText c (x.name <> "  " <> show x.num <> "/" <> show x.den <> "  " <> SM.keyName x.key) (px + 4.0) (header + 3.0)

-- | 行の左端 (パート名・音部記号・調号・拍子) を描く
drawGutter :: D.Ctx -> St -> View -> Int -> Effect Unit
drawGutter c st v r = for_ (A.index st.score.parts r) \p -> do
  let
    top = rowTop v r
    sb = staffBottom v r
    clef = clefOf p
    k = curKeyOf st.score
  when (r == st.cur) do
    D.setFill c colSelBg
    D.fillRect c 0.0 top v.gutter staffH
  -- 五線 (左端)
  D.setFill c colLine
  forE 0 staffLines \i -> D.fillRect c staffLeft (sb - toN i * ls) (v.gutter - staffLeft) 1.0
  D.fillRect c staffLeft (sb - staffSpan) 1.0 (staffSpan + 1.0)
  drawClefKey c k clef sb
  drawMeter c st.score clef sb

-- | 音部記号と調号 (k は ♯ の数)。sb は五線の一番下の線の y 座標
drawClefKey :: D.Ctx -> Int -> String -> Number -> Effect Unit
drawClefKey c k clef sb = do
  D.setFill c colNote
  if clef == "perc" then do
    D.fillRect c (clefX + 5.0) (sb - 3.0 * ls) 3.0 (2.0 * ls)
    D.fillRect c (clefX + 11.0) (sb - 3.0 * ls) 3.0 (2.0 * ls)
  else do
    useGlyphs c (ls * 1.1) "left" -- 音部記号は少し大きく
    -- 音部記号 (SMuFL では原点が G 線 / F 線)
    if clef == "treble" then D.fillText c gClef clefX (sb - ls)
    else D.fillText c fClef clefX (sb - 3.0 * ls)
    D.setFont c (glyphFontSpec ls)
    -- 調号
    let shift = if clef == "bass" then -2 else 0
    forE 0 (if k < 0 then -k else k) \i -> do
      let pos = (if k > 0 then at 0 i sharpPos else at 0 i flatPos) + shift
      D.fillText c (if k > 0 then sharpG else flatG) (keySigX + toN i * keySigStep) (sb - toN pos * (ls / 2.0))

-- | 拍子記号。調号の右に書く (打楽器のパートは調号がないので、左に寄せる)
drawMeter :: D.Ctx -> Score -> String -> Number -> Effect Unit
drawMeter c score clef sb = do
  let
    k = curKeyOf score
    ka = if clef == "perc" then 0 else if k < 0 then -k else k
    tx = meterX ka
  useGlyphs c (ls * 0.95) "center" -- 調号との間をあけて、少し大きめ
  D.setFill c colNote
  D.fillText c (digitsG score.meter.num) tx (sb - 3.0 * ls)
  D.fillText c (digitsG score.meter.den) tx (sb - 1.0 * ls)
  D.setTextAlign c "left"

-- 横: 曲全体 (全パートの音の並び)。縦: パートの一覧。どちらも今見えている範囲を枠で示し、クリック・ドラッグでそこへ移動する。
darker :: String -> String -> String
darker col l = Re.replace (Re.unsafeRegex "\\d+%\\)$" Re.noFlags) (l <> ")") col

-- | 全体図 (マップ) を 1 つ用意する。kind が "h" なら横 (曲全体)、"v" なら縦 (パート一覧)。クリック・ドラッグでその位置へ移動する
setupMap :: Env -> String -> String -> Effect Unit
setupMap env id kind = do
  cv <- D.qs id
  ctx <- D.getContext cv
  -- 下地を描いておく、画面に出さないキャンバス
  base <- D.newCanvas
  baseCtx <- D.getContext base
  dims <- Ref.new { w: 0.0, h: 0.0, dpr: 1.0 }
  Ref.modify_ (_ `A.snoc` { kind, cv, ctx, base, baseCtx, dims }) env.maps
  let
    -- 押した位置が画面の中央に来るように、楽譜をスクロールする
    apply e = do
      r <- D.rect cv
      if kind == "h" then do
        let f = clampN 0.0 1.0 ((D.evX e - r.left) / r.width)
        iw <- D.offsetWidth env.inner
        cw <- D.clientWidth env.scroller
        D.setScrollLeft env.scroller (f * iw - cw / 2.0)
      else do
        let f = clampN 0.0 1.0 ((D.evY e - r.top) / r.height)
        ih <- D.offsetHeight env.inner
        ch <- D.clientHeight env.scroller
        D.setScrollTop env.scroller (f * ih - ch / 2.0)
  -- 押した所へ移り、指やマウスを離すまで、動かした分も追いかける (地図の外へ出てもよい)
  D.on cv "pointerdown" \e -> when (D.evButton e == 0) do
    D.preventDefault e
    D.setPointerCapture cv (D.evPointerId e)
    apply e
  D.on cv "pointermove" \e -> do
    cap <- D.hasPointerCapture cv (D.evPointerId e)
    when cap (apply e)
  -- ミニマップ上のホイールは楽譜をスクロール
  D.onActive cv "wheel" \e -> do
    D.preventDefault e
    if kind == "h" then do
      sl <- D.scrollLeft env.scroller
      let d = if D.evDeltaY e /= 0.0 then D.evDeltaY e else D.evDeltaX e
      D.setScrollLeft env.scroller (sl + d * 4.0)
    else do
      sTop <- D.scrollTop env.scroller
      D.setScrollTop env.scroller (sTop + D.evDeltaY e * 2.0)
  parent <- D.parentEl cv
  D.observeResize parent do
    Ref.write true env.mapDirty
    render env

-- | 全体図の大きさを親要素に合わせ、画素数を決める (大きさが変わったときだけ作り直す)
fitMap :: MapView -> Effect { w :: Number, h :: Number, dpr :: Number }
fitMap m = do
  parent <- D.parentEl m.cv
  w <- D.clientWidth parent
  h <- D.clientHeight parent
  d <- D.devicePixelRatio
  old <- Ref.read m.dims
  unless (w == old.w && h == old.h && d == old.dpr) do
    Ref.write { w, h, dpr: d } m.dims
    let
      cw = max 1 (truncI (N.round (w * d)))
      ch = max 1 (truncI (N.round (h * d)))
    D.setCanvasSize m.cv cw ch
    D.setCanvasSize m.base cw ch
  pure { w, h, dpr: d }

-- | 音の高さの範囲 (パートごと)
pitchRange :: Part -> Tuple Int Int
pitchRange p
  | p.rhythm || A.null p.notes = Tuple 0 1
  | otherwise = noteRange p.notes

-- | 一番低い音の 1 つ下と、一番高い音の 1 つ上 (音符の配列ごとに覚えておく)
noteRange :: Array SNote -> Tuple Int Int
noteRange = memoArray \notes ->
  let ns = map _.note notes
  in Tuple (fromMaybe 0 (minimum ns) - 1) (fromMaybe 0 (maximum ns) + 1)

-- | パートの音を (x0..x1, y0..y1) の帯に小さく描く
drawMiniNotes :: D.Ctx -> Part -> Number -> Number -> Number -> Number -> (Number -> Number) -> String -> Effect Unit
drawMiniNotes c p x0 x1 y0 y1 xOfTick color = do
  let
    -- パートの音域を帯の高さいっぱいに使う。棒の高さ (nh) は、半音 1 つ分を 1〜3 px に収める
    Tuple lo hi = pitchRange p
    span = toN (max 1 (hi - lo))
    nh = clampN 1.0 3.0 ((y1 - y0) / span)
  D.setFill c color
  foreachE p.notes \n -> do
    let
      xa = xOfTick n.tick
      xb = xOfTick (n.tick + n.len)
    unless (xb < x0 || xa > x1) do
      let
        y =
          -- ドラムは打楽器の位置の範囲に上下 1 つずつの余白を取って、帯の中に収める
          if p.rhythm then y0 + (y1 - y0) * (1.0 - toN (drumPos n.drum - drumPosMin + 1) / toN (drumPosMax - drumPosMin + 2))
          else y0 + (y1 - y0) * (1.0 - toN (n.note - lo) / span)
      D.fillRect c xa (y - nh / 2.0) (max 1.0 (xb - xa - 0.5)) nh

-- | パートに付けるアイコンの名前 (リズムはドラムセット、それ以外は音色の系統)
partIconKey :: Part -> String
partIconKey p = if p.rhythm then "kit" else Icons.keyOfPatch p.patch

-- | 全体図の配置 (px): 横の図の上下の余白、縦の図の左端の色の帯の幅、行がこれ以上高ければ名前を上に書き、
-- | 幅がこれ以上ならアイコンも出す。見えている範囲の枠の最小の大きさ
mapPad :: Number
mapPad = 2.0

-- | 縦の図の左端に出す、パートの色の帯の幅
mapColorBar :: Number
mapColorBar = 5.0

-- | 行がこれ以上高ければ、パート名を上に書く
mapTallRow :: Number
mapTallRow = 30.0

-- | 図の幅がこれ以上なら、楽器のアイコンも出す
mapWideWidth :: Number
mapWideWidth = 80.0

-- | 見えている範囲の枠の最小の大きさ (長い曲でも、見失わないように)
mapMinWindow :: Number
mapMinWindow = 6.0

-- | 横の全体図の下地 (曲全体): 小節線と、パートごとの音の並び
drawMapAcross :: Env -> MapView -> Effect Unit
drawMapAcross env mh = do
  st <- Ref.read env.st
  ppt <- Ref.read env.ppt
  contentW <- D.offsetWidth env.inner
  let
    s = st.score
    parts = s.parts
    gutter = gutterOf (widestKey s)
  dh <- fitMap mh
  let c = mh.baseCtx
  D.setTransform c dh.dpr 0.0 0.0 dh.dpr 0.0 0.0
  D.setFill c colBg
  D.fillRect c 0.0 0.0 dh.w dh.h
  let
    -- 時刻 → 小地図の x
    hx tick = ((gutter + tick * ppt) / contentW) * dh.w
    barW = hx (SM.barTicksOf s.meter) - hx 0.0
    -- 小節線を何小節ごとに描くか。縮小されて線の間が詰まるときは、間引いて 4・16 小節ごとにする
    step = if barW >= 4.0 then 1 else if barW >= 1.0 then 4 else 16
    lastTick = (contentW - gutter) / ppt
    nBars = SM.barAt s lastTick
  forE 0 (nBars / step + 1) \k -> do
    let b = k * step
    D.setFill c (if b `mod` (step * 4) == 0 then colMapBarMajor else colMapBar)
    D.fillRect c (N.round (hx (SM.barStart s b))) 0.0 1.0 dh.h
  -- パート 1 つ分の帯の高さ。1 つおきに薄い色を敷いて見分けやすくする
  let band = (dh.h - mapPad * 2.0) / toN (max 1 (A.length parts))
  forWithIndex_ parts \r p -> do
    let y0 = mapPad + toN r * band
    when (band >= 4.0 && r `mod` 2 == 1) do
      D.setFill c colMapStripe
      D.fillRect c 0.0 y0 dh.w band
    let m = min 1.5 (band * 0.15)
    drawMiniNotes c p 0.0 dh.w (y0 + m) (y0 + band - m) hx (darker (trackColor p.name) (cssVar "--part-lightness-map"))

-- | 縦の全体図の右の余白 (px)
mapRight :: Number
mapRight = 3.0

-- | 縦の全体図の、音の並びと名前の左端 (パートの色の帯の右)
mapLeft :: Number
mapLeft = 8.0

-- | 縦の全体図で、パートの名前を書く行の高さの下限 (px)
mapNameRow :: Number
mapNameRow = 13.0

-- | 縦の全体図の下地 (パートの一覧): 行ごとの色・音の並び・名前とアイコン
drawMapDown :: Env -> MapView -> Effect Unit
drawMapDown env mv = do
  st <- Ref.read env.st
  ppt <- Ref.read env.ppt
  contentH <- D.offsetHeight env.inner
  let
    s = st.score
    gutter = gutterOf (widestKey s)
  dv <- fitMap mv
  let cv = mv.baseCtx
  -- 画面の画素密度に合わせて拡大しておき、以後は CSS の px で描く。先に全体を地の色で塗る
  D.setTransform cv dv.dpr 0.0 0.0 dv.dpr 0.0 0.0
  D.setFill cv colGutter
  D.fillRect cv 0.0 0.0 dv.w dv.h
  let
    vy py = (py / contentH) * dv.h -- 楽譜の上の高さ → 全体図の上の高さ
  sl <- D.scrollLeft env.scroller
  cw0 <- D.clientWidth env.scroller
  let
    -- いま見えている範囲: 始まりの時刻と長さ (ティック)。左端の見出しの幅 (gutter) は音符がないので除く
    tA = max 0.0 ((sl - gutter) / ppt)
    tSpan = max 1.0 (cw0 / ppt - (if sl < gutter then (gutter - sl) / ppt else 0.0))
    -- 時刻 → 全体図の x。見えている範囲を、左右の余白を除いた幅いっぱいに広げる
    noteX t = mapLeft + ((t - tA) / tSpan) * (dv.w - mapLeft - mapRight)
  -- 行の境目は、楽譜の段の境目をそのまま縮めた位置にする (楽譜の段と縦の位置が対応する)
  forWithIndex_ s.parts \r p -> do
    let y0 = vy (header + toN r * staffH)
    drawMapRow cv p noteX dv.w y0 (vy (header + toN (r + 1) * staffH))

-- | 縦の全体図の 1 行 (y0〜y1、幅 w): 地の色、パートの色の帯、下の区切り線、音の並び、名前とアイコン。
-- | noteX は時刻 → x (横は、いま楽譜に見えている範囲だけを描く)
drawMapRow :: D.Ctx -> Part -> (Number -> Number) -> Number -> Number -> Number -> Effect Unit
drawMapRow cv p noteX w y0 y1 = do
  let
    hgt = y1 - y0
    col = trackColor p.name
  -- 地の色 → 左端のパートの色の帯 → 下の区切り線 (帯は、区切り線の分だけ短くする)
  D.setFill cv colBg
  D.fillRect cv 0.0 y0 w hgt
  D.setFill cv col
  D.fillRect cv 0.0 y0 mapColorBar (max 1.0 (hgt - 1.0))
  D.setFill cv colMapSep
  D.fillRect cv 0.0 (y1 - 1.0) w 1.0
  -- 音の並び (横は今見えている範囲だけ)
  let
    top = if hgt >= mapTallRow then y0 + 18.0 else y0 + 2.0 -- 高い行では、名前の下に描く
    bottom = y1 - 3.0
  when (bottom > top) $ drawMiniNotes cv p mapLeft (w - mapRight) top bottom noteX (darker col (cssVar "--part-lightness-list"))
  -- 名前とアイコン (低い行には入らないので描かない)。音の並びに重なっても読めるように、下に地の色を敷く
  when (hgt >= mapNameRow) do
    let
      -- 文字の大きさは行の高さに合わせる。幅の広い全体図では、名前の右にアイコンも描く
      fs = clampN 9.0 12.0 (N.floor (hgt * 0.55))
      ty = if hgt >= mapTallRow then y0 + 9.0 else y0 + hgt / 2.0 -- 文字の中心の高さ
      wide = w >= mapWideWidth
    D.setFont cv (uiFont ("bold " <> fmtNum fs <> "px"))
    D.setTextBaseline cv "middle"
    D.setTextAlign cv "left"
    -- 地の色の大きさは、名前の幅から決める (アイコンがあれば、その分も広げる)
    tw <- D.measureText cv p.name
    D.setFill cv colMapNameBg
    D.fillRect cv (mapLeft - 1.0) (ty - fs / 2.0 - 1.0) (min (w - 8.0) (tw + (if wide then mapIconSize + 8.0 else 4.0))) (fs + 2.0)
    D.setFill cv colMapName
    D.fillText cv p.name mapLeft (ty + 0.5)
    when wide $ Icons.draw cv (partIconKey p) (mapLeft + tw + 4.0) (ty - mapIconSize / 2.0) mapIconSize

-- | 全体図 (横 = 曲全体の音の並び、縦 = パートの一覧) を更新する。
-- |
-- | 音の並びを毎回描くと重いので、2 段に分けている。
-- |   下地 (base)  音の並びやパート名。画面には出ない別のキャンバスに描いておき、必要なときだけ描き直す
-- |   枠など       見えている範囲・選んでいるパート。毎回、下地を写した上に重ねる
-- | (再生位置の線は placePlayhead が動かす)
drawMaps :: Env -> Effect Unit
drawMaps env = do
  ms <- Ref.read env.maps
  case A.find (\m -> m.kind == "h") ms, A.find (\m -> m.kind == "v") ms of
    Just mh, Just mv -> do
      dh <- fitMap mh
      dv <- fitMap mv
      dirty <- Ref.read env.mapDirty
      st <- Ref.read env.st
      v <- getView env
      cw <- D.clientWidth env.scroller
      contentW <- D.offsetWidth env.inner
      -- 下地を描き直すのは、楽譜か大きさが変わった (mapDirty) ときと、下地に描いた範囲が変わったとき。
      --   横の図: 曲全体を描くので、拡大率か曲の長さが変わったときだけ (スクロールでは変わらない)
      --   縦の図: 今見えている横の範囲の音だけを描くので、横のスクロール・拡大・幅の変化でも古くなる
      -- 前に描いたときの範囲を、キャンバスの data-vk に文字列で覚えておいて比べる
      let
        refresh m key redraw = do
          old <- D.getData m.cv "vk"
          when (dirty || old /= key) do
            D.setData m.cv "vk" key
            redraw env m
      refresh mh (show v.ppt <> "," <> show contentW) drawMapAcross
      refresh mv (show v.sl <> "," <> show v.ppt <> "," <> show cw) drawMapDown
      Ref.write false env.mapDirty
      contentH <- D.offsetHeight env.inner
      ch <- D.clientHeight env.scroller
      let sz = { contentW, contentH, cw, ch }
      drawMapAcrossWindow mh dh st v sz
      drawMapDownWindow mv dv st v sz
    _, _ -> pure unit

-- | 全体図の大きさ。w・h は CSS の px、dpr は画面の倍率 (キャンバスの実際の画素数は w * dpr、h * dpr)
type MapDims = { w :: Number, h :: Number, dpr :: Number }

-- | 楽譜の大きさ (px)。contentW・contentH は楽譜全体 (スクロールする中身)、cw・ch はそのうち見えている部分。
-- | 「中身の中の位置 / 中身の大きさ * 図の大きさ」で、楽譜の位置を全体図の位置に直す
type ContentSize = { contentW :: Number, contentH :: Number, cw :: Number, ch :: Number }

-- | 下地を写して、その上に枠を描ける状態にする。
-- | 写すときは画素どうしを 1 対 1 で合わせるため倍率を 1 に戻し、そのあと、CSS の px で描けるように倍率を掛け直す
restoreMapBase :: MapView -> MapDims -> Effect Unit
restoreMapBase m d = do
  D.setTransform m.ctx 1.0 0.0 0.0 1.0 0.0 0.0
  D.drawCanvas m.ctx m.base 0.0 0.0
  D.setTransform m.ctx d.dpr 0.0 0.0 d.dpr 0.0 0.0

-- | 横の全体図 (曲全体の音の並び) に、見えている範囲の枠とパートの行を重ねる
drawMapAcrossWindow :: MapView -> MapDims -> St -> View -> ContentSize -> Effect Unit
drawMapAcrossWindow m d st v sz = do
  restoreMapBase m d
  let
    c = m.ctx
    np = A.length st.score.parts
    -- 枠の左端と幅。長い曲では枠が細くなりすぎるので、mapMinWindow より狭くしない
    x0 = (v.sl / sz.contentW) * d.w
    w = max mapMinWindow ((sz.cw / sz.contentW) * d.w)
    -- パート 1 つ分の高さと、見えている最初と最後のパート (パートが無くても 0 で割らず、番号もはみ出さないようにする)
    band = (d.h - mapPad * 2.0) / toN (max 1 np)
    firstRow = clampI 0 (max 0 (np - 1)) (Int.floor (v.sTop / staffH))
    lastRow = clampI firstRow (max 0 (np - 1)) (Int.floor ((v.sTop + sz.ch - header) / staffH))
  -- 見えていない左右を暗くし、見えているパートの行に色を敷く
  D.setFill c colMapShade
  D.fillRect c 0.0 0.0 x0 d.h
  D.fillRect c (x0 + w) 0.0 d.w d.h
  D.setFill c colSelBg
  D.fillRect c x0 (mapPad + toN firstRow * band) w (toN (lastRow - firstRow + 1) * band)
  mapWindowFrame c x0 0.0 w d.h

-- | 縦の全体図 (パートの一覧) に、選んでいるパートの色と、見えている範囲の枠を重ねる
drawMapDownWindow :: MapView -> MapDims -> St -> View -> ContentSize -> Effect Unit
drawMapDownWindow m d st v sz = do
  restoreMapBase m d
  let
    c = m.ctx
    y0 = (v.sTop / sz.contentH) * d.h
    h = max mapMinWindow ((sz.ch / sz.contentH) * d.h)
  -- 選んでいるパートの行 (左端のパートの色の帯は隠さない)
  when (st.cur < A.length st.score.parts) do
    D.setFill c colMapCur
    D.fillRect c mapColorBar ((header + toN st.cur * staffH) / sz.contentH * d.h) (d.w - mapColorBar) (staffH / sz.contentH * d.h - 1.0)
  -- 見えていない上下を暗くする
  D.setFill c colMapShade
  D.fillRect c 0.0 0.0 d.w y0
  D.fillRect c 0.0 (y0 + h) d.w d.h
  mapWindowFrame c 0.0 y0 d.w h

-- | 見えている範囲の枠 (線の太さ 2 px を、範囲の内側に収める)
mapWindowFrame :: D.Ctx -> Number -> Number -> Number -> Number -> Effect Unit
mapWindowFrame c x y w h = do
  D.setStroke c colSel
  D.setLineWidth c 2.0
  D.strokeRect c (x + 1.0) (y + 1.0) (w - 2.0) (h - 2.0)

-- | パートの見出し: [トラック名] アイコン @番号 音色名
drawPartLabel :: Env -> D.Ctx -> St -> View -> Int -> Effect Unit
drawPartLabel env c st v r = for_ (A.index st.score.parts r) \p -> do
  pname <- env.api.patchName p.patch
  let
    left = 4.0 -- 見出しの左端
    y = rowTop v r + 2.0
    h = 25.0 -- ト音記号の上端にかからない高さ
    chipX = left + 3.0 -- トラック名の札の左端
    textY = y + h / 2.0 + 0.5 -- 文字の中心の高さ
    iconSize = h - 4.0
    label = if p.rhythm then Txt.score.drumPartLabel else "@" <> show p.patch <> "  " <> pname
    isCur = r == st.cur
    nameFont = uiFont "bold 14px"
    labelFont = uiFont "14px"
  D.setFont c nameFont
  nw <- D.measureText c p.name
  let chipW = max 28.0 (nw + 12.0) -- 札の幅。1 文字の名前でも細くなりすぎないようにする
  D.setFont c labelFont
  textW <- D.measureText c label
  let
    iconX = chipX + chipW + 8.0
    labelX = iconX + iconSize + 7.0
    w = labelX + textW + 7.0 - left
  -- 地と枠。編集中のパートは色を変える。枠は 0.5 ずらして、1px の線をくっきり描く
  D.setFill c (if isCur then colLabelBgCur else colLabelBg)
  roundRect c left y w h 6.0
  D.fill c
  D.setStroke c (if isCur then colLabelEdgeCur else colLabelEdge)
  D.setLineWidth c 1.0
  roundRect c (left + 0.5) (y + 0.5) (w - 1.0) (h - 1.0) 6.0
  D.stroke c
  -- トラック名の札 → アイコン → 音色の番号と名前
  D.setFill c (trackColor p.name)
  roundRect c chipX (y + 3.0) chipW (h - 6.0) 4.0
  D.fill c
  D.setFill c colChipText
  D.setFont c nameFont
  D.setTextAlign c "center"
  D.setTextBaseline c "middle"
  D.fillText c p.name (chipX + chipW / 2.0) textY
  Icons.draw c (partIconKey p) iconX (y + 2.0) iconSize
  D.setTextAlign c "left"
  D.setFill c colLabelText
  D.setFont c labelFont
  D.fillText c label labelX textY

-- | 角丸の四角形の経路を作る (塗り・線は呼び出し側)
roundRect :: D.Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
roundRect c x y w h rad = do
  D.beginPath c
  D.moveTo c (x + rad) y
  D.arcTo c (x + w) y (x + w) (y + h) rad
  D.arcTo c (x + w) (y + h) x (y + h) rad
  D.arcTo c x (y + h) x y rad
  D.arcTo c x y (x + w) y rad
  D.closePath c

-- | 開始時刻順の音符の配列で、tick 以上になる最初の位置 (二分探索)。見えている範囲の音符だけを取り出すのに使う
lowerBound :: Array SNote -> Number -> Int
lowerBound notes tick = go 0 (A.length notes)
  where
  go lo hi
    | lo >= hi = lo
    | otherwise =
        let m = (lo + hi) / 2
        in case A.index notes m of
          Just n | n.tick < tick -> go (m + 1) hi
          _ -> go lo m

-- | 1 つのパート (行) を描く。五線・小節線・小節ごとの音符・休符・仮表示 (マウスの下のゴースト) まで。
-- | t0〜t1 は描く範囲 (ティック)、end は曲の終わり。選択中のパートは濃く、それ以外は薄い色で描く
drawPartRow :: Env -> St -> View -> Int -> Number -> Number -> Number -> Effect Unit
drawPartRow env st v r t0 t1 end = for_ (A.index st.score.parts r) \p -> do
  hv <- Ref.read env.hover
  dr <- Ref.read env.drag
  let c = env.ctx
  drawStaff c st v r end
  drawBars env st v r p t0 t1 end
  drawEndLine st.score c v r end
  -- 入力位置の予告 (半透明の符頭)
  case hv of
    Just h | h.row == r && st.mode == "input" && isNothing dr -> drawGhostNote c st v r p h
    _ -> pure unit

-- | 1 パート分の行の背景と五線
drawStaff :: D.Ctx -> St -> View -> Int -> Number -> Effect Unit
drawStaff c st v r end = do
  let
    top = rowTop v r
    sb = staffBottom v r
  when (r == st.cur) do
    D.setFill c colCurRow
    D.fillRect c v.gutter top v.w staffH
  -- 五線 (曲の終わりより後ろは薄くする)
  let xEnd = min v.w (xOf v (SM.barCeil st.score end))
  D.setFill c colLine
  forE 0 staffLines \i -> D.fillRect c v.gutter (sb - toN i * ls) (max 0.0 (xEnd - v.gutter)) 1.0
  D.setFill c colLinePast
  forE 0 staffLines \i -> D.fillRect c (max v.gutter xEnd) (sb - toN i * ls) v.w 1.0
  -- 区切り線
  D.setFill c colRowSep
  D.fillRect c v.gutter (top + staffH - 1.0) v.w 1.0

-- | 見えている範囲の小節線と、小節ごとの音符・休符
drawBars :: Env -> St -> View -> Int -> Part -> Number -> Number -> Number -> Effect Unit
drawBars env st v r p t0 t1 end = do
  let
    c = env.ctx
    sb = staffBottom v r
    isCur = r == st.cur
    notes = p.notes
    nn = A.length notes
  -- t0 より前から鳴っている音符も拾う
  let firstBar = SM.barAt st.score t0
  jRef <- Ref.new (lowerBound notes (SM.barStart st.score firstBar - whole * 4.0))
  let lastBar = SM.barAt st.score t1 + 1
  forE firstBar (lastBar + 1) \b -> do
    let
      b0 = SM.barStart st.score b
      b1 = SM.barStart st.score (b + 1)
      -- この小節の拍子と調 (区切りで変わる)
      here = st { score = SM.localAt b0 st.score }
      k = curKeyOf here.score
    when (b0 < t1) do
      -- 小節線
      D.setFill c colBar
      when (b0 > 0.0) $ D.fillRect c (N.round (xOf v b0)) (sb - staffSpan) 1.0 (staffSpan + 1.0)
      unless (b0 >= end && not (A.any (\n -> n.tick >= b0 && n.tick < b1) notes)) do
        j0 <- Ref.read jRef
        let
          -- この小節より前に鳴り終わった音を飛ばす (次の小節は、その続きから探せばよい)
          skip jj = case A.index notes jj of
            Just n | n.tick + n.len <= b0 -> skip (jj + 1)
            _ -> jj
          j = skip j0
          -- この小節の中で鳴っている音 (前の小節から続く音も含む)
          collectBar kk acc
            | kk >= nn = acc
            | otherwise = case A.index notes kk of
                Just n | n.tick < b1 -> collectBar (kk + 1) (if n.tick + n.len > b0 then A.snoc acc n else acc)
                _ -> acc
          inBar = collectBar j []
          items = if p.rhythm then drumItems here p inBar b0 b1 isCur else melodyItems here k p inBar b0 b1 isCur
        Ref.write j jRef
        drawItems c here v r items b0 b1 p.rhythm

-- | 曲の終わりの終止線
drawEndLine :: Score -> D.Ctx -> View -> Int -> Number -> Effect Unit
drawEndLine s c v r end = when (end > 0.0) do
  let
    xe = N.round (xOf v (SM.barCeil s end))
    sb = staffBottom v r
  D.setFill c colNote
  D.fillRect c (xe - 4.0) (sb - staffSpan) 1.0 (staffSpan + 1.0)
  D.fillRect c (xe - 1.0) (sb - staffSpan) 3.0 (staffSpan + 1.0)

-- | マウスの下に置かれる予定の音 (半透明の符頭と音名)
drawGhostNote :: D.Ctx -> St -> View -> Int -> Part -> Hover -> Effect Unit
drawGhostNote c st v r p h = do
  let
    k = SM.keyAt st.score h.tick
    -- 五線上の位置 (下の線が 0)
    pos = if p.rhythm then drumPos h.value else (SM.spell h.value k).d - clefRef (clefOf p)
    x = xOf v h.tick + headOff
    y = yOfPos v r pos
  ledger c v x r pos pos colGhost false false
  D.setFill c colGhost
  D.setStroke c colGhost
  if p.rhythm then drumHead c x y (drumHeadOf (Mml.drumChar h.value)) colGhost false
  else noteHead c x y (if st.baseLen >= whole / 2.0 then "hollow" else "filled")
  -- 符頭の右上に、音名 (和音に足すときは「(和音)」を付ける) か、打楽器の名前を書く
  D.setFont c (uiFont "10px")
  D.setTextBaseline c "middle"
  D.fillText c (if p.rhythm then at "" h.value Txt.names.drums else if h.join then Txt.score.chordPreview { note: noteLabel k h.value } else noteLabel k h.value) (x + 9.0) (y - 8.0)

-- 1 小節分の描画要素 (休符、または和音・単音)
type Head = { pos :: Int, kind :: String, color :: String, acc :: String, id :: Int }

-- | 小節の中の描画要素 1 つ (休符、単音、または和音)。
-- | rest 休符か、s・e 始まりと終わり (ティック)、t 符頭を描く時刻、sh 音符の形、heads 符頭 (休符なら空)、
-- | tieIn 前の小節から続くタイがあるか、tieOut 後ろへタイを引くか、tieTo タイの行き先の時刻 (Nothing なら小節の終わりまで)、
-- | color 色、stemUp 符尾の向き (Nothing なら音の位置から決める)
type Item =
  { rest :: Boolean
  , s :: Number
  , e :: Number
  , t :: Number
  , sh :: Shape
  , heads :: Array Head
  , tieIn :: Boolean
  , tieOut :: Boolean
  , tieTo :: Maybe Number
  , color :: String
  , stemUp :: Maybe Boolean
  }

-- | 休符の描画要素を作る (s から e まで)
restItem :: Number -> Number -> Item
restItem s e = { rest: true, s, e, t: s, sh: shape3, heads: [], tieIn: false, tieOut: false, tieTo: Nothing, color: colRest, stemUp: Nothing }

-- | 符頭の色 (選択中のパートで選択された音は選択色、選択中のパートの音は通常色、他のパートの音は薄い色)
headColor :: St -> Boolean -> SNote -> String
headColor st isCur n = if Set.member n.id st.sel && isCur then colSel else if isCur then colNote else colOther

-- | 同じ時刻に始まる音符のまとまり (和音)。len は一番長い音の長さ
type Group = { tick :: Number, len :: Number, notes :: Array SNote }

-- | 音符を開始時刻ごとの和音にまとめる (開始時刻順に並んでいる前提)。長さは和音の中で一番長いもの
groupByTick :: Array SNote -> Array Group
groupByTick = foldl step []
  where
  step gs n = case A.last gs of
    Just g | g.tick == n.tick -> fromMaybe gs (A.modifyAt (A.length gs - 1) (\x -> x { notes = A.snoc x.notes n, len = max x.len n.len }) gs)
    _ -> A.snoc gs { tick: n.tick, len: n.len, notes: [ n ] }

-- | 1 小節のメロディの音符から、描く要素 (音符・休符・タイ) を作る。
-- | 小節をまたぐ音は小節ごとに分けてタイでつなぎ、1 つの音符の形で書けない長さは、書ける長さに分けてタイでつなぐ。
-- | 臨時記号は、調号と小節内でそれまでに出た変化から、必要なときだけ付ける (小節の始めからやり直し)。
-- | 空いた所は休符にする。符幹の向き (stemUp) はここでは決めず、drawItems が音の位置から決める。
-- |
-- | 引数: k 調号 (♯の数。♭は負)、inBar この小節に掛かる音符 (開始時刻順)、b0・b1 小節の始めと終わり (tick)、isCur 選んでいるパートか。
-- | 小節の頭から和音を 1 つずつ見て、次の 3 つを引き継ぎながら進む。
-- |   pos0      どこまで描く要素で埋めたか (ここから次の音までが空いていれば休符になる)
-- |   items     できた要素
-- |   accState  この小節で今効いている臨時記号 (全音階番号 → 変化)
melodyItems :: St -> Int -> Part -> Array SNote -> Number -> Number -> Boolean -> Array Item
melodyItems st k p inBar b0 b1 isCur =
  let
    ref = clefRef (clefOf p)
    step acc g =
      let
        -- 前後の小節にはみ出す音は、この小節に入る部分 (s〜e) だけを描く
        s = max g.tick b0
        e = min (g.tick + g.len) b1
        hr = spellHeads st k ref b0 isCur acc.accState g.notes
      in
        -- 前の音がまだ鳴っている間に始まる音は、1 つの声部では書けないので描かない
        if s < acc.pos0 then acc
        else
          { pos0: e
          , items: fillRest acc.items acc.pos0 s <> tiedItems hr.heads (if isCur then colNote else colOther) s e { before: g.tick < b0, after: g.tick + g.len > b1 }
          , accState: hr.accState
          }
    r = foldl step { pos0: b0, items: [], accState: Map.empty } (groupByTick inBar)
  in
    fillRest r.items r.pos0 b1

-- | from から to まで空いていれば、休符を後ろに足す (空いていなければそのまま)。
-- | 小節の途中の空きと、最後の音から小節の終わりまでの空きの、両方に使う
fillRest :: Array Item -> Number -> Number -> Array Item
fillRest items from to = if from < to then A.snoc items (restItem from to) else items

-- | 和音の音を符頭にし、臨時記号が要るかを決める。accs は、この小節で今効いている変化 (全音階番号 → 変化)。
-- |
-- | 全音階番号 (sp.d) は、五線の段を下から数えた番号。ド♯とドは同じ番号で、変化 (sp.acc: 1 = ♯、-1 = ♭、0 = なし) だけが違う。
-- | 同じ段で最後に出た変化 (無ければ調号) と違うときだけ記号を付け、同じなら省く。記号は次の小節で効き目が切れる。
-- | 和音の中でも 1 音ずつ順に見るので、返す accState は、この和音の後で効いている変化になる。
-- | 前の小節から続く音 (b0 より前に始まった音) には臨時記号を付けず、変化も覚えない
spellHeads :: St -> Int -> Int -> Number -> Boolean -> Map.Map Int Int -> Array SNote -> { accState :: Map.Map Int Int, heads :: Array Head }
spellHeads st k ref b0 isCur accs = foldl step { accState: accs, heads: [] }
  where
  keyAccs = SM.keyAccs k
  step r n =
    let
      sp = SM.spell n.note k
      -- 前の小節から続く音 (starts でない音) には臨時記号を付けず、小節の中の記号の状態 (accState) も変えない
      starts = n.tick >= b0
      -- その段でいま有効な変化: 同じ小節で先に付いた記号、なければ調号
      inForce = fromMaybe (at 0 (modP sp.d 7) keyAccs) (Map.lookup sp.d r.accState)
      acc
        | not starts || sp.acc == inForce = ""
        | sp.acc > 0 = "♯"
        | sp.acc < 0 = "♭"
        | otherwise = "♮"
    in
      { accState: if starts then Map.insert sp.d sp.acc r.accState else r.accState
      , heads: A.snoc r.heads { pos: sp.d - ref, kind: "n", color: headColor st isCur n, acc, id: n.id }
      }

-- | s から e までの音を、書ける長さの音符に分けてタイでつなぐ。臨時記号は最初の音符だけに付ける
-- | (例: 2 拍半の長さは、2 分音符と 8 分音符をタイでつなぐ)。
-- | タイは「出る側」(tieOut。次の音符 tieTo まで、または小節の終わりまで引く) と、
-- | 「入る側」(tieIn。前の小節から続いてくる短い線) に分けて記録する。
-- | over は、音が小節の前 (before)・後ろ (after) にはみ出しているか
tiedItems :: Array Head -> String -> Number -> Number -> { before :: Boolean, after :: Boolean } -> Array Item
tiedItems heads color s e over = (foldl step { i: 0, t: s, items: [] } shapes).items
  where
  -- 長さを、書ける音符の形に大きい順に分けたもの
  shapes = shapesOf (e - s)
  lastIndex = A.length shapes - 1
  -- 音符の形 1 つ分を加える。i 何個目か、t 次の音符の始まり。
  -- 臨時記号は最初の音符だけに付け、間はタイでつなぐ (小節の前後にもはみ出していれば、その向きにもつなぐ)
  step acc sh =
    let
      first = acc.i == 0
      last = acc.i == lastIndex
      next = acc.t + sh.ticks
    in
      { i: acc.i + 1
      , t: next
      , items: A.snoc acc.items
          { rest: false
          , s: acc.t
          , e: next
          , t: acc.t
          , sh
          , heads: if first then heads else map (_ { acc = "" }) heads
          , tieIn: first && over.before
          , tieOut: not last || over.after
          , tieTo: if last then Nothing else Just next
          , color
          , stemUp: Nothing
          }
      }

-- | 1 小節のリズム (ドラム) の音符から、描く要素を作る (melodyItems のドラム版。打楽器用の符頭を使う)
drumItems :: St -> Part -> Array SNote -> Number -> Number -> Boolean -> Array Item
drumItems st _ inBar b0 b1 isCur =
  let
    groups = groupByTick (A.filter (\n -> n.tick >= b0) inBar)
    color = if isCur then colNote else colOther
    -- 同じ時刻の音を 1 つの和音として、左から順に置く。前の音符の長さに隠れる音は飛ばす
    step acc (Tuple gi g) =
      if g.tick < acc.pos0 then acc
      else
        let
          next = maybe b1 _.tick (A.index groups (gi + 1))
          -- 音符の長さは、次の音か小節の終わりまで。書ける形 (付点・3 連符を含む) のうち、入る最大のものを使い、残りは休符で埋める
          len = min (fromMaybe 0.0 (maximum (map _.len g.notes))) (min (next - g.tick) (b1 - g.tick))
          sh = fromMaybe shape3 (A.head (shapesOf len))
          it =
            { rest: false, s: g.tick, e: g.tick + sh.ticks, t: g.tick, sh, color, stemUp: Just true
            , heads: g.notes <#> \h -> { pos: drumPos h.drum, kind: drumHeadOf (Mml.drumChar h.drum), color: headColor st isCur h, acc: "", id: h.id }
            , tieIn: false, tieOut: false, tieTo: Nothing
            }
        in
          { pos0: g.tick + sh.ticks, items: A.snoc (fillRest acc.items acc.pos0 g.tick) it }
    r = foldl step { pos0: b0, items: [] } (A.mapWithIndex Tuple groups)
  in
    fillRest r.items r.pos0 b1

-- | 連桁でつなぐ単位 (拍)
beamUnit :: Score -> Number
beamUnit s
  | s.meter.den == 8 && s.meter.num `mod` 3 == 0 && s.meter.num > 3 = tpq * 1.5 -- 6/8 などは付点 4 分ごと
  | s.meter.den == 8 = barTicks s
  | otherwise = tpq

-- | 連桁の組: 拍の番号、3 連符か、要素の番号、符尾が上向きか
type BeamGroup = { beat :: Int, tri :: Boolean, idx :: Array Int, up :: Boolean }

-- | 描いた和音の符尾の位置。stemX 符尾の x、yFar 根元の側の符頭の y、yNear 連桁に近い符頭の y。連桁を後から描くときに使う
type Geo = { stemX :: Number, yFar :: Number, yNear :: Number }

-- | 和音の音の位置の中央 (一番上と一番下の平均)。符尾の向きを決めるのに使う
midOf :: Item -> Number
midOf it = toN (fromMaybe 0 (minimum (map _.pos it.heads)) + fromMaybe 0 (maximum (map _.pos it.heads))) / 2.0

-- | 連桁でつなぐ要素の組を決める: 同じ拍の中で続く、8 分音符以下の音 (休符と、3 連符かどうかの変わり目で切る)。
-- | 組の符尾の向き (up) は、音の位置の平均で決める (リズムのパートは、いつも上)
beamGroups :: Score -> Number -> Boolean -> Array Item -> Array BeamGroup
beamGroups score b0 rhythm items = map direct (A.filter (\g -> A.length g.idx > 1) (foldl step { open: false, groups: [] } (A.mapWithIndex Tuple items)).groups)
  where
  unit = beamUnit score
  step acc (Tuple i it) =
    if it.rest || it.sh.typ < 8 then acc { open = false }
    else
      let beat = Int.floor ((it.t - b0) / unit)
      in case A.last acc.groups of
        Just g | acc.open && g.beat == beat && g.tri == it.sh.tri ->
          acc { groups = fromMaybe acc.groups (A.modifyAt (A.length acc.groups - 1) (\x -> x { idx = A.snoc x.idx i }) acc.groups) }
        _ -> { open: true, groups: A.snoc acc.groups { beat, tri: it.sh.tri, idx: [ i ], up: rhythm } }
  direct g = g { up = rhythm || (sum (A.mapMaybe (map midOf <<< A.index items) g.idx) / toN (A.length g.idx)) < toN midLine }

-- | 連桁でつながない音の、符尾の向き (上なら true)
itemUp :: Item -> Boolean
itemUp it = fromMaybe (midOf it < toN midLine) it.stemUp

-- | 描く要素を実際に描く。符頭・加線・臨時記号・符幹・旗・連桁 (drawBeam)・付点・タイ・休符・3 連符の記号
drawItems :: D.Ctx -> St -> View -> Int -> Array Item -> Number -> Number -> Boolean -> Effect Unit
drawItems c st v r items b0 b1 rhythm = case items of
  [ it ] | it.rest && it.s == b0 && it.e == b1 -> do
    -- 小節全体の休符
    D.setFill c colRest
    D.fillRect c ((xOf v b0 + xOf v b1) / 2.0 - 5.0) (yOfPos v r (linePos 4)) 10.0 (ls / 2.0)
  _ -> do
    let
      groups = beamGroups st.score b0 rhythm items
      itemAt i = A.index items i
      beamOf = Map.fromFoldable (A.concat (A.mapWithIndex (\gi g -> map (\i -> Tuple i gi) g.idx) groups))
      upOf i it = maybe (itemUp it) _.up (Map.lookup i beamOf >>= A.index groups)
    -- 符頭・休符を描く
    geos <- A.foldM
      ( \acc (Tuple i it) ->
          if it.rest then do
            drawRests c v r it.s it.e
            pure acc
          else do
            g <- drawChord c v r it (upOf i it) (Map.member i beamOf) b1
            pure (Map.insert i g acc)
      )
      Map.empty
      (A.mapWithIndex Tuple items)
    -- 連桁
    for_ groups \g ->
      drawBeam c (A.mapMaybe (\i -> (\it geo -> { it, geo }) <$> itemAt i <*> Map.lookup i geos) g.idx) g.up g.tri

-- | 符尾の太さと長さ (連桁でないとき)
stemWidth :: Number
stemWidth = 1.2

-- | 連桁でない符尾の長さ (線の間隔 3.5 個分 = 1 オクターブ)
stemLen :: Number
stemLen = 3.5 * ls

-- | 和音 (または単音) の符頭・臨時記号・加線・付点・タイ・符尾 (連桁でなければ旗も)
drawChord :: D.Ctx -> View -> Int -> Item -> Boolean -> Boolean -> Number -> Effect Geo
drawChord c v r it up beamed b1 = do
  let
    -- hs0 低い順の符頭、dxs 2 度で隣り合う符頭を左右によける量、hollow 白抜きか (全音符・2 分音符)、
    -- maxDx・leftMost よけた符頭の右端と左端 (付点と臨時記号を、その外側に置く)
    x = xOf v it.t + headOff
    sh = it.sh
    hs0 = if A.length it.heads < 2 then it.heads else A.sortWith _.pos it.heads -- 単音 (大半) は並べ替えない
    n = A.length hs0
    posAt i = maybe 0 _.pos (A.index hs0 i)
    dxs = headShifts up (map _.pos hs0)
    hs = A.zipWith (\h dx -> { h, dx }) hs0 dxs
    minPos = posAt 0
    maxPos = posAt (n - 1)
    hollow = sh.typ <= 2
    maxDx = max 0.0 (fromMaybe 0.0 (maximum dxs))
    leftMost = min 0.0 (fromMaybe 0.0 (minimum dxs))
  -- 加線 → 符頭 → 付点 → 臨時記号の順。付点は、線の上の音なら、線に重ならないように上の間へずらす
  ledger c v x r minPos maxPos colBar (A.any (_ > 0.0) dxs) (A.any (_ < 0.0) dxs)
  foreachE hs \{ h, dx } -> do
    let y = yOfPos v r h.pos
    D.setFill c h.color
    D.setStroke c h.color
    if h.kind == "n" then noteHead c (x + dx) y (if sh.typ == 1 then "whole" else if hollow then "hollow" else "filled")
    else drumHead c (x + dx) y h.kind h.color hollow
    when (sh.dots > 0) $ dot c (x + 8.5 + maxDx) (y - (if modP h.pos 2 == 0 then ls / 2.0 else 0.0)) h.color
  drawAccidentals c v r (x - 5.5 + leftMost) (map _.h hs)
  -- タイ
  when it.tieOut do
    let x2 = maybe (xOf v b1 + 4.0) (\t -> xOf v t + headOff) it.tieTo
    foreachE hs0 \h -> tie c x x2 (yOfPos v r h.pos) h.color up
  when it.tieIn $ foreachE hs0 \h -> tie c (xOf v (max 0.0 (it.t - 1.0)) - headLead) x (yOfPos v r h.pos) h.color up
  -- 符尾
  let
    stemX = if up then x + 3.9 else x - 4.3
    yFar = yOfPos v r (if up then minPos else maxPos) -- 符尾の根元 (連桁から遠い符頭)
    yNear = yOfPos v r (if up then maxPos else minPos) -- 連桁に近い符頭
  when (sh.typ >= 2 && not beamed) do
    D.setFill c it.color
    let y2 = if up then yNear - stemLen else yNear + stemLen
    D.fillRect c stemX (min yFar y2) stemWidth (N.abs (y2 - yFar))
    flags c (stemX + 0.6) y2 sh.typ (if up then 1.0 else -1.0) it.color
    when sh.tri $ tri c x (if up then y2 - 7.0 else y2 + 8.0) it.color
  pure { stemX, yFar, yNear }

-- | 2 度でぶつかる符頭を、符尾の反対側にずらす量 (px)。ps は符頭の位置 (低い順) で、返す並びもその順。
-- |
-- | 隣の段の符頭 (ドとレなど) は同じ列に置くと重なるので、片方を右か左の列へ移す。
-- | 符尾が上向きなら、下から順に見て上の音を右 (符尾の右側) へ、下向きなら、上から順に見て下の音を左 (符尾の左側) へ移す。
-- | 3 つ以上続くときは 1 つおきに移す (ド・レ・ミなら、レだけを移す)
headShifts :: Boolean -> Array Int -> Array Number
headShifts up ps = if up then shifts headShift ps else A.reverse (shifts (-headShift) (A.reverse ps))
  where
  -- 並びの順に見て、直前の符頭 (prev) と 1 段違いで、しかも直前が動いていなければ dx だけ動かす
  shifts :: Number -> Array Int -> Array Number
  shifts dx qs = (foldl (step dx) { prev: Nothing, out: [] } qs).out
  step dx acc q =
    let
      touching = case acc.prev of
        Just b -> (q - b.pos == 1 || b.pos - q == 1) && b.dx == 0.0
        Nothing -> false
      d = if touching then dx else 0.0
    in
      { prev: Just { pos: q, dx: d }, out: A.snoc acc.out d }

-- | 和音の臨時記号を、上の音から順に描く。right は一番右の列の右端 (px)。
-- |
-- | 記号は縦に長いので、近い音の記号を同じ列に置くと重なる。右の列から順に見て、すでに描いたどの記号とも
-- | 6 段以上離れている最初の列に置く。どの列にも置けなければ、左に新しい列 (8 px 間隔) を作る
drawAccidentals :: D.Ctx -> View -> Int -> Number -> Array Head -> Effect Unit
drawAccidentals c v r right heads = do
  useGlyphs c ls "right"
  void $ A.foldM place [] (A.reverse (A.filter (\h -> h.acc /= "") heads))
  D.setTextAlign c "left"
  where
  -- cols: 列ごとの、もう描いた記号の位置 (先頭が一番右の列)。1 つ描くたびに、位置を足した cols を次へ渡す
  place cols h = do
    let
      -- 上下の間が線 3 本分より近い記号どうしは重なるので、同じ列には置かない
      near q = N.abs (toN (q - h.pos)) < 6.0
      col = fromMaybe (A.length cols) (A.findIndex (not <<< A.any near) cols)
    D.setFill c h.color
    D.fillText c (accGlyph h.acc) (right - toN col * 8.0) (yOfPos v r h.pos)
    pure (fromMaybe (A.snoc cols [ h.pos ]) (A.modifyAt col (_ `A.snoc` h.pos) cols))
  accGlyph = case _ of
    "♮" -> naturalG
    "♭" -> flatG
    _ -> sharpG

-- | 連桁の形: 符尾の長さ、どの符尾もこれより短くしない長さ、線の太さ、線と線の間隔、部分連桁の長さ
beamStemLen :: Number
beamStemLen = 3.3 * ls

-- | 連桁の符尾の最小の長さ
minStemLen :: Number
minStemLen = 2.6 * ls

-- | 連桁の線の太さ (px)
beamThickness :: Number
beamThickness = 3.2

-- | 16 分音符以下で、重ねる連桁の間隔 (px)
beamGap :: Number
beamGap = 5.0

-- | 隣とつながらない部分連桁の長さ (px)
beamStub :: Number
beamStub = 7.0

-- | 連桁の上下の位置を決める。x を渡すと、そこでの (符幹の付け根から遠い側の) y を返す。
-- | 最初と最後の音符の符幹の先を結び (傾きは最大でも線 1 本分)、
-- | どの符幹も短くなりすぎないように、傾きはそのままで全体をずらす。dir は連桁のある向き (-1 上、1 下)
beamLine :: Number -> Array Geo -> Geo -> Geo -> Number -> Number
beamLine dir all' first last = \x -> lineY x + shift
  where
  ya = first.yNear + dir * beamStemLen
  end = last.yNear + dir * beamStemLen
  yb = if N.abs (end - ya) > ls then ya + N.sign (end - ya) * ls else end
  lineY x = if last.stemX == first.stemX then ya else ya + ((yb - ya) * (x - first.stemX)) / (last.stemX - first.stemX)
  -- 音符ごとに足りない分を調べ、一番大きいものに合わせる
  shift = foldl (\acc g -> let lack = g.yNear + dir * minStemLen - lineY g.stemX in if dir < 0.0 then min acc lack else max acc lack) 0.0 all'

-- | 連桁 (符幹の先をつなぐ太い横線) と、その符幹を描く。triG は 3 連符の記号を付けるか
drawBeam :: D.Ctx -> Array { it :: Item, geo :: Geo } -> Boolean -> Boolean -> Effect Unit
drawBeam c its up triG = case { first: A.head its, last: A.last its } of
  { first: Just first, last: Just last } -> do
    let
      dir = if up then -1.0 else 1.0
      x0 = first.geo.stemX
      x1 = last.geo.stemX
      beamY = beamLine dir (map _.geo its) first.geo last.geo
      -- level 本目 (0 から) の横線を、xa から xb まで描く。2 本目からは、符頭に近い側へ重ねる
      bar xa xb level = do
        let
          off = -dir * toN level * beamGap
          ya = beamY xa + off
          yb = beamY xb + off
        D.beginPath c
        D.moveTo c xa ya
        D.lineTo c (xb + stemWidth) yb
        D.lineTo c (xb + stemWidth) (yb - dir * beamThickness)
        D.lineTo c xa (ya - dir * beamThickness)
        D.closePath c
        D.fill c
      -- 音符ごとの横線の数 (8 分音符 1 本、16 分音符 2 本、…)
      levels = map (\q -> max 1 (log2i q.it.sh.typ - 2)) its
      count = A.length its
      stemXAt i = maybe 0.0 (_.geo.stemX) (A.index its i)
    D.setFill c first.it.color
    foreachE its \q -> do
      let y = beamY q.geo.stemX
      D.fillRect c q.geo.stemX (min q.geo.yFar y) stemWidth (N.abs (y - q.geo.yFar))
    -- 1 本目は端から端まで。2 本目からは、その本数のある音符がとなり合う所だけをつなぐ
    bar x0 x1 0
    forE 2 (fromMaybe 1 (maximum levels) + 1) \l -> forE 0 count \i -> when (at 0 i levels >= l) do
      if i + 1 < count && at 0 (i + 1) levels >= l then bar (stemXAt i) (stemXAt (i + 1)) (l - 1)
      else unless (i > 0 && at 0 (i - 1) levels >= l) do
        -- 部分連桁: 両どなりとつながらない音符には、短い横線を付ける (先頭の音符は右へ、ほかは左へ)
        if i == 0 then bar (stemXAt i) (stemXAt i + beamStub) (l - 1)
        else bar (stemXAt i - beamStub) (stemXAt i) (l - 1)
    when triG $ tri c ((x0 + x1) / 2.0) (beamY ((x0 + x1) / 2.0) + (if up then -8.0 else 9.0)) first.it.color
  _ -> pure unit

-- | 空いている区間 (s〜e) を、書ける休符に分けて順に描く
drawRests :: D.Ctx -> View -> Int -> Number -> Number -> Effect Unit
drawRests c v r s e = void $ A.foldM (\t sh -> do
  restGlyph c v (xOf v t + headOff - 3.0) r sh
  pure (t + sh.ticks)) s (shapesOf (e - s))

-- | 休符の記号 1 つと、付点・3 連符の印を描く。x は左端、r はパートの行
restGlyph :: D.Ctx -> View -> Number -> Int -> Shape -> Effect Unit
restGlyph c v x r sh = do
  let
    -- SMuFL の休符の原点: 全休符は第 4 線 (ぶら下がる)、2 分休符は第 3 線 (乗る)、他も中央の線
    y = yOfPos v r (if sh.typ == 1 then linePos 4 else midLine)
    ymid = yOfPos v r midLine
  D.setFill c colRest
  useGlyphs c ls "left"
  D.fillText c (restG sh.typ) (x - 1.0) y
  when (sh.dots > 0) $ dot c (x + 10.0) (ymid - ls / 2.0) colRest
  when sh.tri $ tri c x (yOfPos v r (topLine + 2)) colRest

-- | 符頭 (SMuFL の符頭。原点は左端・音の高さ)
noteHead :: D.Ctx -> Number -> Number -> String -> Effect Unit
noteHead c x y kind = do
  useGlyphs c ls "center"
  D.fillText c (if kind == "whole" then headWhole else if kind == "filled" then headBlack else headHalf) x y

-- | ドラムの符頭を描く。kind は × 印・丸・三角などの種類、hollow は白抜きかどうか
drumHead :: D.Ctx -> Number -> Number -> String -> String -> Boolean -> Effect Unit
drumHead c x y kind color hollow = do
  D.setFill c color
  D.setStroke c color
  D.setLineWidth c 1.5
  case kind of
    "n" -> noteHead c x y (if hollow then "hollow" else "filled")
    -- ひし形 (カウベルなど)
    "d" -> polygon [ 0.0 /\ -4.0, 4.0 /\ 0.0, 0.0 /\ 4.0, -4.0 /\ 0.0 ]
    -- 上向きの三角 (コンガ)
    "t" -> polygon [ 0.0 /\ -4.0, 4.2 /\ 3.4, -4.2 /\ 3.4 ]
    -- × 印 (シンバル・ハイハットなど)。"xo" は、上に「開く」の小さな丸を付ける
    _ -> do
      D.beginPath c
      D.moveTo c (x - cross) (y - cross)
      D.lineTo c (x + cross) (y + cross)
      D.moveTo c (x + cross) (y - cross)
      D.lineTo c (x - cross) (y + cross)
      D.stroke c
      when (kind == "xo") do
        D.beginPath c
        D.arc c x (y - 9.0) 2.6 0.0 (N.pi * 2.0)
        D.setLineWidth c 1.0
        D.stroke c
  D.setLineWidth c 1.0
  where
  cross = 3.5 -- × 印の中心から端まで (px)
  -- 中心からの位置 (px) を順に結んだ多角形
  polygon corners = do
    D.beginPath c
    forWithIndex_ corners \i (dx /\ dy) -> (if i == 0 then D.moveTo else D.lineTo) c (x + dx) (y + dy)
    D.closePath c
    if hollow then D.stroke c else D.fill c

-- | 加線 (五線の外の音のための短い線)
ledger :: D.Ctx -> View -> Number -> Int -> Int -> Int -> String -> Boolean -> Boolean -> Effect Unit
ledger c v x r minPos maxPos color right left = do
  D.setFill c color
  let
    x0 = x - 7.0 - (if left then headShift else 0.0)
    w = 14.0 + (if left then headShift else 0.0) + (if right then headShift else 0.0)
  -- 加線は、下は位置 -2, -4 …、上は一番上の線の 2 つ上から 2 つおき
  when (minPos <= -2) $ forE 1 (divF (-minPos) 2 + 1) \i -> D.fillRect c x0 (yOfPos v r (-2 * i)) w 1.0
  when (maxPos >= topLine + 2) $ forE staffLines (divF maxPos 2 + 1) \i -> D.fillRect c x0 (yOfPos v r (2 * i)) w 1.0

-- | 符尾 (x は符幹の右端 (下向きは左端)、y は符幹の先)
flags :: D.Ctx -> Number -> Number -> Int -> Number -> String -> Effect Unit
flags c x y typ dir color = when (typ >= 8) do
  D.setFill c color
  useGlyphs c ls "left"
  D.fillText c (flagG typ (dir > 0.0)) (x - 0.6) y

-- | 付点を描く
dot :: D.Ctx -> Number -> Number -> String -> Effect Unit
dot c x y color = do
  D.setFill c color
  D.beginPath c
  D.arc c x y 1.6 0.0 (N.pi * 2.0)
  D.fill c

-- | 3 連符の記号 "3" を描く
tri :: D.Ctx -> Number -> Number -> String -> Effect Unit
tri c x y color = do
  D.setFill c color
  D.setFont c "italic 9px serif"
  D.setTextAlign c "center"
  D.setTextBaseline c "middle"
  D.fillText c "3" x y
  D.setTextAlign c "left"

-- | タイ (同じ高さの音をつなぐ弧線) を描く。符尾と反対側に出す。短すぎるときは描かない
tie :: D.Ctx -> Number -> Number -> Number -> String -> Boolean -> Effect Unit
tie c x1 x2 y color stemUp = unless (x2 - x1 < 4.0) do
  let
    up = not stemUp -- 符尾と反対側
    yy = y + (if up then -5.0 else 5.0)
    h = min 7.0 ((x2 - x1) / 5.0 + 2.0)
  D.setStroke c color
  D.setLineWidth c 1.2
  D.beginPath c
  D.moveTo c (x1 + 3.0) yy
  D.quadTo c ((x1 + x2) / 2.0) (yy + (if up then -h else h)) (x2 - 3.0) yy
  D.stroke c
  D.setLineWidth c 1.0
