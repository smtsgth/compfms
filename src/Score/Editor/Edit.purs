-- | 楽譜エディタの編集操作 (入力・削除・移動・コピー・元に戻す・MML への書き出し) と、
-- | 画面の表示の更新 (ステータス行・ツールバー・パート一覧・設定欄)
module Score.Editor.Edit where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, for_, maximum, minimum, traverse_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number as N
import Data.Set as Set
import Data.String as S
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Icons as Icons
import Mml as Mml
import Presets (drumFirst)
import Score.Editor.Base (Env, Snap, St, curKeyOf, curLen, curPart, extendEnd, getView, header, modifyPart, noteLabel, selected, songEnd, staffH, whole)
import Score.Editor.Draw (partIconKey, render, updateSize)
import Score.Model as SM
import Score.Model (Part, SNote, Score)
import Util (at, clampI, fmtNum, noteName, toN, trackColor, truncI)
import Web.Dom as D
import UiText as Txt

-- | 「元に戻す」の履歴の最大の件数
maxUndo :: Int
maxUndo = 200

-- | 編集してから MML に書き戻すまで待つ時間 (ミリ秒)
exportDelayMs :: Int
exportDelayMs = 250

-- | 試聴で鳴らす長さ (ミリ秒)。ドラムと、それ以外
drumPreviewMs :: Int
drumPreviewMs = 200

-- | ドラム以外の音の試聴の長さ
notePreviewMs :: Int
notePreviewMs = 280

-- | 元に戻す・やり直し用に、いまの楽譜・選択パート・カーソルを記録する
snapshot :: Env -> Effect Snap
snapshot env = do
  st <- Ref.read env.st
  pure { score: st.score, cur: st.cur, cursor: st.cursor }

-- | 編集の前に呼ぶ。いまの状態を「元に戻す」の履歴 (最大 maxUndo 件) に積み、「やり直し」の履歴を空にする
pushUndo :: Env -> Effect Unit
pushUndo env = do
  s <- snapshot env
  Ref.modify_ (\u -> let u2 = A.snoc u s in if A.length u2 > maxUndo then A.drop 1 u2 else u2) env.undoStack
  Ref.write [] env.redoStack

-- | 編集を 1 つ行う: 元に戻す記録を取り、状態を f で書き換え、表示と MML を更新する。
-- | 楽譜を変える操作は、ほぼすべてこれを通す (ドラッグのように、記録を最初の 1 回だけにする操作は、順に自分で呼ぶ)
-- |
-- | f には、いまの状態が渡る。先に読んだ状態から新しい状態を作ってあるときは、引数を使わずに `edit env \_ -> 新しい状態` と書く。
-- | 何も変わらない操作で呼ぶと「元に戻す」が 1 回空振りするので、変えるものがあるかは、呼ぶ前に確かめる
edit :: Env -> (St -> St) -> Effect Unit
edit env f = do
  -- 記録は書き換える前の状態を写すので、必ず先に取る
  pushUndo env
  Ref.modify_ f env.st
  -- false は「MML への書き戻しを省かない」(noExport)。楽譜の側で直したので、MML 欄にも反映する
  changed env false

-- | 記録した状態に戻す (選択は解除し、音符の id の連番も合わせる)
restore :: Env -> Snap -> Effect Unit
restore env s = do
  Ref.modify_ (\st -> st { score = s.score, cur = clampI 0 (A.length s.score.parts - 1) s.cur, cursor = s.cursor, sel = Set.empty }) env.st
  -- 戻した楽譜にある id と、これから作る音符の id がぶつからないようにする
  Ref.modify_ (max (SM.maxId s.score + 1)) env.nextId

-- | 元に戻す。いまの状態を「やり直し」に積んでから、履歴の最後の状態に戻す
undo :: Env -> Effect Unit
undo env = do
  u <- Ref.read env.undoStack
  for_ (A.last u) \s -> do
    cur <- snapshot env
    Ref.modify_ (_ `A.snoc` cur) env.redoStack
    Ref.write (fromMaybe [] (A.init u)) env.undoStack
    restore env s
    changed env false

-- | やり直す (undo の逆)
redo :: Env -> Effect Unit
redo env = do
  r <- Ref.read env.redoStack
  for_ (A.last r) \s -> do
    cur <- snapshot env
    Ref.modify_ (_ `A.snoc` cur) env.undoStack
    Ref.write (fromMaybe [] (A.init r)) env.redoStack
    restore env s
    changed env false

-- | 編集後: 並べ直し・描画・MML への書き戻し
changed :: Env -> Boolean -> Effect Unit
changed env noExport = do
  -- 楽譜にしていない曲では、置こうとした音符も残さない
  locked <- Ref.read env.locked
  when locked $ Ref.modify_ (_ { score = SM.emptyScore, sel = Set.empty }) env.st
  -- 音符は時刻順に並んでいる前提の処理が多いので、まず並べ直す
  Ref.modify_ (\st -> st { score = st.score { parts = map SM.sortNotes st.score.parts } }) env.st
  refreshPanels env
  updateSize env
  render env
  -- 続けて編集している間は待ち時間を延ばし、手が止まってから 1 回だけ書き戻す
  D.clearTimeout =<< Ref.read env.exportTimer
  Ref.write 0 env.exportTimer
  unless (noExport || locked) do
    t <- D.setTimeout exportDelayMs (flushExport env)
    Ref.write t env.exportTimer

-- | 楽譜を MML に書き出して、MML の入力欄に反映する (待っている書き出しがあれば取り消してすぐ行う)
flushExport :: Env -> Effect Unit
flushExport env = do
  D.clearTimeout =<< Ref.read env.exportTimer
  Ref.write 0 env.exportTimer
  locked <- Ref.read env.locked
  unless locked do
    st <- Ref.read env.st
    let text = SM.exportMML st.score ""
    Ref.write text env.lastExported
    env.api.setMML text

-- | 新しい音符の id を振る
newId :: Env -> Effect Int
newId env = Ref.modify (_ + 1) env.nextId

-- | 音符を置く。join: 同じ時刻の音に重ねて和音にする (長さは既にある和音に合わせる)
insertNote :: Env -> Number -> Int -> { join :: Boolean, noUndo :: Boolean, keepCursor :: Boolean } -> Effect Unit
insertNote env tick value opts = do
  st0 <- Ref.read env.st
  id <- newId env
  let
    p = curPart st0
    -- 和音に加えるときは、今ある音の長さにそろえる (和音の中で長さの違う音は 1 つの和音として書けないため)
    len = case A.find (\m -> m.tick == tick) p.notes of
      Just mate | not p.rhythm && opts.join -> mate.len
      _ -> curLen st0
    -- value は、リズムのパートではドラム番号、それ以外では音高
    n = (if p.rhythm then SM.mkNote tick len (-1) value else SM.mkNote tick len (clampI SM.noteMin SM.noteMax value) (-1)) { id = id }
  unless opts.noUndo $ pushUndo env
  let
    -- 重なる音を調整する。その結果、置いた音が残らないことがあるので、選ぶ音は調整の後で探す
    p2 = SM.resolveOverlaps (Set.singleton id) opts.join (p { notes = A.snoc p.notes n })
    placed = A.find (\m -> m.id == id) p2.notes
    sel = case placed of
      Just _ -> Set.singleton id
      Nothing -> -- 同じ音が既にあった
        case A.find (\m -> m.tick == tick && (if p.rhythm then m.drum == value else m.note == n.note)) p2.notes of
          Just same -> Set.singleton same.id
          Nothing -> Set.empty
    st1 = (modifyPart (const p2) st0) { sel = sel }
    st2 = if opts.keepCursor then st1 else st1 { cursor = tick + len }
  Ref.write (extendEnd st2) env.st
  preview env p2 (fromMaybe n placed)

-- | 音符を置いた・選んだときの試聴 (音符の音色・定位があればそれ、なければパートの設定)
preview :: Env -> Part -> SNote -> Effect Unit
preview env p n =
  if p.rhythm then env.api.previewDrum n.drum drumPreviewMs
  else env.api.previewNote (if n.patch >= 0 then n.patch else p.patch) n.note notePreviewMs (if n.pan >= 0 then n.pan else p.pan)

-- | 選択中の音符を消す。消したら true (元に戻せる)、選択がなければ何もせず false
deleteSelection :: Env -> Effect Boolean
deleteSelection env = do
  st <- Ref.read env.st
  if Set.isEmpty st.sel then pure false
  else do
    edit env \_ -> (modifyPart (\p -> p { notes = A.filter (\n -> not (Set.member n.id st.sel)) p.notes }) st) { sel = Set.empty }
    pure true

-- | 選択中の音符を半音 semi だけ移調する (範囲外には出さない。リズムパートでは何もしない)
transposeSel :: Env -> Int -> Effect Unit
transposeSel env semi = do
  st <- Ref.read env.st
  let p = curPart st
  unless (Set.isEmpty st.sel || p.rhythm) do
    let p2 = p { notes = map (\n -> if Set.member n.id st.sel then n { note = clampI SM.noteMin SM.noteMax (n.note + semi) } else n) p.notes }
    -- 試しに鳴らすのは、選んだ音のうち最初の 1 つだけ
    for_ (A.find (\n -> Set.member n.id st.sel) p2.notes) (preview env p2)
    edit env (modifyPart (const p2))

-- | 移調。scope: "sel" 選択した音 / "part" 現在のパート / "all" 曲全体 (調号も移す)。
-- | 音域 (SM.noteMin〜SM.noteMax) を超える音があるときは何も変えず、その旨のメッセージを返す。成功したら ""。
transposeScope :: Env -> String -> Int -> Effect String
transposeScope env scope semi = do
  st <- Ref.read env.st
  let
    inScope :: Int -> Part -> SNote -> Boolean
    inScope i p n = case scope of
      "sel" -> i == st.cur && Set.member n.id st.sel
      "part" -> i == st.cur
      _ -> not p.rhythm
    -- 先に移調した結果を作ってみて、音域を出る音の数 (hit) を数える。1 つでもあれば、何も変えずに返す
    parts = A.mapWithIndex (\i p -> if p.rhythm then p else p { notes = map (\n -> if inScope i p n then n { note = n.note + semi } else n) p.notes }) st.score.parts
    hit = A.length (A.filter (\n -> n.note < SM.noteMin || n.note > SM.noteMax) (A.concatMap (\p -> if p.rhythm then [] else p.notes) (A.mapWithIndex (\i p -> p { notes = A.filter (inScope i p) p.notes }) parts)))
    anyNote = A.any (\p -> not p.rhythm && not (A.null p.notes)) st.score.parts
    cur = A.index st.score.parts st.cur
    rhythmCur = maybe false _.rhythm cur
  if semi == 0 then pure Txt.score.transposeZero
  else if scope == "sel" && Set.isEmpty st.sel then pure Txt.score.transposeNoSelection
  else if scope /= "all" && rhythmCur then pure Txt.score.transposeDrum
  else if not anyNote then pure Txt.score.transposeNoNotes
  else if hit > 0 then pure (Txt.score.transposeOutOfRange { low: noteName SM.noteMin, high: noteName SM.noteMax, count: show hit })
  else do
    let
      k = curKeyOf st.score
      -- 調号 (♯ の数): 半音 1 つで 5 度 (♯ 7 つ分) 動く。-5〜6 に収める
      -- (一部だけの移調では、曲の調は変わらないので調号もそのまま)
      k2 = ((k + 7 * semi + 5) `mod` 12 + 12) `mod` 12 - 5
      score2 = if scope == "all" then st.score { parts = parts, key = Just k2 } else st.score { parts = parts }
    -- 音域と対象は上で確かめてあるので、ここまで来たら必ず何かが変わる
    edit env (_ { score = score2 })
    pure ""

-- | 選択中の音符を時間方向に dt0 ティックずらす (0 より前には出さない。重なった音は切り詰めるか消す)
shiftSel :: Env -> Number -> Effect Unit
shiftSel env dt0 = do
  st <- Ref.read env.st
  let
    sel = selected st
    minTick = fromMaybe 0.0 (minimum (map _.tick sel))
    -- 先頭より前に出るときは、一番前の音が 0 に来る所で止める (音どうしの間隔は変えない)
    dt = if minTick + dt0 < 0.0 then -minTick else dt0
  unless (A.null sel || dt == 0.0) do
    let st2 = modifyPart (\p -> SM.resolveOverlaps st.sel true (p { notes = map (\n -> if Set.member n.id st.sel then n { tick = n.tick + dt } else n) p.notes })) st
    edit env \_ -> st2 { cursor = max 0.0 (st.cursor + dt) }

-- | 選択中の音符の長さを、いま選んでいる入力の音長にそろえる。最後の音符の終わりにカーソルを移す
setLenOfSel :: Env -> Effect Unit
setLenOfSel env = do
  st <- Ref.read env.st
  unless (Set.isEmpty st.sel) do
    pushUndo env
    let
      len = curLen st
      st2 = modifyPart (\p -> SM.resolveOverlaps st.sel true (p { notes = map (\n -> if Set.member n.id st.sel then n { len = len } else n) p.notes })) st
      sel2 = selected st2
      -- 一番後ろの音 (続けて入力するときに、その次から始められるように)
      last = foldl (\a b -> case a of
        Nothing -> Just b
        Just x -> if b.tick > x.tick then Just b else a) Nothing sel2
    Ref.write (case last of
      Just l -> st2 { cursor = l.tick + l.len }
      Nothing -> st2) env.st
    changed env false

-- | 選択中の音符をクリップボードにコピーする (cut なら切り取り)。先頭の音符を 0 とした相対位置で持つ
copySel :: Env -> Boolean -> Effect Unit
copySel env cut = do
  st <- Ref.read env.st
  let list = A.sortWith _.tick (selected st)
  for_ (A.head list) \first -> do
    let
      -- 先頭の音を 0 とした位置で覚えるので、どこにでも貼れる
      t0 = first.tick
      span = fromMaybe 0.0 (maximum (map (\n -> n.tick + n.len) list)) - t0
    Ref.write (Just { rhythm: (curPart st).rhythm, notes: map (\n -> n { tick = n.tick - t0 }) list, span }) env.clip
    when cut $ void (deleteSelection env)

-- | クリップボードの音符をカーソル位置に貼り付ける。リズムとメロディが違うパートには貼れない。
-- | メロディのときは貼る範囲を先に空け (SM.clearRange)、重なった音を調整し、貼った音符を選択して、カーソルを貼った範囲の後ろに移す
paste :: Env -> Effect Unit
paste env = do
  st <- Ref.read env.st
  mc <- Ref.read env.clip
  let p = curPart st
  case mc of
    Just clip | clip.rhythm == p.rhythm -> do
      -- 貼るたびに新しい id を振る (同じものを何度貼っても、別の音符になる)
      added <- A.foldM (\acc n -> do
        id <- newId env
        pure (A.snoc acc (n { tick = n.tick + st.cursor, id = id }))) [] clip.notes
      let
        ids = Set.fromFoldable (map _.id added)
        -- メロディでは、貼る範囲を先に空ける。リズムは、元からある音に重ねる
        p1 = if p.rhythm then p else SM.clearRange st.cursor (st.cursor + clip.span) p
        p2 = SM.resolveOverlaps ids true (p1 { notes = p1.notes <> added })
        st2 = (modifyPart (const p2) st) { sel = ids, cursor = st.cursor + clip.span }
      -- カーソル (貼った範囲の後ろ) が曲の終わりを超えたら、楽譜を小節の区切りまで延ばす (extendEnd)
      edit env \_ -> extendEnd st2
    _ -> pure unit

-- | 入力の基本の音長 (付点・3 連符を除く) を変える
setBaseLen :: Env -> Number -> Effect Unit
setBaseLen env l = do
  Ref.modify_ (_ { baseLen = l }) env.st
  afterLenChange env

-- | 音長を変えたあとの処理。全音符に付点は付けられないので外す。ツールバーを更新し、選択中の音符があればその長さも変える
afterLenChange :: Env -> Effect Unit
afterLenChange env = do
  Ref.modify_ (\st -> if st.baseLen == whole && st.dotted then st { dotted = false } else st) env.st
  refreshToolbar env
  st <- Ref.read env.st
  if not (Set.isEmpty st.sel) then setLenOfSel env else render env

-- ================================================================== 画面の表示の更新

-- | 楽譜のまわりの表示 (パートの一覧、選んでいるパートの設定、下の状態の行とツールバー) を、今の楽譜に合わせる
refreshPanels :: Env -> Effect Unit
refreshPanels env = do
  refreshParts env
  refreshInspector env
  updateStatus env

-- | キャンバスのマウスカーソルの形を変える
setCursorStyle :: Env -> String -> Effect Unit
setCursorStyle env s = D.setStyle env.canvas "cursor" s

-- | 編集するパートを切り替える (選択は解除)。keepScroll が false なら、そのパートが見える位置までスクロールする
selectPart :: Env -> Int -> Boolean -> Effect Unit
selectPart env i keepScroll = do
  st <- Ref.read env.st
  unless (i == st.cur) do
    let cur = clampI 0 (A.length st.score.parts - 1) i
    Ref.write st { cur = cur, sel = Set.empty } env.st
    refreshPanels env
    render env
    unless keepScroll do
      v <- getView env
      let y = header + toN cur * staffH
      -- 行の上か下が見えていないときだけ動かす
      when (y < v.sTop + header || y + staffH > v.sTop + v.h) $ D.setScrollTop env.scroller (max 0.0 (y - header - 10.0))

-- | パート一覧に出す音色の表示 (リズムは「ドラム (リズム)」、それ以外は "@番号 名前")
partLabel :: Env -> Part -> Effect String
partLabel env p =
  if p.rhythm then pure Txt.score.drumPartKind
  else do
    n <- env.api.patchName p.patch
    pure ("@" <> show p.patch <> " " <> n)

-- | 左のパート一覧を、いまのパートに合わせて作り直す (行は使い回し、増減だけ足し引きする)
refreshParts :: Env -> Effect Unit
refreshParts env = do
  st <- Ref.read env.st
  box <- D.qs "#scParts"
  let parts = st.score.parts
  rows0 <- D.children box
  -- 多すぎる行を消す
  for_ (A.drop (A.length parts) rows0) D.removeEl
  forWithIndex_ parts \i p -> do
    rows <- D.children box
    -- 今ある行を使い、足りなければ作る。クリックの処理は、行に書いた番号 (data-i) を読むので、付け直さなくてよい
    row <- case A.index rows i of
      Just r -> pure r
      Nothing -> do
        r <- D.element "div" "prt"
        D.setHTML r "<span class=\"pchip\"></span><span class=\"picon\"></span><span class=\"pinst\"></span><span class=\"pcount\"></span>"
        D.on r "click" \_ -> do
          di <- D.getData r "i"
          selectPart env (fromMaybe 0 (Int.fromString di)) false
        D.appendChild box r
        pure r
    -- 行の中身を、今のパートに合わせる: 番号、選択中の印、名前の札と色、アイコン、音色名、音符の数
    D.setData row "i" (show i)
    D.setClass row "cur" (i == st.cur)
    cs <- D.children row
    for_ (A.index cs 0) \chip -> do
      D.setText chip p.name
      D.setStyle chip "background" (trackColor p.name)
    let ik = partIconKey p
    old <- D.getData row "icon"
    -- アイコンは、変わったときだけ描き直す
    when (old /= ik) do
      D.setData row "icon" ik
      for_ (A.index cs 1) \ic -> D.setHTML ic (Icons.svg ik 20)
    lbl <- partLabel env p
    for_ (A.index cs 2) \e -> D.setText e lbl
    for_ (A.index cs 3) \e -> D.setText e (show (A.length p.notes))
  let
    hasR = A.any _.rhythm parts
    mc = A.length (A.filter (not <<< _.rhythm) parts)
  cnt <- D.qs "#scPartCount"
  D.setText cnt (show mc <> "/" <> show Mml.maxTracks <> (if hasR then " + R" else ""))
  -- メロディは maxTracks 個、リズムは 1 個まで
  flip D.setDisabled (mc >= Mml.maxTracks) =<< D.qs "#scAddPart"
  flip D.setDisabled hasR =<< D.qs "#scAddDrum"

-- | 選択中の音符・パートの設定欄 (音量・音色・定位・ゲートなど) の表示を、いまの状態に合わせる
refreshInspector :: Env -> Effect Unit
refreshInspector env = do
  st <- Ref.read env.st
  for_ (A.index st.score.parts st.cur) \p -> do
    s <- D.qs "#scPatch"
    D.setDisabled s p.rhythm
    icon <- D.qs "#scPatchIcon"
    D.setHTML icon (Icons.svg (Icons.keyOfPatch (if p.rhythm then drumFirst else p.patch)) 24)
    -- 音色の名前は音色エディタで変えられるので、選択欄の表示も毎回合わせる
    if not p.rhythm then do
      opts <- D.options s
      for_ opts \o -> do
        v <- D.getValue o
        n <- env.api.patchName (fromMaybe 0 (Int.fromString v))
        D.setText o ("@" <> v <> " " <> n)
      D.setValue s (show p.patch)
    else D.setValue s ""
    let
      -- field 入力欄の値、text 横に出す数、dis 使えない状態。リズムのパートでは、音色ごとに決まるものを使えなくする
      field id val = flip D.setValue val =<< D.qs id
      text id val = flip D.setText val =<< D.qs id
      dis id b = flip D.setDisabled b =<< D.qs id
    field "#scVol" (show p.vol)
    text "#scVolV" (show p.vol)
    field "#scPan" (show p.pan)
    text "#scPanV" (show p.pan)
    dis "#scPan" p.rhythm
    field "#scMod" (show p.modDepth)
    text "#scModV" (show p.modDepth)
    dis "#scMod" p.rhythm
    field "#scQ" (show (truncI (N.round p.q)))
    text "#scQV" (fmtNum p.q)
    dis "#scQ" p.rhythm
    field "#scClef" p.clef
    dis "#scClef" p.rhythm
    -- 音部記号の釦。リズムパートには音部記号の選択がないので、どれも光らせず、押せなくする
    D.markChosen "#scClefBtns button" "clef" \v -> v == p.clef && not p.rhythm
    D.qsa "#scClefBtns button" >>= traverse_ \b -> D.setDisabled b p.rhythm
    -- パートの並べ替えと削除の釦 (端のパートや、最後の 1 つでは押せない)
    dis "#scPartUp" (st.cur == 0)
    dis "#scPartDown" (st.cur >= A.length st.score.parts - 1)
    dis "#scPartDel" (A.length st.score.parts <= 1)

-- | ツールバー (入力・選択のモード、音長、付点、3 連符、和音入力、元に戻す・やり直し) の押された状態を更新する
refreshToolbar :: Env -> Effect Unit
refreshToolbar env = do
  st <- Ref.read env.st
  let
    rhythm = maybe false _.rhythm (A.index st.score.parts st.cur)
    noSel = Set.isEmpty st.sel
    s = st.score
  -- 音長のボタンは、data-len (ティック) がいまの音長と同じものを光らせる
  -- (属性の値は文字なので、数に直してから比べる)。入力モードのボタンは data-mode がいまのモードのもの
  D.markChosen "#scLens button" "len" \l -> N.fromString l == Just st.baseLen
  D.markChosen "#scMode button" "mode" (_ == st.mode)
  let
    -- tog 釦を光らせる・戻す、dis 押せなくする・戻す
    tog id on = do
      el <- D.qs id
      D.setClass el "on" on
    dis id b = flip D.setDisabled b =<< D.qs id
  -- リズムのパートでは、和音と半音の上げ下げは意味がないので押せなくする。何も選んでいなければ、削除と半音も押せない
  tog "#scDot" st.dotted
  tog "#scChord" st.chordMode
  dis "#scChord" rhythm
  dis "#scDel" noSel
  dis "#scSemiUp" (noSel || rhythm)
  dis "#scSemiDown" (noSel || rhythm)
  flip D.setValue (show (curKeyOf s)) =<< D.qs "#scKey"
  tog "#scTri" st.triplet
  -- 「元に戻す」「やり直す」は、履歴があるときだけ
  u <- Ref.read env.undoStack
  r <- Ref.read env.redoStack
  dis "#scUndo" (A.null u)
  dis "#scRedo" (A.null r)
  let m = show s.meter.num <> "/" <> show s.meter.den
  -- 拍子
  ms <- D.qs "#scMeter"
  opts <- D.options ms
  vals <- for' opts D.getValue
  -- 選択欄にない拍子 (MML で書かれた 7/16 など) は、項目を足して表示する
  unless (A.elem m vals) $ D.addOption ms m m
  D.setValue ms m
  -- テンポと小節数は、入力している最中には書き換えない
  active <- D.activeElement
  tempo <- D.qs "#scTempo"
  unless (D.isSameEl active tempo) $ D.setValue tempo (fmtNum (maybe Mml.defaultBpm _.bpm (A.head s.tempos)))
  bars <- D.qs "#scBars"
  unless (D.isSameEl active bars) $ D.setValue bars (show (SM.barAt s (max 0.0 (songEnd s - 1.0)) + 1))
  setCursorStyle env (if st.mode == "input" then "crosshair" else "default")
  where
  for' xs f = A.foldM (\acc x -> A.snoc acc <$> f x) [] xs

-- | 操作のモード (入力 / 選択など) を切り替える。マウスの下の仮表示は消す
setMode :: Env -> String -> Effect Unit
setMode env m = do
  Ref.modify_ (_ { mode = m }) env.st
  Ref.write Nothing env.hover
  refreshToolbar env
  render env

-- | 和音入力の入・切を切り替える
toggleChord :: Env -> Effect Unit
toggleChord env = do
  Ref.modify_ (\st -> st { chordMode = not st.chordMode }) env.st
  Ref.write Nothing env.hover
  refreshToolbar env
  render env

-- | 音長 (ティック) → 日本語の音符の名前 (全・2分・付点4分・8分3連 …。表にないときは「Ntick」。名前は UiText.json)
lenJa :: Number -> String
lenJa t = case A.find (\(Tuple k _) -> k == t) table of
  Just (Tuple _ s) -> s
  Nothing -> fmtNum t <> "tick"
  where
  table =
    [ Tuple whole Txt.score.wholeNote, dotted 2, note 2, dotted 4, triplet 2, note 4, dotted 8
    , triplet 4, note 8, dotted 16, triplet 8, note 16, dotted 32, triplet 16
    , note 32, triplet 32, note 64
    ]
  -- n 分音符 (note)、その付点 (dotted)、3 連符 (triplet) の長さと名前
  note n = Tuple (whole / toN n) (Txt.score.noteLength { n: show n })
  dotted n = Tuple (whole / toN n * 1.5) (Txt.score.dottedLength { n: show n })
  triplet n = Tuple (whole / toN n * 2.0 / 3.0) (Txt.score.tripletLength { n: show n })

-- | ティック → "N小節 M拍" (拍に収まらない端数は + ティック数)
posText :: Score -> Number -> String
posText s tick =
  let
    beat = whole / toN (SM.localAt tick s).meter.den
    -- b 小節、bt 拍 (どちらも 0 始まり。表示は 1 から)、rest 拍に収まらない端数
    b = SM.barAt s tick
    inBar = tick - SM.barStart s b
    bt = N.floor (inBar / beat)
    rest = inBar - bt * beat
  in
    Txt.score.position { bar: show (b + 1), beat: show (truncI bt + 1) } <> (if rest /= 0.0 then "+" <> fmtNum rest else "")

-- | ステータス行を更新する。カーソル位置・入力の音長・和音入力か・選択中の音 (1 つなら音名と長さ、和音ならその音名、複数なら個数) を表示する
updateStatus :: Env -> Effect Unit
updateStatus env = do
  st <- Ref.read env.st
  let
    p = curPart st
    k = SM.keyAt st.score st.cursor
    sel = selected st
    -- 入力位置と音の長さ。選んでいる音があれば、その後ろに音名か数を足す
    base = Txt.score.status { position: posText st.score st.cursor, length: lenJa (curLen st) }
      <> (if st.chordMode && not p.rhythm then Txt.score.statusChordInput else "")
    selS = case sel of
      [ n ] -> Txt.score.statusNote { note: if p.rhythm then at "" n.drum Txt.names.drums else noteLabel k n.note, length: lenJa n.len }
      _ | A.length sel > 1 ->
        let
          t0 = maybe 0.0 _.tick (A.head sel)
          -- 全部が同じ時刻なら、和音として音名を並べる
          chord = not p.rhythm && A.all (\n -> n.tick == t0) sel
        in
          if chord then Txt.score.statusChord { notes: S.joinWith " " (map (noteLabel k) (A.sort (map _.note sel))) }
          else Txt.score.statusCount { count: show (A.length sel) }
      _ -> ""
  el <- D.qs "#scStatus"
  locked <- Ref.read env.locked
  D.setText el (if locked then Txt.score.tooDense else base <> selS)
  refreshToolbar env
