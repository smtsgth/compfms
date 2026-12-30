-- | 鍵盤・ドラムパッド・PC キーボードでの演奏
module App.Keyboard where

import Prelude

import App.Bank (preset)
import App.Env (Env, HeldKey(..), getPatch)
import App.PatchEditor (selectPatch)
import App.Player (ensureAudio)
import App.Visuals (setRollFps)
import Audio as Au
import Data.Array as A
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (toMaybe)
import Data.Number as N
import Data.String.CodeUnits as SCU
import Data.String as S
import Midi (drumToGM, gmToDrum)
import Data.Tuple (Tuple(..))
import Icons as Icons
import Effect (Effect, foreachE, forE)
import Effect.Ref as Ref
import Mml as Mml
import Presets (centerPan, drumFirst, drumKeys, keyLayout, maxNote)
import Synth.Types (keyVoiceStart, numVoices)
import Util (at, blackKeyShift, blackKeyWidth, clampI, isBlack, kbdColor, kbdHigh, kbdLow, noteName, numStr, storageKeys, toN)
import Web.Dom as D
import UiText as Txt

-- | ブラウザが Web MIDI に対応しているか (実体は Keyboard.js)
foreign import midiSupported :: Boolean
-- | MIDI の入力につなぐ。引数は、メッセージを受けたとき、入力の一覧が変わったとき、だめなとき
foreign import connectMidi :: (Int -> Int -> Int -> Effect Unit) -> (Array String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

-- | ベロシティの欄が読めないときの値 (index.html の初期値と同じ) と最大。音量はベロシティの比を velocityCurve 乗する
defaultVelocity :: Number
defaultVelocity = 100.0

-- | ベロシティの最大値。この値で鳴らすと音量の比が 1 になる
maxVelocity :: Number
maxVelocity = 127.0

-- | ベロシティの比に掛ける指数。1 より大きいので、弱く弾いた音は比よりも小さくなる
velocityCurve :: Number
velocityCurve = 1.5

-- | PC キー下段のオクターブの上限
maxKbdOctave :: Int
maxKbdOctave = 7

-- | 鍵盤・ドラムパッド・PC キーの演奏と、オクターブのボタンを用意する。
-- | 画面の鍵盤とパッド (マウス・タッチ)、PC キー (下段と上段の 2 列)、鍵に出すキー名の切り替えを結び付け、
-- | いまのオクターブ (最初は C3) を表示に反映する
setupKeyboard :: Env -> Effect Unit
setupKeyboard env = do
  buildKeyboard env
  buildDrumPads env
  setupPcKeys env
  setupMidi env
  setupKeyHintMode env
  setupRollControls
  setOctave env =<< Ref.read env.kbdOctave
  D.on' "#octDown" "click" (setOctave env <<< (_ - 1) =<< Ref.read env.kbdOctave)
  D.on' "#octUp" "click" (setOctave env <<< (_ + 1) =<< Ref.read env.kbdOctave)

-- ---------------------------------------------------------------- MIDI 鍵盤

-- | MIDI のドラムのチャンネル (10 番。0 から数えて 9)
drumChannel :: Int
drumChannel = 9

-- | サステインペダルのコントロール番号
sustainControl :: Int
sustainControl = 64

-- | ペダルの値がこれ以上なら、踏んでいるとみなす
sustainOn :: Int
sustainOn = 64

-- | MIDI の状態バイトの上位 4 ビット (下位 4 ビットはチャンネル)
status :: { noteOff :: Int, noteOn :: Int, control :: Int }
status = { noteOff: 8, noteOn: 9, control: 11 }

-- | 弾いている様子。pedal ペダルを踏んでいるか、sustained 鍵は離したがペダルで伸ばしている音、down 押さえている鍵
type MidiState =
  { pedal :: Ref.Ref Boolean
  , sustained :: Ref.Ref (Array Int)
  , down :: Ref.Ref (Array Int)
  }

-- | MIDI 鍵盤。釦で接続する (ブラウザが許可を尋ねる)。一度つないだら、次に開いたときもつなぐ
setupMidi :: Env -> Effect Unit
setupMidi env = do
  btn <- D.qs "#midiBtn"
  label <- D.qs "#midiStatus"
  if not midiSupported then do
    D.setDisabled btn true
    D.setText label Txt.midiKbd.unsupported
  else do
    pedal <- Ref.new false
    sustained <- Ref.new []
    down <- Ref.new []
    let
      connect = connectMidi (midiMessage env { pedal, sustained, down })
        ( \names -> do
            D.setText label (if A.null names then Txt.midiKbd.noDevice else S.joinWith "、" names)
            void $ D.lsSet storageKeys.midi "1"
        )
        (\error -> D.setText label (Txt.midiKbd.failed { error }))
    D.on' "#midiBtn" "click" connect
    saved <- D.lsGet storageKeys.midi
    when (toMaybe saved == Just "1") connect

-- | MIDI のメッセージ 1 つ (状態バイトとデータ 2 つ)。強さ 0 のノートオンは、ノートオフと同じ
midiMessage :: Env -> MidiState -> Int -> Int -> Int -> Effect Unit
midiMessage env midi byte d1 d2 = do
  let kind = byte / 16
  if kind == status.noteOn && d2 > 0 then midiDown env midi (byte `mod` 16) d1 d2
  else if kind == status.noteOn || kind == status.noteOff then midiUp env midi d1
  else when (kind == status.control && d1 == sustainControl) do
    let on = d2 >= sustainOn
    Ref.write on midi.pedal
    -- ペダルを離したら、伸ばしていた音をまとめて消す
    unless on do
      notes <- Ref.read midi.sustained
      Ref.write [] midi.sustained
      for_ notes (voiceOff env <<< KMidi)

-- | 鍵を押した。楽譜に入れるときは入れ (試聴は楽譜のほうで鳴らす)、そうでなければ鳴らす
midiDown :: Env -> MidiState -> Int -> Int -> Int -> Effect Unit
midiDown env midi channel note velocity = do
  others <- Ref.read midi.down
  Ref.modify_ (\xs -> A.snoc (A.delete note xs) note) midi.down
  input <- Ref.read env.midiInput
  taken <- input note (not (A.null others))
  unless taken do
    -- ペダルで伸びている同じ高さの音があれば、先に消してから鳴らし直す
    voiceOff env (KMidi note)
    let vel = Just (Int.toNumber velocity)
    if channel == drumChannel then for_ (drumOfNote note) \i -> do
      let id = drumFirst + i
      p <- fromMaybe (preset id) <$> getPatch env id
      voiceWith env (KMidi note) id p.note p.pan vel
    else when (note <= maxNote) do
      p <- Ref.read env.curPatch
      voiceWith env (KMidi note) p note centerPan vel

-- | 鍵を離した。ペダルを踏んでいる間は、消さずに覚えておく
midiUp :: Env -> MidiState -> Int -> Effect Unit
midiUp env midi note = do
  Ref.modify_ (A.delete note) midi.down
  held <- Ref.read midi.pedal
  if held then Ref.modify_ (\xs -> A.snoc (A.delete note xs) note) midi.sustained
  else voiceOff env (KMidi note)

-- | GM のドラムの番号 → アプリのドラム (Mml.drums の何番目か)。同じ番号の打楽器がなければ、近い打楽器で代える
drumOfNote :: Int -> Maybe Int
drumOfNote note = case A.findIndex (\c -> drumToGM c == note) letters of
  Just i -> Just i
  Nothing -> gmToDrum note >>= \c -> A.elemIndex c letters
  where
  letters = SCU.toCharArray Mml.drums

-- | ピアノロールの描き直しの回数 (fps) と高さ。選んだ値は localStorage に覚える
setupRollControls :: Effect Unit
setupRollControls = do
  fps <- D.qs "#rollFps"
  fpsText <- D.qs "#rollFpsV"
  height <- D.qs "#rollHeight"
  canvas <- D.qs "#kbdFall"
  let
    applyFps v = for_ (N.fromString v) \n -> do
      setRollFps n
      D.setText fpsText v
    applyHeight v = D.setStyle canvas "height" (v <> "px")
  -- 高さの初期値は CSS のまま (画面の幅で違う) なので、つまみをそれに合わせる
  h <- D.clientHeight canvas
  when (h > 0.0) $ D.setValue height (show (Int.round h))
  -- 覚えた値がなければ applyHeight は呼ばれず、高さは CSS のまま (画面の幅を変えると、高さも変わる)
  D.rememberedSlider fps storageKeys.rollFps applyFps
  D.rememberedSlider height storageKeys.rollHeight applyHeight

-- | 鍵盤・パッド用のボイス (keyVoiceStart 以降) から、次に使うものを選ぶ。
-- | 空いているボイスのうち一番長く使っていないものを選び、全部使用中なら一番古いものを奪う
allocVoice :: Env -> Effect Int
allocVoice env = do
  held <- Ref.read env.held
  lastUse <- Ref.read env.voiceLastUse
  let
    -- 使用中のボイス → 押さえている鍵
    busy = Map.fromFoldable (map (\(Tuple k v) -> Tuple v k) (Map.toUnfoldable held :: Array (Tuple HeldKey Int)))
    use v = fromMaybe 0 (Map.lookup v lastUse)
    -- ok の条件に合うボイスのうち、一番長く使っていないもの (前の音の余韻を切りにくい)。なければ -1
    pick ok = foldl (\best v -> if ok v && (best < 0 || use v < use best) then v else best) (-1) (A.range keyVoiceStart (numVoices - 1))
    free = pick (\v -> not (Map.member v busy))
  best <- if free >= 0 then pure free
    else do
      -- すべて押さえられている → 一番古いものを奪う
      let b = pick (const true)
      for_ (Map.lookup b busy) \k -> Ref.modify_ (Map.delete k) env.held
      pure b
  c <- Ref.modify (_ + 1) env.useCounter
  Ref.modify_ (Map.insert best c) env.voiceLastUse
  pure best

-- | key: 押さえているものの識別子。patch/note/pan を指定して鳴らす
voiceOn :: Env -> HeldKey -> Int -> Int -> Int -> Effect Unit
voiceOn env key patch note pan = voiceWith env key patch note pan Nothing

-- | voiceOn と同じ。velocity を指定すると (MIDI 鍵盤)、つまみの代わりにその強さで鳴らす
voiceWith :: Env -> HeldKey -> Int -> Int -> Int -> Maybe Number -> Effect Unit
voiceWith env key patch note pan velocity = do
  h <- Ref.read env.held
  unless (Map.member key h) do
    v <- allocVoice env
    Ref.modify_ (Map.insert key v) env.held
    join (Ref.read env.wake) -- 休んでいる画面の更新を、すぐに始める (鍵を光らせるため)
    ensureAudio env do
      h2 <- Ref.read env.held
      -- 初期化を待つ間に離されていなければ鳴らす
      when (Map.lookup key h2 == Just v) do
        -- 強さは鳴らす瞬間のつまみの値。音の強さとの関係は velocityCurve で曲線にする
        vel <- case velocity of
          Just v' -> pure v'
          Nothing -> D.getNumber defaultVelocity =<< D.qs "#velocity"
        Au.postEvents [ { t: 0.0, on: true, v, note, gain: N.pow (vel / maxVelocity) velocityCurve, pan, patch, modDepth: 0 } ]

-- | 押さえているキーを離して、そのボイスを消音する
voiceOff :: Env -> HeldKey -> Effect Unit
voiceOff env key = do
  h <- Ref.read env.held
  for_ (Map.lookup key h) \v -> do
    Ref.modify_ (Map.delete key) env.held
    Au.postEvents [ { t: 0.0, on: false, v, note: 0, gain: 0.0, pan: centerPan, patch: 0, modDepth: 0 } ]

-- | 鍵盤の音を鳴らす (現在選んでいる音色で、定位は中央)
kbdNoteOn :: Env -> Int -> Effect Unit
kbdNoteOn env note = when (note >= 0 && note <= maxNote) do
  p <- Ref.read env.curPatch
  voiceOn env (KNote note) p note centerPan

-- | 鍵盤の音を止める
kbdNoteOff :: Env -> Int -> Effect Unit
kbdNoteOff env note = voiceOff env (KNote note)

-- | 鍵盤の要素を作る。
-- | 位置と幅は % で指定し (白鍵の数で等分、黒鍵は白鍵の境目に重ねる)、画面の幅が変わっても崩れないようにする
buildKeyboard :: Env -> Effect Unit
buildKeyboard env = do
  kb <- D.qs "#keyboard"
  let pct x = numStr x <> "%"
  -- 鍵を並べる。位置と幅は鍵盤全体に対する割合 (%) で決め、オクターブの C にだけ音名を書く
  forE kbdLow (kbdHigh + 1) \n -> do
    k <- D.createElement "div"
    D.setData k "note" (show n)
    let g = keyGeom n
    D.setClassName k (if isBlack n then "key black" else "key white")
    D.setStyle k "left" (pct g.left)
    D.setStyle k "width" (pct g.width)
    when (not (isBlack n) && n `mod` 12 == 0) $ D.setHTML k ("<span>" <> noteName n <> "</span>")
    D.appendChild kb k
    Ref.modify_ (_ `A.snoc` Tuple n k) env.keyEls
  bindPointers env kb

-- | 鍵盤 kb をマウス・タッチで弾く。ポインタごとに追い、押したまま動かすとグリッサンドになる
-- | (指ごとに別の鍵を覚えるので、何本かの指で和音も弾ける)
bindPointers :: Env -> D.Element -> Effect Unit
bindPointers env kb = do
  -- 指 (ポインタの番号) ごとの、いま鳴らしている鍵。鍵の外にあるときは Nothing
  pointers <- Ref.new (Map.empty :: Map.Map Int (Maybe Int))
  let
    -- 画面の位置にある鍵のノート番号。ポインタをつかんでいる間は、イベントの対象が常に鍵盤になるので、位置から探す
    noteAt x y = do
      el <- toMaybe <$> D.elementFromPoint x y
      case el of
        Nothing -> pure Nothing
        Just e -> do
          inside <- D.contains kb e
          a <- D.closestAttr e ".key" "data-note"
          pure if inside && a /= "" then Int.fromString a else Nothing
  -- 押した: 鍵盤の外へ動いても続きが届くように、ポインタを鍵盤につなぎとめてから鳴らす
  D.on kb "pointerdown" \e -> do
    mn <- noteAt (D.evX e) (D.evY e)
    for_ mn \n -> do
      D.preventDefault e
      D.setPointerCapture kb (D.evPointerId e)
      Ref.modify_ (Map.insert (D.evPointerId e) (Just n)) pointers
      kbdNoteOn env n
  -- 動いた: 押しているポインタだけを見て、鍵が変わったときに前の音を止め、次の音を鳴らす
  D.on kb "pointermove" \e -> do
    ps <- Ref.read pointers
    for_ (Map.lookup (D.evPointerId e) ps) \old -> do
      n <- noteAt (D.evX e) (D.evY e)
      when (n /= old) do
        for_ old (kbdNoteOff env)
        Ref.modify_ (Map.insert (D.evPointerId e) n) pointers
        for_ n (kbdNoteOn env)
  let
    up e = do
      ps <- Ref.read pointers
      for_ (Map.lookup (D.evPointerId e) ps) \old -> do
        Ref.modify_ (Map.delete (D.evPointerId e)) pointers
        for_ old (kbdNoteOff env)
  -- 取り消し (画面のスクロールに変わったときなど) でも、音が鳴りっぱなしにならないように止める
  D.on kb "pointerup" up
  D.on kb "pointercancel" up

-- | ドラムパッドを作る (割り当ての PC キーとアイコン付き。右クリックでドラム音色の編集)
buildDrumPads :: Env -> Effect Unit
buildDrumPads env = do
  box <- D.qs "#drumPads"
  forE 0 (SCU.length drumKeys) \i -> do
    let k = SCU.slice i (i + 1) drumKeys
    b <- D.element "button" "pad"
    D.setHTML b ("<b class=\"mono\">" <> k <> "</b><i class=\"padico\">" <> Icons.svg (Icons.keyOfPatch (drumFirst + i)) 24 <> "</i><span>" <> at "" i Txt.names.drums <> "</span>")
    D.setTitle b (Txt.keyboard.drumPadTip { key: k })
    let id = drumFirst + i
    D.on b "pointerdown" \e -> when (D.evButton e == 0) do
      -- つかんでおくと、指がパッドの外へずれても、離したことが届く
      D.setPointerCapture b (D.evPointerId e)
      D.setClass b "lit" true
      p <- fromMaybe (preset id) <$> getPatch env id
      voiceOn env (KPad i) id p.note p.pan
    let
      up _ = do
        D.setClass b "lit" false
        voiceOff env (KPad i)
    D.on b "pointerup" up
    D.on b "pointercancel" up
    -- 右クリック (長押し) で、その音色を音色エディタで開く
    D.on b "contextmenu" \e -> do
      D.preventDefault e
      selectPatch env id
      D.scrollIntoView =<< D.qs ".editor"
    D.appendChild box b

-- | PC キーの下段 (Z〜/ と、黒鍵になる 1 つ上の列) → 下段の最低音 (いまのオクターブの C) からの半音数。低い音から順に並べる
lowerRow :: Array (Tuple String Int)
lowerRow = semitonesFrom 0 keyLayout.lower

-- | 上段のキー (Q〜P と数字キー) → 下段の最低音からの半音数 (1 オクターブ上の鍵盤)
upperRow :: Array (Tuple String Int)
upperRow = semitonesFrom 12 keyLayout.upper

-- | キー (KeyboardEvent.code) の並びに、半音数を first から順に付ける
semitonesFrom :: Int -> Array String -> Array (Tuple String Int)
semitonesFrom first codes = A.mapWithIndex (\i code -> Tuple code (first + i)) codes

-- | PC キーボードの割り当て (物理キー位置で判定するので配列に依存しない)
keymap :: Map.Map String Int
keymap = Map.fromFoldable (lowerRow <> upperRow)

-- | PC キーボードで演奏できるようにする。下段 (Z〜/) と上段 (Q〜P、1 オクターブ上) が鍵盤、← → でオクターブ移動、ドラムは英字キー。
-- | 文字入力中や Ctrl / Alt を押しているときは反応しない
setupPcKeys :: Env -> Effect Unit
setupPcKeys env = do
  D.onWindow "keydown" \e -> unless (D.isTyping e || D.evCtrl e || D.evAlt e) do
    let code = D.evCode e
    -- 左右の矢印はオクターブの切り替え。つまみ (range) を動かしているときは、そちらを優先する
    if code == "ArrowLeft" || code == "ArrowRight" then
      unless (D.targetIsRange e) do
        o <- Ref.read env.kbdOctave
        setOctave env (o + (if code == "ArrowRight" then 1 else -1))
        D.preventDefault e
    else for_ (Map.lookup code keymap) \semi -> do
      D.preventDefault e
      ph <- Ref.read env.pcHeld
      -- 押したままの自動の繰り返しでは鳴らし直さない
      unless (D.evRepeat e || Map.member code ph) do
        o <- Ref.read env.kbdOctave
        let note = Mml.noteOfC o + semi
        -- 離したときに同じ音を止められるように、鳴らした音を覚える (押している間にオクターブが変わることがある)
        Ref.modify_ (Map.insert code note) env.pcHeld
        kbdNoteOn env note
  D.onWindow "keyup" \e -> do
    ph <- Ref.read env.pcHeld
    for_ (Map.lookup (D.evCode e) ph) \note -> do
      let ph2 = Map.delete (D.evCode e) ph
      Ref.write ph2 env.pcHeld
      -- 別のキーがまだ同じ音を押していれば、鳴らしたままにする
      unless (A.elem note (A.fromFoldable (Map.values ph2))) $ kbdNoteOff env note
  -- 別の窓に移るとキーを離したことが届かないので、全部離したことにする
  D.onWindow "blur" \_ -> do
    ph <- Ref.read env.pcHeld
    for_ (Map.values ph) (kbdNoteOff env)
    Ref.write Map.empty env.pcHeld

-- | PC キー下段のオクターブを変える (0〜maxKbdOctave)。表示と、鍵盤上のキー表示も更新する
setOctave :: Env -> Int -> Effect Unit
setOctave env o = do
  let c = clampI 0 maxKbdOctave o
  Ref.write c env.kbdOctave
  el <- D.qs "#octave"
  D.setText el ("C" <> show c)
  updateKeyHints c

-- | 鍵盤の点灯を更新する (毎フレーム)。
-- | 曲のパートが鳴らしている音はパートの色、PC・マウスで押さえている音はオレンジで光らせる。
-- | 前のフレームと変わった鍵だけ DOM を書き換える
updateKeyboardUI :: Env -> Effect Unit
updateKeyboardUI env = do
  tv <- Ref.read env.tracks
  -- いま光らせる鍵とその色: 再生中の音 (パートの色) に、手で押している鍵を重ねる
  nowRef <- Ref.new (Map.empty :: Map.Map Int String)
  foreachE tv \t -> do
    st <- Ref.read t.st
    for_ (Map.values st.notes) \n -> Ref.modify_ (Map.insert n t.color) nowRef
  held <- Ref.read env.held
  for_ (Map.keys held) case _ of
    KNote n -> Ref.modify_ (Map.insert n kbdColor) nowRef
    KMidi n -> Ref.modify_ (Map.insert n kbdColor) nowRef
    _ -> pure unit
  now <- Ref.read nowRef
  -- 前の回と比べて、変わった鍵だけ画面を書き換える (毎フレーム呼ばれるため)
  last <- Ref.read env.lastKeyState
  els <- Ref.read env.keyEls
  foreachE els \(Tuple n el) -> do
    let c = Map.lookup n now
    unless (Map.lookup n last == c) case c of
      Just col -> do
        D.setClass el "lit" true
        D.setStyle el "--lit" col
      Nothing -> D.setClass el "lit" false
  Ref.write now env.lastKeyState

-- | キーのコード ("Comma" など) → 鍵盤に表示する短い文字
codeLabel :: String -> String
codeLabel c = case c of
  "Comma" -> ","
  "Period" -> "."
  "Semicolon" -> ";"
  "Slash" -> "/"
  _ -> if SCU.take 3 c == "Key" then SCU.drop 3 c else SCU.drop 5 c

-- | 音 n の鍵の位置 (左端と幅、% 単位)
keyGeom :: Int -> { left :: Number, width :: Number }
keyGeom n =
  let
    whites = A.filter (not <<< isBlack) (A.range kbdLow kbdHigh)
    ww = 100.0 / toN (A.length whites)
    wi = toN (A.length (A.filter (\w -> w < n) whites))
  in
    if isBlack n then { left: wi * ww - ww * blackKeyShift, width: ww * blackKeyWidth } else { left: wi * ww, width: ww }

-- | 鍵盤の上に、割り当てキーの絵 (上段・下段) を重ねて表示する。
-- | oct は下段のオクターブ。表示の入切は hintOn が localStorage から読む
updateKeyHints :: Int -> Effect Unit
updateKeyHints oct = do
  box <- D.qs "#kbdHintsTop"
  upOn <- hintOn "upper"
  loOn <- hintOn "lower"
  -- 切り替えボタンの見た目を合わせてから、キー名を鍵盤の上に並べ直す
  D.markChosen "#kbdHintBtns button" "row" \row -> if row == "upper" then upOn else loOn
  D.setHTML box ""
  let
    put raised row = for_ row \(Tuple code semi) -> do
      let n = Mml.noteOfC oct + semi
      when (n >= kbdLow && n <= kbdHigh) do
        let
          g = keyGeom n
          -- 鍵盤に重ねる: 白鍵は下 (音名の上)、黒鍵は黒鍵の下端。上段のキーは 1 つ上にずらして重ならないようにする
          up = if raised then 24 else 0
          bottom = if isBlack n then "calc(40% + " <> show (4 + up) <> "px)" else show (26 + up) <> "px"
        h <- D.textElement "kbd" (if raised then "kc kh up" else "kc kh") (codeLabel code)
        D.setStyle h "left" (numStr (g.left + g.width / 2.0) <> "%")
        D.setStyle h "bottom" bottom
        D.appendChild box h
  when loOn $ put false lowerRow
  when upOn $ put true upperRow

-- | キー表示の入切の設定を読む。保存されていなければ下段だけ表示する
hintOn :: String -> Effect Boolean
hintOn row = do
  v <- toMaybe <$> D.lsGet (storageKeys.keyHint row)
  pure case v of
    Just "1" -> true
    Just "0" -> false
    _ -> row == "lower"

-- | キー表示の入切 (上段 Q〜P と下段 Z〜/ を別々に)。選択は localStorage に覚える
setupKeyHintMode :: Env -> Effect Unit
setupKeyHintMode env = do
  -- どれか 1 つを選ぶ組ではなく、上段 (upper) と下段 (lower) を別々に入切する。押すたびに、覚えてある状態を反対にする
  D.onChoose "#kbdHintBtns button" "row" \row -> do
    cur <- hintOn row
    void (D.lsSet (storageKeys.keyHint row) (if cur then "0" else "1"))
    updateKeyHints =<< Ref.read env.kbdOctave
  updateKeyHints =<< Ref.read env.kbdOctave
