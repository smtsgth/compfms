-- | 画面の絵: オシロスコープと、鍵盤の上を落ちてくるピアノロール (どちらも毎フレーム呼ばれる)
-- |
-- | ピアノロールは Canvas 2D を直接使うので Visuals.js にある (setRollNotes で曲の音符を渡し、drawRoll で描く)。
-- | オシロスコープは毎フレームの負荷を小さくするため、
-- | - canvas の大きさは ResizeObserver で変わったときだけ測る (毎フレーム測るとレイアウト計算が起きる)
-- | - 波形は Float32Array のまま読み、描く x の数だけ取り出す
-- | - 無音が続いている間は描き直さない
module App.Visuals (Scope, newScope, drawScope, setRollNotes, setRollFps, drawRoll, spectrum) where

import Prelude

import Audio as Au
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (Float32Array)
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Number as N
import Effect (Effect)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import Mml as Mml
import Partial.Unsafe (unsafePartial)
import Synth.Types (loop)
import Unsafe.Coerce (unsafeCoerce)
import Util (blackKeyShift, blackKeyWidth, cssVar, isBlack, toN, truncI)
import Web.Dom as D

-- | オシロスコープの表示の状態。cv・g は描く canvas と描画コンテキスト
type Scope =
  { cv :: D.Element
  , g :: D.Ctx
  -- canvas の CSS 上の大きさ (ResizeObserver で更新)
  , css :: Ref { w :: Number, h :: Number }
  -- 前に描いたときの画素の大きさ
  , drawn :: Ref { w :: Int, h :: Int }
  -- 前に描いたのが無音 (平らな線) か
  , flat :: Ref Boolean
  -- 画面に見えているか (スクロールで外れている間は描かない)
  , visible :: Ref Boolean
  }

-- | 無音とみなす振幅
silence :: Number
silence = 1.0e-4

-- | 波形の高さ (振幅 1 のときの、canvas の半分に対する比)
scopeGain :: Number
scopeGain = 0.9

-- | オシロスコープを用意する。キャンバスの大きさが変わったら記憶を更新する (ここで測る方が毎フレーム測るより軽い)
newScope :: Effect Scope
newScope = do
  cv <- D.qs "#scope"
  g <- D.getContext cv
  w <- D.clientWidth cv
  h <- D.clientHeight cv
  css <- Ref.new { w, h }
  drawn <- Ref.new { w: 0, h: 0 }
  flat <- Ref.new false
  visible <- Ref.new true
  -- 見えているかと大きさは、ブラウザから知らされたときにだけ書き換える
  D.observeVisible cv \v -> Ref.write v visible
  D.observeResize cv do
    w' <- D.clientWidth cv
    h' <- D.clientHeight cv
    Ref.write { w: w', h: h' } css
  pure { cv, g, css, drawn, flat, visible }

-- | 配列の i 番目を読む (範囲外の確認なし。呼ぶ側が保証する)
sampleAt :: Float32Array -> Int -> Number
sampleAt b i = unsafeCoerce (unsafePerformEffect (unsafePartial (TA.unsafeAt b i)))

-- | 最大の振幅
peakOf :: Float32Array -> Effect Number
peakOf b = do
  m <- Ref.new 0.0
  loop 0 (TA.length b) \i -> do
    let a = N.abs (sampleAt b i)
    Ref.modify_ (max a) m
  Ref.read m

-- | 波形を 1 フレーム描く。音が無いとき (silence 未満) は線だけにして、無駄に描き直さない。
-- | 結果は、波形が動いているか (見えていないときは、描かずに false)
drawScope :: Scope -> Effect Boolean
drawScope sc = Ref.read sc.visible >>= case _ of
  false -> pure false
  true -> drawVisibleScope sc

-- | 見えているときの drawScope。
-- | 描き直すのは、音があるか、音が止まった直後 (平らな線を 1 回だけ描く) か、canvas の大きさが変わったときだけ
drawVisibleScope :: Scope -> Effect Boolean
drawVisibleScope sc = do
  dpr <- D.devicePixelRatio
  css <- Ref.read sc.css
  old <- Ref.read sc.drawn
  mb <- Au.scopeData
  peak <- case mb of
    Just b -> peakOf b
    Nothing -> pure 0.0
  -- 前のフレームも無音だったか (無音が続くあいだは、同じ線なので描き直さない)
  wasFlat <- Ref.read sc.flat
  let
    -- wi・hi 実際の画素の大きさ (0 にはしない)、resized 前に描いたときから大きさが変わったか
    wi = max 1 (truncI (N.round (css.w * dpr)))
    hi = max 1 (truncI (N.round (css.h * dpr)))
    resized = wi /= old.w || hi /= old.h
    isFlat = peak < silence
  unless (isFlat && wasFlat && not resized) do
    Ref.write { w: wi, h: hi } sc.drawn
    Ref.write isFlat sc.flat
    D.setCanvasSize sc.cv wi hi
    let
      g = sc.g
      w = toN wi
      h = toN hi
    D.clearRect g 0.0 0.0 w h
    -- 中央の線
    D.setStroke g (cssVar "--scope-mid")
    D.setLineWidth g 1.0
    D.beginPath g
    D.moveTo g 0.0 (h / 2.0)
    D.lineTo g w (h / 2.0)
    D.stroke g
    -- 音声がまだ始まっていなければ (mb が Nothing)、中央の線だけにする
    for_ mb (drawWave g w h (1.5 * dpr))
  pure (not isFlat)

-- | 波形の線を描く (w・h はキャンバスの大きさ、lineW は線の太さ。どれも画素)。
-- | 左端が上向きにゼロを横切る所になるようにずらすと、波形が止まって見える
drawWave :: D.Ctx -> Number -> Number -> Number -> Float32Array -> Effect Unit
drawWave g w h lineW buf = do
  let
    n = TA.length buf
    at i = sampleAt buf i
    span = n / 2 -- 画面に出すサンプルの数。残りの半分は、始まりを探すのに使う
    -- 見つからなければ (低い音や無音)、先頭から描く
    findStart i
      | i >= n - span = 0
      | at (i - 1) < 0.0 && at i >= 0.0 = i
      | otherwise = findStart (i + 1)
  -- Ref に入れて一度だけ計算させる (let のままだと x ごとに計算し直される)
  start <- Ref.read =<< Ref.new (findStart 1)
  D.setStroke g (cssVar "--scope-wave")
  D.setLineWidth g lineW
  D.beginPath g
  -- 画素ごとに 1 点。span 個のサンプルを、幅いっぱいに引き伸ばす
  loop 0 (truncI w) \x -> do
    let
      v = at (start + Int.floor ((toN x / w) * toN span))
      -- 振幅 0 が中央、正の値が上 (canvas の y は下向きなので引く)
      y = h / 2.0 - v * (h / 2.0) * scopeGain
    if x == 0 then D.moveTo g (toN x) y else D.lineTo g (toN x) y
  D.stroke g

-- | ピアノロールに描く曲の音符を渡す (イベントの列と、トラック名 → 色)
foreign import setRollNotes :: Array Mml.Event -> (String -> String) -> Effect Unit

-- | 鍵の形 (画面の鍵盤と同じ) と、地の色・オクターブの区切りの色
type RollStyle =
  { isBlack :: Int -> Boolean, blackShift :: Number, blackWidth :: Number, bg :: String, octaveLine :: String }

-- | ピアノロールを描き直す回数 (1 秒あたり)
foreign import setRollFps :: Number -> Effect Unit

-- | ピアノロールを描く本体 (実体は Visuals.js)。引数は、見た目の設定 (RollStyle) と、下の drawRoll と同じもの
foreign import drawRollImpl :: RollStyle -> Int -> Int -> Number -> Number -> Boolean -> Number -> Effect Unit

-- | ピアノロールを描く。引数は鍵盤の範囲 (低い音・高い音)、再生位置 (秒)、標準の高さで表示する秒数、ループ再生か、曲の長さ (秒)
drawRoll :: Int -> Int -> Number -> Number -> Boolean -> Number -> Effect Unit
drawRoll = drawRollImpl
  { isBlack, blackShift: blackKeyShift, blackWidth: blackKeyWidth, bg: cssVar "--roll-bg", octaveLine: cssVar "--roll-octave" }

-- | スペクトラムアナライザー (canvas、波形を読む部品を返す操作)。返す操作に True を渡すと描き始め、False で止める
foreign import spectrum :: forall node. D.Element -> Effect node -> Effect (Boolean -> Effect Unit)
