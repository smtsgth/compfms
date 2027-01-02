-- | オーディオグラフと音源への接続。音源は、FM 音源のワークレット (Synth.Worklet) か、読み込んだ SoundFont (SoundFont.purs)
-- | ワークレットは別に束ねた JS をビルド時に文字列として埋め込み (Audio.js)、その文字列から作った URL で読み込む (loadWorklet)。
-- | 別のファイルを取りに行かないので、index.html をファイルとして直接開いた (file://) 場合でも動く。
-- | 前半は Web Audio API への薄い接続 (FFI。実体は Audio.js)、後半はそれを使うアプリ側の処理。
module Audio
  ( EngineEvent
  , ensure
  , currentTime
  , sampleRate
  , audioState
  , hasNode
  , setMasterGain
  , scopeData
  , analyserNode
  , Node
  , setEqGain
  , setOutputBoost
  , postEvents
  , postPatch
  , postPatches
  , postStop
  , postPanic
  , setSoundFont
  , prepareSong
  , renderWav
  ) where

import Prelude

import Data.Array as A
import Data.ArrayBuffer.ArrayBuffer as AB
import Data.ArrayBuffer.Typed as TA
import Data.ArrayBuffer.Types (Float32Array, Int16Array, Int8Array)
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Int.Bits (and, shr)
import Data.Nullable (Nullable, toNullable)
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Number (ceil, round)
import Data.String.CodeUnits (toCharArray)
import Data.Traversable (for_, traverse)
import Data.TraversableWithIndex (forWithIndex)
import Data.Tuple.Nested (type (/\), (/\))
import Effect (Effect)
import Effect.Aff (Aff, catchError, makeAff, nonCanceler, runAff_, throwError)
import Effect.Aff.Compat (EffectFnAff, fromEffectFnAff)
import Effect.Class (liftEffect)
import Effect.Exception (message)
import Effect.Ref (Ref)
import Effect.Ref as Ref
import Effect.Unsafe (unsafePerformEffect)
import SoundFont as SF
import Partial.Unsafe (unsafePartial)
import Presets (Patch)
import Synth.Types (Msg(..), loop, processorName, toIdx)
import Synth.Types as T
import Unsafe.Coerce (unsafeCoerce)
import Web.Dom (Blob)
import Web.Dom as D
import UiText as Txt

-- ================================================================== Web Audio API の接続 (実体は Audio.js)

-- | AudioContext か OfflineAudioContext
foreign import data Context :: Type
-- | 音声グラフの部品 (AudioNode)
foreign import data Node :: Type
-- | 部品のつまみ (AudioParam)。時刻を指定して値を変えられる
foreign import data Param :: Type
-- | 描き終わった音声のデータ (チャンネルごとの Float32Array)
foreign import data AudioBuffer :: Type

-- | 画面の再生に使う AudioContext を作る
foreign import newAudioContext :: Effect Context
-- | チャンネル数・長さ (サンプル)・サンプルレート
foreign import newOfflineContext :: Int -> Int -> Number -> Effect Context
-- | 状態 ("running"、"suspended"、"closed" など)
foreign import ctxState :: Context -> Effect String
-- | 止まっている音声を動かす (ブラウザは、利用者が操作するまで音声を止めておく)
foreign import resume :: Context -> Effect Unit
-- | 状態が変わるたびに呼ぶ関数を付ける
foreign import onStateChange :: Context -> Effect Unit -> Effect Unit
-- | 音声の時刻 (秒)。画面の時計ではなく、この時刻で発音の予定を決める
foreign import ctxTime :: Context -> Effect Number
-- | サンプルレート (Hz)
foreign import ctxSampleRate :: Context -> Number
-- | 音声の出口 (スピーカー、または書き出し先のバッファ)
foreign import destination :: Context -> Node
-- | 1 つ目の部品の出力を、2 つ目の部品につなぐ
foreign import connect :: Node -> Node -> Effect Unit
-- | AudioWorklet のモジュールを URL から読み込む (下の addModule から使う)
foreign import addModuleImpl :: Context -> String -> EffectFnAff Unit
-- | 入力なし・出力 1 つ (チャンネル数を指定) の AudioWorkletNode
foreign import newWorkletNode :: forall opts. Context -> String -> Int -> (String -> String) -> opts -> Effect Node
-- | ワークレットにメッセージを送る
foreign import postMessage :: forall msg. Node -> msg -> Effect Unit
-- | 音量を変える部品 (GainNode) を作る
foreign import newGain :: Context -> Effect Node
-- | 音量のつまみ
foreign import gainParam :: Node -> Param
-- | 大きすぎる音を抑える部品 (DynamicsCompressorNode) を作る
foreign import newCompressor :: Context -> Effect Node
-- | 打楽器の通り道を作る。master にぶら下げ、comp とは別のコンプレッサーを通して、合わせた出口を返す
foreign import addDrumBus :: Context -> Node -> Node -> Node -> Number -> Effect Node
-- | 打楽器の通り道の音量も変える
foreign import setDrumGain :: Node -> Number -> Number -> Number -> Effect Unit
-- | DynamicsCompressorNode の threshold・knee・ratio・attack・release
foreign import compressorParam :: Node -> String -> Param
-- | つまみの値をすぐに変える
foreign import setValue :: Param -> Number -> Effect Unit
-- | 値・開始時刻・時定数
foreign import setTargetAtTime :: Param -> Number -> Number -> Number -> Effect Unit
-- | 波形を読み出す部品 (AnalyserNode) を作る。整数は 1 回に読むサンプル数
foreign import newAnalyser :: Context -> Int -> Effect Node
-- | いまの波形を配列に書き込む (オシロスコープ用)
foreign import getFloatTimeDomainData :: Node -> Float32Array -> Effect Unit
-- | OfflineAudioContext で描き始め、できたら AudioBuffer を返す (下の startRendering から使う)
foreign import startRenderingImpl :: Context -> EffectFnAff AudioBuffer
-- | チャンネル数
foreign import numberOfChannels :: AudioBuffer -> Int
-- | 1 チャンネルのサンプル数
foreign import bufferLength :: AudioBuffer -> Int
-- | サンプルレート (Hz)
foreign import bufferSampleRate :: AudioBuffer -> Number
-- | 指定したチャンネル (0 始まり) の波形
foreign import getChannelData :: AudioBuffer -> Int -> Effect Float32Array

-- | AudioWorklet のモジュールを読み込む
addModule :: Context -> String -> Aff Unit
addModule ctx url = fromEffectFnAff (addModuleImpl ctx url)

-- | OfflineAudioContext で描く
startRendering :: Context -> Aff AudioBuffer
startRendering = fromEffectFnAff <<< startRenderingImpl

-- | 音源ワークレットのソース (Synth.Worklet を別に束ねた JS)。ビルド時に文字列として埋め込まれる
foreign import workletSource :: String

-- ================================================================== 設定値

-- | 出力のチャンネル数 (ステレオ)。画面の再生と WAV 書き出しの両方で使う
outputChannels :: Int
outputChannels = 2

-- | 音声がまだ始まっていないときに返すサンプルレート
defaultSampleRate :: Number
defaultSampleRate = 44100.0

-- | オシロスコープ用に波形を読み出すサンプル数
scopeSize :: Int
scopeSize = 2048

-- | 出力にかけるコンプレッサー (DynamicsCompressorNode) の設定。重ねて鳴らしても音が割れないようにする
compressorSettings :: Array (String /\ Number)
compressorSettings =
  [ "threshold" /\ (-10.0) -- これより大きい音を抑える (dB)
  , "knee" /\ 8.0 -- 効き始めをなだらかにする幅 (dB)
  , "ratio" /\ 4.0 -- 抑える割合
  , "attack" /\ 0.003 -- 効き始めるまで (秒)
  , "release" /\ 0.15 -- 戻るまで (秒)
  ]

-- | マスター音量を変えるときの時定数 (秒)。急に変えるとプチッと鳴るので、少しかけて滑らかに変える
volumeSmoothing :: Number
volumeSmoothing = 0.02

-- | WAV の末尾に足す、余韻を入れるための時間 (秒)
wavTailSeconds :: Number
wavTailSeconds = 2.0

-- | WAV (PCM) の形式。ヘッダーの大きさと、1 サンプルのビット数
wavHeaderBytes :: Int
wavHeaderBytes = 44

-- | 1 サンプルのビット数
bitsPerSample :: Int
bitsPerSample = 16

-- | 1 サンプルのバイト数
bytesPerSample :: Int
bytesPerSample = bitsPerSample / 8

-- | -1〜1 のサンプルを 16bit の整数にするときの倍率 (負の側は 1 大きい)
pcmPositiveScale :: Number
pcmPositiveScale = 32767.0

-- | 負の側の倍率。16bit の整数は -32768〜32767 なので、正の側より 1 大きい
pcmNegativeScale :: Number
pcmNegativeScale = 32768.0

-- ================================================================== 音声グラフと音源の操作

-- | ワークレットへ送るイベント。t はサンプルフレーム (0 は即時)。WAV 書き出しでは秒
type EngineEvent = T.EngineEvent

-- | 準備の状態: 待っている処理がある / できた / 失敗した
data Status = Waiting (Array (Effect Unit)) | Ready | Failed

-- | 画面の再生に使う音声一式。
-- | ctx AudioContext、status 準備の状態、node 音源ワークレット、master マスター音量、analyser オシロスコープ用の部品。
-- | node・master・analyser は、準備ができるまで Nothing
type Live =
  { ctx :: Context, status :: Status, node :: Maybe Node, master :: Maybe Node, analyser :: Maybe Node }

-- | 始めた音声 (まだなら Nothing)
live :: Ref (Maybe Live)
live = unsafePerformEffect (Ref.new Nothing)

-- | 音源ワークレットのコードの URL。読み込めたものを覚えておき、次 (WAV 書き出しなど) からはそれを使う
workletUrl :: Ref (Maybe String)
workletUrl = unsafePerformEffect (Ref.new Nothing)

-- | FM 音源のかわりに使う SoundFont と、画面の再生用の演奏状態 (Nothing なら FM 音源)。演奏状態は最初に鳴らすときに作る
soundFont :: Ref (Maybe { font :: SF.Font, player :: Maybe SF.Player })
soundFont = unsafePerformEffect (Ref.new Nothing)

-- | オシロスコープ用に波形を読み出すバッファ (毎フレーム使い回して割り当てを避ける)
scopeBuf :: Float32Array
scopeBuf = unsafePerformEffect (TA.empty scopeSize)

-- | 音源ワークレットのコードを読み込む。まず Blob URL を使い、だめなら data: URL (コードをそのまま書き込んだ URL) で読み直す。
-- | Chromium 系のブラウザ (Chrome・Edge など) は、ファイルとして直接開いたページ (file://) では、Blob URL のワークレットを読み込めない
-- | (data: URL なら読み込める)。公開サイトなど、ほかの場合は Blob URL で読み込める。
-- | 両方だめなら最初のエラーを出す。data: URL の方のエラー文には、URL、つまりコード全体が入ることがあり、画面に出せないため
loadWorklet :: Context -> Aff Unit
loadWorklet ctx = liftEffect (Ref.read workletUrl) >>= case _ of
  Just url -> addModule ctx url
  Nothing -> do
    blobUrl <- liftEffect (D.textBlobUrl workletSource mime)
    load blobUrl `catchError` \e -> load (D.textDataUrl workletSource mime) `catchError` \_ -> throwError e
  where
  mime = "text/javascript"
  load url = do
    addModule ctx url
    liftEffect (Ref.write (Just url) workletUrl)

-- | ワークレット → マスター音量 → コンプレッサー
buildGraph :: forall opts. Context -> opts -> Number -> Aff { node :: Node, master :: Node, out :: Node }
buildGraph ctx opts gain = do
  loadWorklet ctx
  liftEffect do
    node <- newWorkletNode ctx processorName outputChannels (\engine -> Txt.player.audioEngine { engine }) opts
    master <- newGain ctx
    setValue (gainParam master) gain
    comp <- newCompressor ctx
    for_ compressorSettings \(name /\ value) -> setValue (compressorParam comp name) value
    connect node master
    connect master comp
    -- SoundFont の打楽器は別のコンプレッサーを通す。同じものを通すと、打楽器の大きな音のたびに、ほかの楽器まで小さくなる
    drumComp <- newCompressor ctx
    for_ compressorSettings \(name /\ value) -> setValue (compressorParam drumComp name) value
    out <- addDrumBus ctx master comp drumComp gain
    pure { node, master, out }

-- | 音声を始める (済んでいれば再開)。準備ができたら onReady
ensure :: Effect (Array Patch) -> Effect Number -> Effect Unit -> (String -> Effect Unit) -> Effect Unit -> Effect Unit
ensure getPatches getGain onState onError onReady = Ref.read live >>= case _ of
  Just l -> do
    -- もう作ってあれば使い回す。ブラウザが止めている (suspended) ことがあるので、そのときは動かし直す。準備の途中なら、終わったら呼ぶ処理の列に足す
    st <- ctxState l.ctx
    when (st == "suspended") $ resume l.ctx
    case l.status of
      Ready -> onReady
      Waiting ws -> Ref.write (Just l { status = Waiting (A.snoc ws onReady) }) live
      Failed -> pure unit
  Nothing -> do
    ctx <- newAudioContext
    -- 準備 (ワークレットの読み込み) は時間がかかるので、先に「準備中」と記録して、2 重に作らないようにする
    Ref.write (Just { ctx, status: Waiting [ onReady ], node: Nothing, master: Nothing, analyser: Nothing }) live
    onStateChange ctx onState
    patches <- getPatches
    gain <- getGain
    let
      start = do
        g <- buildGraph ctx { patches } gain
        liftEffect do
          an <- newAnalyser ctx scopeSize
          connect g.out an
          connect an (destination ctx)
          pure { g, an }
      -- 状態を決め、待っていた処理を返す
      finish status f = do
        ws <- Ref.read live <#> case _ of
          Just { status: Waiting ws } -> ws
          _ -> []
        Ref.modify_ (map \l -> f (l { status = status })) live
        pure ws
    start # runAff_ case _ of
      Left e -> do
        _ <- finish Failed identity
        onError (message e)
      Right { g, an } -> do
        ws <- finish Ready _ { node = Just g.node, master = Just g.master, analyser = Just an }
        onState
        for_ ws identity

-- | 音源ワークレットへメッセージを送る (音声がまだ始まっていなければ何もしない)
postMsg :: Msg -> Effect Unit
postMsg msg = Ref.read live >>= \l -> for_ (l >>= _.node) \n -> postMessage n msg

-- | AudioContext の現在時刻 (秒)。始まっていなければ 0。曲の再生位置はこれを基準にする
currentTime :: Effect Number
currentTime = Ref.read live >>= maybe (pure 0.0) (ctxTime <<< _.ctx)

-- | AudioContext のサンプルレート (始まっていなければ defaultSampleRate)
sampleRate :: Effect Number
sampleRate = Ref.read live <#> maybe defaultSampleRate (ctxSampleRate <<< _.ctx)

-- | AudioContext の状態 (まだ無ければ "none")
audioState :: Effect String
audioState = Ref.read live >>= maybe (pure "none") (ctxState <<< _.ctx)

-- | 音源ワークレットが使える状態か
hasNode :: Effect Boolean
hasNode = Ref.read live <#> \l -> isJust (l >>= _.node)

-- | マスター音量を変える (volumeSmoothing 秒の時定数で滑らかに)
setMasterGain :: Number -> Effect Unit
setMasterGain g = Ref.read live >>= \ml -> for_ ml \l -> for_ l.master \m -> do
  t <- ctxTime l.ctx
  setTargetAtTime (gainParam m) g t volumeSmoothing
  setDrumGain m g t volumeSmoothing

-- | オシロスコープ用の波形 (音声がまだなければ Nothing)。
-- | 返す配列は使い回すので、次に呼ぶまでに読むこと
scopeData :: Effect (Maybe Float32Array)
scopeData = Ref.read live >>= \l -> case l >>= _.analyser of
  Nothing -> pure Nothing
  Just an -> do
    getFloatTimeDomainData an scopeBuf
    pure (Just scopeBuf)

-- | 出力の波形を読む部品 (スペクトラムアナライザーをつなぐ先。音声がまだなければ null)
analyserNode :: Effect (Nullable Node)
analyserNode = Ref.read live <#> \l -> toNullable (l >>= _.analyser)

-- | イコライザーの帯 (0 から) の上げ下げ (dB)
foreign import setEqGain :: Int -> Number -> Effect Unit

-- | 出口の音量の倍率 (音量のつまみが 100% を超える分)
foreign import setOutputBoost :: Number -> Effect Unit

-- | 音源を切り替える (Nothing は FM 音源)。鳴っている音はすべて止める
setSoundFont :: Maybe SF.Font -> Effect Unit
setSoundFont font = do
  postPanic
  Ref.write (font <#> \f -> { font: f, player: Nothing }) soundFont

-- | SoundFont を使っていて音声が始まっていれば、演奏状態を用意して k を呼ぶ
withPlayer :: (SF.Player -> Context -> Node -> Effect Unit) -> Effect Unit
withPlayer k = do
  msf <- Ref.read soundFont
  ml <- Ref.read live
  case msf, ml of
    Just sf, Just { ctx, master: Just master } -> do
      player <- case sf.player of
        Just p -> pure p
        Nothing -> do
          p <- SF.newPlayer sf.font true
          Ref.write (Just sf { player = Just p }) soundFont
          pure p
      k player ctx master
    _, _ -> pure unit

-- | 発音・消音の予約を送る (空なら送らない)
postEvents :: Array EngineEvent -> Effect Unit
postEvents evs = unless (A.null evs) do
  Ref.read soundFont >>= case _ of
    Nothing -> postMsg (Events evs)
    Just _ -> withPlayer \player ctx master ->
      -- イベントの時刻はサンプルフレーム (0 はすぐ)
      SF.play player ctx master (ctxTime ctx) (\e -> e.t / ctxSampleRate ctx) evs

-- | 曲を鳴らす準備ができたら k を呼ぶ。SoundFont なら曲の初めの波形を読み終えてから、FM 音源ならすぐ。
-- | events は再生を始める位置からの音 (t は秒)
prepareSong :: Array EngineEvent -> Effect Unit -> Effect Unit
prepareSong events k = Ref.read soundFont >>= case _ of
  Nothing -> k
  Just { font } -> SF.prepareSong font events k

-- | 音色 1 つの更新を送る (鳴っている音にも反映される)
postPatch :: Int -> Patch -> Effect Unit
postPatch i p = postMsg (SetPatch i p)

-- | 音色の全部を入れ替える
postPatches :: Array Patch -> Effect Unit
postPatches = postMsg <<< SetPatches

-- | 指定したボイスの予約を捨て、鳴っている音をリリースへ (曲の停止)
postStop :: Array Int -> Effect Unit
postStop voices = do
  postMsg (Stop voices)
  withPlayer \player ctx _ -> do
    now <- ctxTime ctx
    SF.stopVoices player now (\v -> A.elem v voices)

-- | 全ボイスを即座に止め、予約もすべて捨てる
postPanic :: Effect Unit
postPanic = do
  postMsg Panic
  withPlayer \player _ _ -> SF.panic player

-- | WAV 書き出しのサンプルレート
wavRate :: Number
wavRate = defaultSampleRate

-- | 曲全体を WAV にする (OfflineAudioContext で描いて 16bit PCM の Blob に)。
-- | events の t は秒、duration は曲の長さ (秒)、gain はマスター音量
renderWav :: Array Patch -> Array EngineEvent -> Number -> Number -> (Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
renderWav patches events duration gain onDone onError = runAff_ done do
  off <- liftEffect $ newOfflineContext outputChannels (toIdx (ceil ((duration + wavTailSeconds) * wavRate))) wavRate
  sf <- liftEffect $ Ref.read soundFont
  let engineEvents = if isJust sf then [] else events <#> \e -> e { t = round (e.t * wavRate) }
  g <- buildGraph off { patches, events: engineEvents } gain
  liftEffect $ connect g.out (destination off)
  -- SoundFont は、最初の区間の波形を読み終えてから書き出しを始める (次の行の startRendering がそれを待つ)
  for_ sf \{ font } -> makeAff \k -> SF.render font off g.master duration events (k (Right unit)) $> nonCanceler
  buf <- startRendering off
  liftEffect $ encodeWav buf
  where
  done = case _ of
    Left e -> onError (message e)
    Right b -> onDone b

-- | 16bit PCM の WAV (リトルエンディアン、チャンネルを交互に並べる)
encodeWav :: AudioBuffer -> Effect Blob
encodeWav buf = do
  let
    ch = numberOfChannels buf
    n = bufferLength buf
    sr = toIdx (bufferSampleRate buf)
    frameBytes = ch * bytesPerSample -- 1 サンプル時刻ぶん (全チャンネル) のバイト数
    size = n * frameBytes
  ab <- AB.empty (wavHeaderBytes + size)
  header :: Int8Array <- TA.part ab 0 wavHeaderBytes
  -- RIFF の大きさは、先頭の 8 バイト ("RIFF" とこの値) を除いた残り。fmt チャンクは 16 バイト、形式 1 は PCM
  _ <- TA.set header Nothing $ A.concat
    [ str "RIFF", u32 (wavHeaderBytes - 8 + size), str "WAVE", str "fmt ", u32 16, u16 1, u16 ch
    , u32 sr, u32 (sr * frameBytes), u16 frameBytes, u16 bitsPerSample, str "data", u32 size
    ]
  pcm :: Int16Array <- TA.part ab (wavHeaderBytes / bytesPerSample) (n * ch) -- ヘッダーの次から (位置は 2 バイト単位)
  chans <- traverse (getChannelData buf) (A.range 0 (ch - 1))
  _ <- forWithIndex chans \c xs ->
    loop 0 n \i -> do
      x <- unsafePartial (TA.unsafeAt xs i)
      let
        v = max (-1.0) (min 1.0 (unsafeCoerce x))
        o = i * ch + c
      TA.fill (toIdx (if v < 0.0 then v * pcmNegativeScale else v * pcmPositiveScale)) o (o + 1) pcm
  pure (D.bufferBlob ab "audio/wav")
  where
  -- Int8Array に入れるので 128 以上の値は同じビット列の負数になる
  str s = toCharCode <$> toCharArray s
  u16 x = [ and x 255, and (shr x 8) 255 ]
  u32 x = [ and x 255, and (shr x 8) 255, and (shr x 16) 255, and (shr x 24) 255 ]
