-- | アプリの状態 (Env) とトラック表示の型
module App.Env where

import Prelude

import App.Bank (jsBank, loadBank, preset, stringifyBank)
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String as S
import Data.Tuple (Tuple)
import Effect (Effect)
import Effect.Ref as Ref
import Mml as Mml
import Presets (Patch)
import Util (storageKeys)
import Web.Dom as D

-- | 「パートの鳴っている状態」の 1 行。
-- | name パート名、color パートの色、rhythm リズムのパートか、el〜 書き換える要素 (音色名・アイコン・音名・メーター)、
-- | st いまの状態 (毎フレーム読み書きする)
type TrackView =
  { name :: String
  , color :: String
  , rhythm :: Boolean
  , elPatch :: D.Element
  , elIcon :: D.Element
  , elNote :: D.Element
  , elMeter :: D.Element
  , st :: Ref.Ref TrackState
  }

-- | パートの状態。項目の意味は、すぐ下の emptyTrackState の説明を参照
type TrackState =
  { label :: Maybe String, midi :: Maybe Int, notes :: Map.Map Int Int, level :: Number, patch :: Maybe Int, iconKey :: String, ptext :: String, ntext :: String, meter :: Int }

-- | パートの状態の初期値 (何も鳴っていない)。
-- | label 画面に出す音名、midi 一番低い鳴っている音、notes ボイス → 音、level メーターの値、
-- | patch 音色番号、iconKey/ptext/ntext/meter は前回画面に書いた値 (変わったときだけ書き換えるための記憶)
emptyTrackState :: TrackState
emptyTrackState = { label: Nothing, midi: Nothing, notes: Map.empty, level: 0.0, patch: Nothing, iconKey: "", ptext: "", ntext: "-", meter: -1 }

-- | 鍵盤側で鳴らしている音の識別子 (消音する相手を探すのに使う)。
-- | KNote 鍵盤の音 (ノート番号)、KPad ドラムパッド (ドラム番号)、KPreview 楽譜エディタの試聴 (呼ぶたびに変わる通し番号)
data HeldKey = KNote Int | KPad Int | KPreview Int | KMidi Int

derive instance Eq HeldKey
derive instance Ord HeldKey

-- | 曲の選択欄 (#songSelect) で「編集中の曲」を表す値 (曲の番号は 0 から)
editingValue :: String
editingValue = "-1"

-- | 鳴っているメロディの音 1 つ (同時発音数の制限で、古い音から切るために使う)
-- | start は発音の時刻、muted は他の音に奪われて消音済みか (そのボイスの本来の消音は送らない)
type PolyNote = { start :: Number, muted :: Boolean }

-- | アプリ全体で共有する状態。どれも Ref (書き換えられる入れ物) で、newEnv で 1 回だけ作って各モジュールに渡す。
-- | 【音色】 bank 音色バンク、curPatch 編集中の音色番号、clipboard コピーした音色、saveTimer バンクの保存待ちのタイマー
-- | 【再生】 song 再生中の曲、playing 再生中か、startTime 曲の 0 秒にあたる音声の時刻、cursor 次に送るイベントの番号、
-- |   stops 再生を止めた回数 (準備を待っている間に止められたかを見分ける)、
-- |   loopOffset ループで進んだ分の秒数、timer 先読みのタイマー、uiQueue 音源に送ったが画面にはまだ出していないイベント、
-- |   polyState 鳴っているメロディの音 (同時発音数の制限用)、tracks パートの表示の行
-- | 【画面の更新】 wake 休んでいる更新ループをすぐに動かす、onFrame 毎フレーム一緒に呼ぶ処理 (楽譜の再生位置。どちらも App の startFrames を参照)
-- | 【音色エディタ】 updaters 音色が変わったときに、画面の部品を合わせる関数
-- | 【鍵盤】 held 鳴らしている音 → ボイス、voiceLastUse ボイス → 最後に使った順番、useCounter その順番を振る数、
-- |   kbdOctave PC キー下段のオクターブ、keyEls ノート番号と鍵の要素、pcHeld 押している PC キー → 音、
-- |   lastKeyState 前に描いた鍵の状態 (変わった鍵だけ描き直すため)、previewSeq 試聴の通し番号
-- | 【曲】 songDirty 読み込んだ後に MML を書き換えたか、saveSongTimer MML の保存待ちのタイマー、
-- |   lastSel 最後に選んだ曲、songLoaded 曲を読み込んだときに呼ぶ関数、onEnd は項目の横の説明を参照
type Env =
  { bank :: Ref.Ref (Array Patch)
  , curPatch :: Ref.Ref Int
  , clipboard :: Ref.Ref (Maybe Patch)
  , saveTimer :: Ref.Ref Int
  -- プレイヤー
  , song :: Ref.Ref (Maybe Mml.Song)
  , playing :: Ref.Ref Boolean
  , startTime :: Ref.Ref Number
  , cursor :: Ref.Ref Int
  , stops :: Ref.Ref Int
  , loopOffset :: Ref.Ref Number
  , timer :: Ref.Ref Int
  , uiQueue :: Ref.Ref (Array { time :: Number, ev :: Mml.Event })
  -- 同時発音数の制限用: 鳴っているメロディのボイス → 発音の時刻と、奪われて消音済みか
  , polyState :: Ref.Ref (Map.Map Int PolyNote)
  , tracks :: Ref.Ref (Array TrackView)
  -- 画面の更新
  , wake :: Ref.Ref (Effect Unit)
  , onFrame :: Ref.Ref (Effect Unit)
  -- | MIDI 鍵盤の打鍵を楽譜に入れる処理 (ノート番号、ほかの鍵を押さえているか)。受け付けたら true
  , midiInput :: Ref.Ref (Int -> Boolean -> Effect Boolean)
  -- 音色エディタ
  , updaters :: Ref.Ref (Array (Effect Unit))
  -- 鍵盤
  , held :: Ref.Ref (Map.Map HeldKey Int)
  , voiceLastUse :: Ref.Ref (Map.Map Int Int)
  , useCounter :: Ref.Ref Int
  , kbdOctave :: Ref.Ref Int
  , keyEls :: Ref.Ref (Array (Tuple Int D.Element))
  , pcHeld :: Ref.Ref (Map.Map String Int)
  , lastKeyState :: Ref.Ref (Map.Map Int String)
  , previewSeq :: Ref.Ref Int
  -- 曲
  , songDirty :: Ref.Ref Boolean
  , saveSongTimer :: Ref.Ref Int
  , lastSel :: Ref.Ref String
  , songLoaded :: Ref.Ref (Array (Effect Unit))
  -- 曲が最後まで鳴り終わったときに呼ぶ (曲リストの次の曲へ進む)
  , onEnd :: Ref.Ref (Effect Unit)
  }

-- | PC キー下段の最初のオクターブ (最低音は C3)
defaultKbdOctave :: Int
defaultKbdOctave = 3

-- | 音色バンクの保存を、最後の編集から待つ時間 (ミリ秒)
saveDelayMs :: Int
saveDelayMs = 300

-- | アプリの状態をすべて作る (音色バンクを読み込み、Ref を初期化する)
newEnv :: Effect Env
newEnv = do
  -- 音色: バンク、編集中の音色番号、コピーした音色、保存の予約
  b <- loadBank
  bank <- Ref.new b
  curPatch <- Ref.new 0
  clipboard <- Ref.new Nothing
  saveTimer <- Ref.new 0
  -- 再生: 曲、始めた時刻、次に鳴らすイベントの番号、ループで進んだ秒数、予約のタイマー、画面に反映するイベントの列
  song <- Ref.new Nothing
  playing <- Ref.new false
  startTime <- Ref.new 0.0
  cursor <- Ref.new 0
  stops <- Ref.new 0
  loopOffset <- Ref.new 0.0
  timer <- Ref.new 0
  uiQueue <- Ref.new []
  polyState <- Ref.new Map.empty
  wake <- Ref.new (pure unit)
  onFrame <- Ref.new (pure unit)
  midiInput <- Ref.new \_ _ -> pure false
  tracks <- Ref.new []
  -- 音色編集の表示を合わせる処理
  updaters <- Ref.new []
  -- 鍵盤: 押している鍵とボイス、ボイスを使った順番、PC キーボードのオクターブと押しているキー、光らせた鍵
  held <- Ref.new Map.empty
  voiceLastUse <- Ref.new Map.empty
  useCounter <- Ref.new 0
  kbdOctave <- Ref.new defaultKbdOctave
  keyEls <- Ref.new []
  pcHeld <- Ref.new Map.empty
  lastKeyState <- Ref.new Map.empty
  previewSeq <- Ref.new 0
  -- MML 欄: 書き換えたか、保存の予約、選んでいた曲、読み込んだときの MML
  songDirty <- Ref.new false
  saveSongTimer <- Ref.new 0
  lastSel <- Ref.new "0"
  songLoaded <- Ref.new []
  onEnd <- Ref.new (pure unit)
  pure
    { bank, curPatch, clipboard, saveTimer, song, playing, startTime, cursor, stops, loopOffset, timer, uiQueue, polyState, tracks, wake, onFrame, midiInput, updaters
    , held, voiceLastUse, useCounter, kbdOctave, keyEls, pcHeld, lastKeyState, previewSeq, songDirty, saveSongTimer, lastSel, songLoaded, onEnd
    }

-- | 番号の音色を返す (範囲外なら Nothing)
getPatch :: Env -> Int -> Effect (Maybe Patch)
getPatch env i = A.index <$> Ref.read env.bank <@> i

-- | いま選んでいる音色 (無ければ初期値)
curPatchOf :: Env -> Effect Patch
curPatchOf env = do
  i <- Ref.read env.curPatch
  fromMaybe (preset i) <$> getPatch env i

-- | いま選んでいる音色を関数で書き換える
modifyCur :: Env -> (Patch -> Patch) -> Effect Unit
modifyCur env f = do
  i <- Ref.read env.curPatch
  Ref.modify_ (\b -> fromMaybe b (A.modifyAt i f b)) env.bank

-- | 音色バンクを localStorage に保存する。編集のたびに書くと重いので、最後の編集から saveDelayMs 後にまとめて書く
saveBank :: Env -> Effect Unit
saveBank env = do
  D.clearTimeout =<< Ref.read env.saveTimer
  t <- D.setTimeout saveDelayMs do
    b <- Ref.read env.bank
    void $ D.lsSet storageKeys.bank (stringifyBank false (jsBank b))
  Ref.write t env.saveTimer

-- | MML のエラーを画面に出す (無ければ欄を隠す)
showErrors :: Array String -> Effect Unit
showErrors list = do
  el <- D.qs "#mmlErrors"
  if A.null list then do
    D.setHidden el true
    D.setText el ""
  else do
    D.setHidden el false
    D.setText el (S.joinWith "\n" list)
