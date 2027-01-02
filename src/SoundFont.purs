-- | SoundFont (.sf2) の読み込みと再生
-- |
-- | FM 音源のかわりに、利用者が開いた SoundFont の波形で演奏する。受け取るイベントは FM 音源と同じ (ボイス番号・音程・強さ・定位・音色番号) なので、
-- | プレイヤー・鍵盤・WAV 書き出しは、そのまま使える。
-- |
-- | 音色番号の対応: @0〜@127 は GM の同じ番号、拡張音色はその音色の gm の番号、ドラムは GM のドラムキット (バンク 128) の対応する打楽器。
-- |
-- | 大きなファイル (1GB 近いもの) も開けるように、全体をメモリに読まない。時間のかかる「ファイルを読む」処理は、続きを受け取る形にしてある:
-- |   parse        開く。一覧表だけを読む
-- |   prepareSong  曲を始める前に、初めの波形を読み、残りを裏で読んでおく
-- |   play         画面での再生。まだ読んでいない波形があれば、読み終えてから順に鳴らす
-- |   render       WAV の書き出し。1 秒ぶんずつ、波形をそろえてから描く
-- |
-- | 対応しているもの: 音域・強さごとの波形の選択、ループ、音程の補正、音量のエンベロープ、定位、ローパスフィルタ (モジュレーションのエンベロープによる開閉を含む)、
-- | 2 つの LFO (ビブラート用と、音程・音量・フィルタを揺らすモジュレーション用)、排他クラス (ハイハットなど)。
-- | 対応していないもの: エンベロープによる音程の変化、モジュレータ、24bit 波形の下位 8bit、圧縮波形 (SF3)。
module SoundFont where

import Prelude

import Data.Array as A
import Data.Either (Either(..))
import Data.Foldable (foldl, for_)
import Data.Int as Int
import Data.Lazy (Lazy, defer, force)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe, isJust)
import Data.Nullable (Nullable, toMaybe)
import Data.Number (ln10, log, pow)
import Data.String.CodeUnits as SCU
import Data.Traversable (for, traverse)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Midi (drumToGM)
import Mml as Mml
import Presets (centerPan, drumFirst, extFirst, maxNote, middleC, presetBank)
import Synth.Types (EngineEvent)
import Web.Dom (Blob, Element)

-- ================================================================== ブラウザの機能 (実体は SoundFont.js)

-- | ファイルの中身を、バイト位置を指定して読むもの (DataView)。整数はリトルエンディアン
foreign import data View :: Type
-- | 読んだ波形の置き場
foreign import data Cache :: Type
-- | 鳴らせる形にした波形 (AudioBuffer)
foreign import data Buffer :: Type
-- | 鳴らしている音 1 つ (音の出どころ、LFO、消音のつまみ、終わる時刻)
foreign import data Voice :: Type

-- | View の全体のバイト数
foreign import byteLength :: View -> Int
-- | 符号なし 8 ビット。i8・u16 なども同じで、整数はバイト位置
foreign import u8 :: View -> Int -> Int
-- | 符号付き 8 ビット
foreign import i8 :: View -> Int -> Int
-- | 符号なし 16 ビット
foreign import u16 :: View -> Int -> Int
-- | 符号付き 16 ビット
foreign import i16 :: View -> Int -> Int
-- | 符号なし 32 ビット
foreign import u32 :: View -> Int -> Int
-- | 4 文字の名札 (チャンクの種類。"RIFF" や "shdr" など)
foreign import tag :: View -> Int -> String
-- | ファイルの、波形データの場所と一覧表を調べる (波形そのものは読まない)。引数は、できたときと、だめなとき (理由の名前)
foreign import readLayout :: Blob -> (Layout -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
-- | 空の置き場を作る。引数は、波形を読めなかったときに 1 回だけ行う処理
foreign import newCache :: Effect Unit -> Effect Cache
-- | 置き場にある波形
foreign import findSample :: Cache -> String -> Effect (Nullable Buffer)
-- | 波形がすべて置き場にそろってから、続きを行う (そろっていれば、待たずにその場で)。引数は、置き場、波形、続き
foreign import loadSamples :: Cache -> Array SampleRef -> Effect Unit -> Effect Unit
-- | 波形を、並んでいる順に裏で読んでおく
foreign import prefetchSamples :: Cache -> Array SampleRef -> Effect Unit
-- | 時刻 (秒) に音を鳴らし始める。引数は、音声、出力先、波形、鳴らし方、時刻
-- | 音の出力先 (打楽器で、専用の通り道があれば、そちら)
foreign import busOf :: forall node. node -> Boolean -> node
foreign import startVoice :: forall ctx node. ctx -> node -> Buffer -> VoiceParams -> Number -> Effect Voice
-- | 時刻 (秒) から、指定した秒数をかけて音を消す。もう消え始めている音には何もしない
foreign import releaseVoice :: Voice -> Number -> Number -> Effect Unit
-- | 音をすぐに止める (消音の時間をかけない)
foreign import killVoice :: Voice -> Effect Unit
-- | 鳴り始める時刻 (秒)
foreign import voiceStart :: Voice -> Number
-- | 鳴り終わる時刻 (秒)。離していない繰り返しの波形では無限大
foreign import voiceEnd :: Voice -> Effect Number
-- | WAV の書き出し用: 書き出しの途中で、一定の間隔ごとに止めて処理をはさむ。処理には、区間の番号と「書き出しを続ける」操作を渡す
foreign import onEachStep :: forall ctx. ctx -> Number -> Int -> (Int -> Effect Unit -> Effect Unit) -> Effect Unit

-- | ファイルの中の場所。pdta は一覧表 (メモリに読んだもの)、smplAt は波形データの位置 (バイト)、smplFrames はその長さ (サンプル数)。
-- | 2GB を超えるファイルでも桁があふれないように、位置は Number で持つ
type Layout = { pdta :: View, smplAt :: Number, smplFrames :: Int }

-- | ファイルから読む波形 1 つ。key は置き場での名前、start は波形データの先頭からのサンプル数
type SampleRef = { key :: String, file :: Blob, at :: Number, start :: Int, frames :: Int, rate :: Number, whole :: Boolean }

-- | startVoice に渡す、鳴らし方。時間は秒、loopStart・loopEnd は波形の中の位置 (秒)
type VoiceParams =
  { speed :: Number
  , loop :: Boolean
  , loopStart :: Number
  , loopEnd :: Number
  , gain :: Number
  , pan :: Number
  , delay :: Number
  , attack :: Number
  , hold :: Number
  , decay :: Number
  , sustain :: Number
  , cutoff :: Number
  , q :: Number
  -- フィルタのエンベロープ: カットオフを最大 envCents セント動かし、そのあと envSustain セントに落ち着く
  , envCents :: Number
  , envSustain :: Number
  , envDelay :: Number
  , envAttack :: Number
  , envHold :: Number
  , envDecay :: Number
  -- ビブラート用の LFO: 始まるまでの秒、速さ (Hz)、音程の深さ (セント)
  , vibDelay :: Number
  , vibFreq :: Number
  , vibPitch :: Number
  -- モジュレーション用の LFO: 音程・フィルタはセント、音量は dB
  , lfoDelay :: Number
  , lfoFreq :: Number
  , lfoPitch :: Number
  , lfoCutoff :: Number
  , lfoVolume :: Number
  }

-- | 端末のファイルを指す取っ手 (FileSystemFileHandle)。次に来たときも、元のファイルを直接読むために覚えておく
foreign import data Handle :: Type

-- | 開いたファイル 1 つ (path はフォルダからの道筋)。handle は、端末のファイルを直接読めるブラウザだけにある
type File = { path :: String, data :: Blob, handle :: Nullable Handle }

-- | 楽器を推し量るための、名前の語分けと正規表現の照合
foreign import nameWords :: String -> String
foreign import matches :: String -> String -> Boolean

-- | 開いた SoundFont / SFZ 1 件。program は SFZ を割り当てる音色 (128 はドラム、129 からは仲間全体。SF2 では使わない)、order は優先順 (小さいほど先)
type Entry = { id :: String, name :: String, program :: Int, order :: Int, files :: Array File }

-- | 保存してあるファイル 1 つ (取っ手か、中身の写し)。openEntry で File にするまで読めない
foreign import data StoredFile :: Type

-- | 保存してある 1 件 (files のほかは Entry と同じ)
type Stored = { id :: String, name :: String, program :: Int, order :: Int, files :: Array StoredFile }

-- | 次に来たときのための保存。取っ手のあるファイルは取っ手だけを覚える。取っ手のないファイルは、
-- | はじめの引数が真なら中身をブラウザに写し、偽なら道筋だけを覚える
foreign import saveEntry :: Boolean -> Entry -> Effect Unit -> (String -> Effect Unit) -> Effect Unit
-- | 保存したものを、優先順に並べて渡す (前の版の保存も、同じ形にして渡す)
foreign import loadEntries :: (Array Stored -> Effect Unit) -> Effect Unit
-- | 道筋だけを覚えているものか (中身を読むには、同じファイルを選び直してもらう)
foreign import pathsOnly :: Stored -> Boolean
-- | 保存した 1 件を読める形にする。はじめの引数は、読む許可がないときに利用者に聞くか (聞けるのは、ボタンを押した直後だけ)。
-- | 続く引数は、できたときと、だめなとき (理由の名前: "permission" / "missing" / "reselect")
foreign import openEntry :: Boolean -> Stored -> (Entry -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
-- | 保存を 1 件消す (id、できたとき、だめなとき)
foreign import removeEntry :: String -> Effect Unit -> (String -> Effect Unit) -> Effect Unit
-- | 保存に付ける、重ならない id
foreign import newEntryId :: Effect String

-- | SFZ の鳴らし方 1 つ (値は SFZ の単位のまま。時間は秒、音量は dB)
type SfzRegion =
  { data :: Blob, end :: Int, offset :: Int, loopStart :: Int, loopEnd :: Int, loop :: Boolean, autoLoop :: Boolean, oneShot :: Boolean
  , keyLo :: Int, keyHi :: Int, velLo :: Int, velHi :: Int, root :: Int, tune :: Int, transpose :: Int, keytrack :: Int
  , volume :: Number, pan :: Number, delay :: Number, attack :: Number, hold :: Number, decay :: Number, sustain :: Number, release :: Number
  , cutoff :: Number, resonance :: Number, exclusive :: Int
  }
-- | 音声ファイルの見出しから分かる値
type Header = { rate :: Int, frames :: Int, loopStart :: Int, loopEnd :: Int }
-- | 読んである見出し
foreign import headerOf :: Blob -> Effect (Nullable Header)
-- | ファイルの見出しがそろってから続きを行う (そろっていれば、その場で)
foreign import readHeaders :: Array Blob -> Effect Unit -> Effect Unit
-- | ファイルの大きさ (バイト)
foreign import blobSize :: Blob -> Number
-- | SFZ (2 番目の引数の .sfz) を読み、鳴らし方の一覧にする。missing は見つからなかった波形の数、used は使ったファイル
foreign import readSfz :: Array File -> File -> ({ regions :: Array SfzRegion, missing :: Int, used :: Array File } -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
-- | ほかの .sfz から #include されていない .sfz (それぞれが 1 つの音色)
foreign import mainSfz :: Array File -> (Array File -> Effect Unit) -> Effect Unit
-- | 端末のファイルを直接読めるブラウザか (読めなければ、次回のためには中身を写しておく必要がある)
foreign import readsDirectly :: Effect Boolean
-- | ファイル選択欄を押したら選んでもらい、選んだすべてのファイルを渡す。引数は、選択欄、選んだ直後に行うこと、ファイルを受け取る続き
foreign import onPickFiles :: Element -> Effect Unit -> (Array File -> Effect Unit) -> Effect Unit

-- ================================================================== 読み込んだ SoundFont

-- | 波形 1 つの見出し (shdr)。位置は smpl の先頭からのサンプル数
type Sample =
  { start :: Int, end :: Int, loopStart :: Int, loopEnd :: Int, rate :: Int, key :: Int, correction :: Int
  , file :: Blob, at :: Number, whole :: Boolean, autoLoop :: Boolean
  }

-- | 項目番号 (SF2 の generator) → 値
type Gens = Map.Map Int Int

-- | 音域と強さの範囲が決まった 1 つの鳴らし方 (プリセットと楽器の指定を重ねたもの)
type Region =
  { keyLo :: Int, keyHi :: Int, velLo :: Int, velHi :: Int, id :: String, sample :: Sample, gens :: Gens }

-- | 開いた SoundFont (複数を重ねたものも同じ形)。samples 波形の見出し、buffers 読んだ波形の置き場
type Font =
  -- presetKey (バンクと番号) → 鳴らし方。大きなファイルではすべてを組み立てると重いので、使うときに組み立てる (Lazy)
  { presets :: Map.Map Int (Lazy (Array Region))
  , buffers :: Cache
  , group :: Boolean -- 仲間の音色をまとめて受け持つ SFZ (金管全体など)
  }

-- | 複数の SoundFont を重ねて 1 つにする。同じ音色は、並びの先にあるものを使う。
-- | ただし、仲間をまとめた SFZ (group) は、その音色だけのものがほかにあれば、そちらに譲る
merge :: Array Font -> Effect Unit -> Effect Font
merge fonts onReadError = do
  buffers <- newCache onReadError
  let
    -- 波形の名前 (id) がフォントどうしで重ならないように、何番目のフォントかを前に付ける
    tagged i = map \l -> defer \_ -> map (\r -> r { id = show i <> "." <> r.id }) (force l)
    ranked = A.sortWith (\(Tuple _ font) -> font.group) (A.mapWithIndex Tuple fonts)
    presets = foldl (\acc (Tuple i font) -> Map.union acc (tagged i font.presets)) Map.empty ranked
  pure { presets, buffers, group: false }

-- | 仲間の音色をまとめた割り当て。SFZ の番号は、0〜127 が GM の音色、128 がドラム、129 からがこの並び
groups :: Array (Array Int)
groups =
  [ A.range 56 63 -- 129 金管全体
  , A.range 64 79 -- 130 木管全体
  , A.range 40 45 <> [ 48, 49 ] -- 131 弦全体
  ]

-- | 割り当ての番号の最大
lastProgram :: Int
lastProgram = drumBank + A.length groups

-- | SFZ を開き、program の音色 (128 はドラム、129 からは groups の仲間全部) を持つ SoundFont にする。missing は、見つからなかった波形の数
parseSfz :: Array File -> File -> Int -> (Either String { font :: Font, missing :: Int, used :: Array File } -> Effect Unit) -> Effect Unit
parseSfz files main program k = do
  buffers <- newCache (pure unit)
  readSfz files main
    ( \{ regions, missing, used } -> do
        let
          members = A.index groups (program - drumBank - 1)
          keys
            | program == drumBank = [ presetKey drumBank 0 ]
            | otherwise = map (presetKey 0) (fromMaybe [ program ] members)
          -- end・loopStart・loopEnd・rate は、指定がなければ仮の値のまま (鳴らすときに withHeader で補う)
          sample r =
            { start: 0, end: r.end, loopStart: r.loopStart, loopEnd: r.loopEnd, rate: 0, key: r.root, correction: 0
            , file: r.data, at: 0.0, whole: true, autoLoop: r.autoLoop
            }
          one i r = { keyLo: r.keyLo, keyHi: r.keyHi, velLo: r.velLo, velHi: r.velHi, id: show i, sample: sample r, gens: sfzGens r }
        -- 鳴らし方は使うときに組み立てる (SFZ が何百もあっても、鳴らさないものには手間をかけない)
          built = defer \_ -> A.mapWithIndex one regions
          presets = Map.fromFoldable (map (\key -> Tuple key built) keys)
        k (Right { font: { presets, buffers, group: isJust members }, missing, used })
    )
    (k <<< Left)

-- | SFZ の one_shot (離しても最後まで鳴らす) を覚えておく番号。SoundFont の generator にはない番号を使う
oneShotGen :: Int
oneShotGen = 200

-- | SFZ の値を、SoundFont の指定 (generator) の単位に直す
sfzGens :: SfzRegion -> Gens
sfzGens r = Map.union set defaults
  where
  -- 秒 → タイムセント (0 は「0 秒」)
  time s = if s <= 0.001 then noTime else Int.round (1200.0 * log s / log 2.0)
  -- サステイン (%) → 最大からの下がり (0.1 dB)
  drop = if r.sustain <= 0.0 then 1000 else clamp 0 1000 (Int.round (-200.0 * log (r.sustain / 100.0) / ln10))
  -- SFZ の decay はサステインまでの時間、SoundFont は 100 dB 下がる時間
  decay = if drop > 0 then r.decay * 1000.0 / Int.toNumber drop else r.decay
  set = Map.fromFoldable
    [ Tuple param.sampleModes (if r.loop then 1 else 0)
    , Tuple param.startOffset r.offset
    , Tuple param.rootKey r.root
    , Tuple param.fineTune r.tune
    , Tuple param.coarseTune r.transpose
    , Tuple param.scaleTuning r.keytrack
    -- 音量は下げる方だけ (voiceOf の attenuationFactor を打ち消す)
    , Tuple param.attenuation (max 0 (Int.round (-r.volume * 10.0 / attenuationFactor)))
    , Tuple param.pan (Int.round (r.pan * 5.0))
    , Tuple param.delay (time r.delay)
    , Tuple param.attack (time r.attack)
    , Tuple param.hold (time r.hold)
    , Tuple param.decay (time decay)
    , Tuple param.sustain drop
    , Tuple param.release (time r.release)
    , Tuple param.filterFc (if r.cutoff > 0.0 then Int.round (1200.0 * log (r.cutoff / centZeroHz) / log 2.0) else openCutoff)
    , Tuple param.filterQ (Int.round (r.resonance * 10.0))
    , Tuple param.exclusive r.exclusive
    , Tuple oneShotGen (if r.oneShot then 1 else 0)
    ]

-- | バンクと音色番号を、1 つの整数にまとめる
presetKey :: Int -> Int -> Int
presetKey bank program = bank * 128 + program

-- | GM のドラムキットのバンク
drumBank :: Int
drumBank = 128

-- ---------------------------------------------------------------- generator の番号

-- | 指定の項目 (generator) の番号。SoundFont 2.04 の規格で決まっている値で、使うものだけを挙げる
param ::
  -- 波形の範囲・繰り返し方
  { startOffset :: Int, endOffset :: Int, loopStartOffset :: Int, loopEndOffset :: Int, startCoarse :: Int, endCoarse :: Int, loopStartCoarse :: Int, loopEndCoarse :: Int
  , sampleModes :: Int
  -- フィルタ (明るさ) と、それを動かすエンベロープ・LFO
  , filterFc :: Int, filterQ :: Int
  , modEnvToFc :: Int
  , modDelay :: Int, modAttack :: Int, modHold :: Int, modDecay :: Int, modSustain :: Int
  , keyToModHold :: Int, keyToModDecay :: Int
  , modLfoToPitch :: Int, vibLfoToPitch :: Int, modLfoToFc :: Int, modLfoToVolume :: Int
  , modLfoDelay :: Int, modLfoFreq :: Int, vibLfoDelay :: Int, vibLfoFreq :: Int
  -- 定位・音量と、音量のエンベロープ (keyTo〜 は、高い音ほど短くする度合い)
  , pan :: Int, attenuation :: Int
  , delay :: Int, attack :: Int, hold :: Int, decay :: Int, sustain :: Int, release :: Int
  , keyToHold :: Int, keyToDecay :: Int
  -- 音程 (半音・セント・鍵盤 1 つあたりの差) と、波形の元の高さ
  , coarseTune :: Int, fineTune :: Int, scaleTuning :: Int
  , rootKey :: Int
  -- 使う鍵盤と強さの範囲、同時に鳴らない組 (ハイハットの開閉など)、つながる楽器と波形の番号
  , keyRange :: Int, velRange :: Int
  , exclusive :: Int
  , instrument :: Int, sampleId :: Int
  }
param =
  -- 波形の始まり・終わり・繰り返しの始まり・終わりをずらすサンプル数。Coarse の付くものは 32768 サンプル単位
  { startOffset: 0, endOffset: 1, loopStartOffset: 2, loopEndOffset: 3, startCoarse: 4, endCoarse: 12, loopStartCoarse: 45, loopEndCoarse: 50
  -- 繰り返しの種類 (1 と 3 は繰り返す)
  , sampleModes: 54
  -- ローパスフィルタのカットオフ (8.176 Hz からのセント) と、共振 (0.1 dB 単位)
  , filterFc: 8, filterQ: 9
  -- モジュレーションエンベロープ: カットオフを動かす量 (セント)
  , modEnvToFc: 11
  -- その時間 (タイムセント。0 が 1 秒、-1200 で半分) と、最大からの下がり (0.1% 単位)
  , modDelay: 25, modAttack: 26, modHold: 27, modDecay: 28, modSustain: 29
  -- 高い鍵ほど、その hold・decay を短くする割合 (タイムセント / 鍵)
  , keyToModHold: 31, keyToModDecay: 32
  -- LFO の揺れの深さ (音程とカットオフはセント、音量は 0.1 dB 単位)。vibLfo はビブラート専用
  , modLfoToPitch: 5, vibLfoToPitch: 6, modLfoToFc: 10, modLfoToVolume: 13
  -- LFO が始まるまでの時間 (タイムセント) と、速さ (8.176 Hz からのセント)
  , modLfoDelay: 21, modLfoFreq: 22, vibLfoDelay: 23, vibLfoFreq: 24
  -- 定位 (-500 左 〜 500 右) と、音量を下げる量 (0.1 dB 単位)
  , pan: 17, attenuation: 48
  -- 音量のエンベロープ: 時間 (タイムセント) と、最大からの減衰 (0.1 dB 単位)
  , delay: 33, attack: 34, hold: 35, decay: 36, sustain: 37, release: 38
  -- 高い鍵ほど、その hold・decay を短くする割合 (タイムセント / 鍵)
  , keyToHold: 39, keyToDecay: 40
  -- 音程のずれ (半音とセント) と、鍵 1 つで変わる音程 (セント。普通は 100、0 ならどの鍵でも同じ高さ)
  , coarseTune: 51, fineTune: 52, scaleTuning: 56
  -- 波形をそのままの高さで鳴らす鍵 (-1 なら波形の見出しの値を使う)
  , rootKey: 58
  -- 鳴らす鍵とベロシティの範囲 (下位 8 ビットが下限、上位 8 ビットが上限)
  , keyRange: 43, velRange: 44
  -- 排他クラス。同じ番号の音は同時に鳴らない (ハイハットの開閉など)
  , exclusive: 57
  -- 指す先の番号: プリセットが使う楽器と、楽器が使う波形
  , instrument: 41, sampleId: 53
  }

-- | 表 (pdta の中) の 1 項目のバイト数。phdr プリセットの見出し、inst 楽器の見出し、bag 区画、gen 指定、shdr 波形の見出し
itemSize :: { phdr :: Int, inst :: Int, bag :: Int, gen :: Int, shdr :: Int }
itemSize = { phdr: 38, inst: 22, bag: 4, gen: 4, shdr: 46 }

-- | エンベロープの、これより短い時間は 0 とみなさずこの長さにする (秒。指数の変化には 0 秒が使えないため)
minDecay :: Number
minDecay = 0.001

-- | 時間の指定の「0 秒」にあたる値。時間は 1 秒を 0 とするセント (1200 で 2 倍) で書かれ、-12000 で約 1 ミリ秒になる
noTime :: Int
noTime = -12000

-- | カットオフの上限 (8.176 Hz を 0 とするセント。約 20 kHz)。これ以上はフィルタが開いたままとみなす
openCutoff :: Int
openCutoff = 13500

-- | カットオフの下限 (約 19 Hz)
minCutoff :: Int
minCutoff = 1500

-- | セントで書かれた深さ (LFO やエンベロープで動かす幅) の上限。±10 オクターブ
maxDepth :: Int
maxDepth = 12000

-- | 音量の下がりの上限 (1/10 dB 単位。規格の最大 144 dB)
maxAttenuation :: Int
maxAttenuation = 1440

-- | 音量の揺れの上限 (1/10 dB 単位)
maxTremolo :: Int
maxTremolo = 240

-- | 鍵の高さで変えた時間の上限 (約 100 秒)
maxTime :: Int
maxTime = 8000

-- | 0 セントの周波数 (Hz)。ノート番号 0 の高さ
centZeroHz :: Number
centZeroHz = 8.176

-- | 位置の指定のうち、大まかな方の 1 目盛り (サンプル数)
coarseStep :: Int
coarseStep = 32768

-- | 波形のサンプルレートとして受け付ける範囲 (Web Audio の AudioBuffer が必ず扱える 3000〜384000 Hz)
sampleRateOf :: Sample -> Number
sampleRateOf s = Int.toNumber (clamp 3000 384000 s.rate)

-- | モジュレーションホイール (MML の m) を最大にしたときのビブラートの深さ (セント。規格の標準の割り当て)
wheelVibrato :: Number
wheelVibrato = 50.0

-- | 指定が無いときの値 (ここに無いものは 0)
defaults :: Gens
defaults = Map.fromFoldable
  [ Tuple param.filterFc openCutoff, Tuple param.delay noTime, Tuple param.attack noTime, Tuple param.hold noTime, Tuple param.decay noTime
  , Tuple param.release noTime, Tuple param.modDelay noTime, Tuple param.modAttack noTime, Tuple param.modHold noTime, Tuple param.modDecay noTime
  , Tuple param.modLfoDelay noTime, Tuple param.vibLfoDelay noTime
  , Tuple param.scaleTuning 100, Tuple param.rootKey (-1)
  ]

-- | プリセット側の指定を、楽器側の値に足せる項目 (波形の位置や範囲などは足さない)
additive :: Array Int
additive =
  [ param.filterFc, param.filterQ, param.pan, param.delay, param.attack, param.hold, param.decay, param.sustain, param.release, param.keyToHold, param.keyToDecay, param.attenuation, param.coarseTune, param.fineTune, param.scaleTuning
  , param.modEnvToFc, param.modDelay, param.modAttack, param.modHold, param.modDecay, param.modSustain, param.keyToModHold, param.keyToModDecay
  , param.modLfoToPitch, param.vibLfoToPitch, param.modLfoToFc, param.modLfoToVolume, param.modLfoDelay, param.modLfoFreq, param.vibLfoDelay, param.vibLfoFreq
  ]

-- ================================================================== ファイルの解析

-- | pdta の中の 1 つの表 (位置と、項目の数)
type Table = { at :: Int, count :: Int }

-- | at からの範囲に並ぶチャンク { 名前, 中身の位置, 大きさ }
chunks :: View -> Int -> Int -> Array { id :: String, at :: Int, size :: Int }
chunks view from to = go from []
  where
  go p acc
    | p + 8 > to = acc
    | otherwise =
        let size = u32 view (p + 4)
        in if size < 0 || p + 8 + size > to then acc
           else go (p + 8 + size + size `mod` 2) (A.snoc acc { id: tag view p, at: p + 8, size })

-- | ファイルを SoundFont として開き、結果を k に渡す。
-- | 開けなければ Left (理由の名前: "notSf2" / "compressed" / "broken" / "unreadable")。
-- | 波形は後で少しずつ読むので、そのときに読めなかったら onReadError を呼ぶ
parse :: Blob -> Effect Unit -> (Either String Font -> Effect Unit) -> Effect Unit
parse file onReadError k = do
  cache <- newCache onReadError
  readLayout file (\layout -> k (build file layout cache)) (k <<< Left)

-- | 解析の本体: 必要な表をそろえ、波形・楽器・プリセットの順に読む。
-- |
-- | SF2 のファイルは、波形データ (sdta の smpl) と、それを組み合わせる 9 つの表 (pdta) からなる。ここで使う表のつながり:
-- |   phdr プリセット (音色。バンクと番号)  → pbag 区画 → pgen 指定 (どの楽器を使うか、値の差分)
-- |   inst 楽器                             → ibag 区画 → igen 指定 (どの波形を使うか、音域・エンベロープなど)
-- |   shdr 波形の見出し (smpl の中の位置・ループ・元の音程)
-- | phdr と inst は「自分の最初の区画の番号」だけを持ち、終わりは次の項目の最初の番号で分かる (区画と指定の関係も同じ)。
-- | 数字の 38・22・46・4 などは、規格で決まっている 1 項目のバイト数と、その中での位置。
-- |
-- | 途中で足りないものがあれば、そこで Left (理由) を返して終わる
-- |
-- | view は pdta の中身だけを指すので、その中の位置は 0 から始まる。楽器とプリセットは Lazy (初めて使うときに組み立てて、
-- | 結果を覚えておく)。音色の多いファイルでは鳴らし方が何万個にもなり、すべて組み立てると、開くのに時間がかかるため
build :: Blob -> Layout -> Cache -> Either String Font
build file { pdta: view, smplAt, smplFrames } buffers = do
  let
    pdta = chunks view 0 (byteLength view)
    -- 各表の最後の項目は終わりの目印なので、数に入れない
    table name width = case A.find (\c -> c.id == name) pdta of
      Just c | c.size >= width -> Right { at: c.at, count: c.size / width - 1 }
      _ -> Left "broken"
  phdr <- table "phdr" itemSize.phdr
  pbag <- table "pbag" itemSize.bag
  pgen <- table "pgen" itemSize.gen
  inst <- table "inst" itemSize.inst
  ibag <- table "ibag" itemSize.bag
  igen <- table "igen" itemSize.gen
  shdr <- table "shdr" itemSize.shdr
  -- 種類の 0x10 は圧縮した波形 (SF3)
  when (A.any (\i -> u16 view (shdr.at + i * itemSize.shdr + 44) / 16 `mod` 2 == 1) (rangeTo 0 shdr.count)) (Left "compressed")
  let
    samples = times shdr.count (readSample view shdr file smplAt)
    -- 楽器は、プリセットから番号で引く (同じ楽器を、いくつものプリセットが使う)。中身を読むのは、初めて使うとき
    instruments = times inst.count \i -> defer \_ ->
      let p = inst.at + i * itemSize.inst
      in splitGlobal param.sampleId (zones view ibag igen (u16 view (p + 20)) (u16 view (p + 20 + itemSize.inst)))
    -- プリセットの見出しは、+20 音色番号、+22 バンク、+24 最初の区画の番号 (終わりは、次の見出しの同じ場所)。
    -- 楽器の見出し (上) では、+20 が最初の区画の番号
    preset i =
      let
        p = phdr.at + i * itemSize.phdr
        ps = splitGlobal param.instrument (zones view pbag pgen (u16 view (p + 24)) (u16 view (p + 24 + itemSize.phdr)))
        -- プリセットの区画ごとに、指している楽器の区画をすべて重ねる
        regions _ = ps.locals >>= \pz -> case force <$> (Map.lookup param.instrument pz >>= A.index instruments) of
          Nothing -> []
          Just ins -> ins.locals # A.mapMaybe \iz ->
            -- Map.union は左が優先: 個別の指定 → 全体の指定 → 規格の既定値、の順に探すことになる
            region samples smplFrames (Map.union pz ps.global) (Map.union iz (Map.union ins.global defaults))
      in
        Tuple (presetKey (u16 view (p + 22)) (u16 view (p + 20))) (defer regions)
    presets = Map.fromFoldable (times phdr.count preset)
  if Map.isEmpty presets then Left "broken" else Right { presets, buffers, group: false }

-- | 波形の表 (shdr) の i 番目。1 項目は 46 バイトで、先頭の 20 バイト (名前) は使わない。
-- | 位置 (start など) は smpl の先頭から数えたサンプル数。key は元の音程 (MIDI の番号)、correction はそのずれ (セント)
readSample :: View -> Table -> Blob -> Number -> Int -> Sample
readSample view shdr file at i =
  let p = shdr.at + i * itemSize.shdr
  in
    { start: u32 view (p + 20), end: u32 view (p + 24), loopStart: u32 view (p + 28), loopEnd: u32 view (p + 32)
    , rate: u32 view (p + 36), key: u8 view (p + 40), correction: i8 view (p + 41)
    , file, at, whole: false, autoLoop: false
    }

-- | 区画 (bag) の番号 from〜to-1 の、それぞれの指定 (項目番号 → 値)。プリセット側と楽器側の両方に使う。
-- | bags の各項目は指定の表 gens の中の開始番号を持ち、次の項目の開始番号の手前までがその区画の指定。
-- | 壊れたファイルでも表の外を読まないように、番号は表の大きさまでに抑える
zones :: View -> Table -> Table -> Int -> Int -> Array Gens
zones view bags gens from to = times (max 0 (min to bags.count - from)) \i ->
  let
    first = u16 view (bags.at + (from + i) * itemSize.bag)
    next = u16 view (bags.at + (from + i + 1) * itemSize.bag)
  in
    foldl (\m j -> let p = gens.at + j * itemSize.gen in Map.insert (u16 view p) (amount (u16 view p) p) m)
      Map.empty (A.filter (_ < gens.count) (rangeTo first next))
  where
  -- 範囲と番号は符号なし、ほかは符号付き
  amount oper p =
    if oper == param.keyRange || oper == param.velRange || oper == param.instrument || oper == param.sampleId then u16 view (p + 2)
    else i16 view (p + 2)

-- | 区画を、全体の指定 (ほかの区画すべてに効く) と個別の指定に分ける。
-- | link は「指す先の番号」の項目で、プリセットなら楽器の番号、楽器なら波形の番号。
-- | link を持たない最初の区画が全体の指定。2 番目以降で link を持たないものは、鳴らすものが無いので捨てる
splitGlobal :: Int -> Array Gens -> { global :: Gens, locals :: Array Gens }
splitGlobal link zs = { global, locals: A.filter (Map.member link) zs }
  where
  global = case A.head zs of
    Just z | not (Map.member link z) -> z
    _ -> Map.empty

-- | プリセット側の指定 pg と楽器側の指定 ig を重ねて、1 つの鳴らし方 (どの音域・強さで、どの波形を、どう鳴らすか) にする。
-- | 楽器側が値そのもの (ig には既定値も入っている)、プリセット側はそれに足す差分、という規格の決まりに従う。
-- | 音域や強さの範囲が重ならないときと、波形の位置が正しくないとき (total は波形全体の長さ) は Nothing
region :: Array Sample -> Int -> Gens -> Gens -> Maybe Region
region samples total pg ig = do
  sample <- Map.lookup param.sampleId ig
  s <- A.index samples sample
  let
    -- 範囲は 2 つのバイト (下が最小、上が最大)。両方の指定の重なる所を使う。
    -- 指定が無いときの 0x7F00 は 0〜127 (すべての音域・強さ)、0xFF00 は 0〜255 (絞り込みなし) を表す
    range oper =
      let
        r = fromMaybe 0x7F00 (Map.lookup oper ig)
        q = fromMaybe 0xFF00 (Map.lookup oper pg)
      in
        { lo: max (r `mod` 256) (q `mod` 256), hi: min (r / 256) (q / 256) }
    keys = range param.keyRange
    vels = range param.velRange
    -- 足せる項目 (additive) だけに、プリセット側の値を足す。波形の位置や範囲などは足さない
    gens = foldl (\m oper -> maybe m (\v -> Map.insertWith (+) oper v m) (Map.lookup oper pg)) ig additive
  if keys.lo > keys.hi || vels.lo > vels.hi || s.end > total || s.start >= s.end || s.rate <= 0 then Nothing
  else Just { keyLo: keys.lo, keyHi: keys.hi, velLo: vels.lo, velHi: vels.hi, id: show sample, sample: s, gens }

-- | from 以上 to 未満の整数の配列
rangeTo :: Int -> Int -> Array Int
rangeTo from to = if to > from then A.range from (to - 1) else []

-- | 0 から n - 1 までの番号に f を当てはめた配列
times :: forall a. Int -> (Int -> a) -> Array a
times n f = map f (rangeTo 0 n)

-- ================================================================== 再生

-- | 全体の音量。FM 音源と聞こえる大きさが近くなるように決めた値
outputLevel :: Number
outputLevel = 1.0

-- | initialAttenuation に掛ける係数 (SoundFont を作る道具が前提にしている音源の動きに合わせる)
attenuationFactor :: Number
attenuationFactor = 0.4

-- | 同じボイスや同じ排他クラスの音を、次の音のために止めるときの時間 (秒)
cutSeconds :: Number
cutSeconds = 0.02

-- | 止める操作 (停止ボタンなど) で、最低でもかける消音の時間と、最長の時間 (秒)
minRelease :: Number
minRelease = 0.01

-- | 消音にかける時間の上限 (秒)
maxRelease :: Number
maxRelease = 20.0

-- | 再生を始める前に、曲の初めの何秒ぶんの波形がそろうのを待つか
leadSeconds :: Number
leadSeconds = 6.0

-- | 鳴らしている音 1 つと、離したときの消音の時間 (秒)
type Sounding = { voice :: Voice, release :: Number }

-- | 演奏の状態。font 使う SoundFont、live 画面の再生か (WAV の書き出しなら false)
type Player =
  { font :: Font
  -- 鳴っていて、まだ離していない音 (ボイス番号ごと)
  , held :: Ref.Ref (Map.Map Int (Array Sounding))
  -- 排他クラス (プリセットとの組) ごとの、最後に鳴らした音
  , exclusive :: Ref.Ref (Map.Map Int (Array Sounding))
  -- 停止のために覚えておく、予約した音と鳴っている音 (ボイス番号付き)。WAV 書き出しでは使わない
  , sounding :: Ref.Ref (Array { v :: Int, s :: Sounding })
  -- 波形を読み終えるのを待っている音 (play に渡されたまとまりごと。先頭のまとまりを読んでいる)
  , waiting :: Ref.Ref (Array (Array EngineEvent))
  , live :: Boolean
  }

-- | 何も鳴っていない演奏の状態を作る
newPlayer :: Font -> Boolean -> Effect Player
newPlayer font live = do
  held <- Ref.new Map.empty
  exclusive <- Ref.new Map.empty
  sounding <- Ref.new []
  waiting <- Ref.new []
  pure { font, held, exclusive, sounding, waiting, live }

-- | 鳴らすプリセットと鍵
type Target = { bank :: Int, program :: Int, key :: Int, drum :: Boolean }

-- | 音色番号と音程 → SoundFont のプリセットと鳴らすキー
target :: Int -> Int -> Target
target patch note
  | patch >= drumFirst =
      { bank: drumBank, program: 0, key: maybe note drumToGM (SCU.charAt (patch - drumFirst) Mml.drums), drum: true }
  | patch >= extFirst = { bank: 0, program: max 0 (fromMaybe 0 (map _.gm (A.index presetBank patch))), key: note, drum: false }
  | otherwise = { bank: 0, program: patch, key: note, drum: false }

-- | プリセットを探す。無ければ、同じバンクの 0 番、(メロディは) 一番番号の小さいプリセットで代える
regionsOf :: Font -> Int -> Int -> Boolean -> Array Region
regionsOf font bank program drum =
  case Map.lookup (presetKey bank program) font.presets of
    Just r -> force r
    Nothing -> case Map.lookup (presetKey bank 0) font.presets of
      Just r -> force r
      Nothing
        | drum -> []
        | otherwise -> maybe [] (force <<< _.value) (Map.findMin font.presets)

-- | 項目の値 (なければ 0)
gen :: Gens -> Int -> Int
gen g oper = fromMaybe 0 (Map.lookup oper g)

-- | タイムセント → 秒
seconds :: Int -> Number
seconds = ratioOf <<< Int.toNumber

-- | セント (1200 で 1 オクターブ) → 比。音程のほか、同じ単位で書かれた時間にも使う
ratioOf :: Number -> Number
ratioOf cents = pow 2.0 (cents / 1200.0)

-- | 減衰 (dB) → 振幅の比
amplitude :: Number -> Number
amplitude db = pow 10.0 (-db / 20.0)

-- | 波形 id の start〜end の部分。使う範囲をずらす指定があるときは、別の波形として扱う
-- | (key に、波形の番号と使う範囲を入れて見分ける)
sampleRef :: String -> Sample -> Int -> Int -> SampleRef
sampleRef id s start end =
  { key: id <> ":" <> show start <> ":" <> show end, file: s.file, at: s.at, start, frames: end - start, rate: sampleRateOf s, whole: s.whole }

-- | 音 1 つに使う鳴らし方: 鳴らすプリセットと鍵 (to) と、鍵と強さの範囲に合うもの (いくつか重なることもある)
matching :: Font -> EngineEvent -> { to :: Target, regions :: Array Region }
matching font ev = { to, regions: A.filter fits (regionsOf font to.bank to.program to.drum) }
  where
  to = target ev.patch ev.note
  vel = velocityOf ev
  fits r = to.key >= r.keyLo && to.key <= r.keyHi && vel >= r.velLo && vel <= r.velHi

-- | 音の強さ (1〜127)。鳴らし方を選ぶのに使う
velocityOf :: EngineEvent -> Int
velocityOf ev = clamp 1 127 (Int.round (ev.gain * 127.0))

-- | 鳴らす音 1 つと、それに使う波形 1 つ
type Use = { ev :: EngineEvent, key :: Int, id :: String, sample :: Sample, gens :: Gens }

-- | これらの音に使う鳴らし方 (使う順)
usesOf :: Font -> Array EngineEvent -> Array Use
usesOf font events = do
  -- 音色・高さ・強さが同じ音は、同じ波形を使うので 1 回だけ調べる
  ev <- distinct (\e -> (e.patch * 128 + e.note) * 128 + velocityOf e) (A.filter _.on events)
  let { to, regions } = matching font ev
  r <- regions
  pure { ev, key: to.key, id: r.id, sample: r.sample, gens: r.gens }

-- | 見出しを読む必要のある音声ファイル (SFZ のもの)
audioFiles :: Array Use -> Array Blob
audioFiles = map _.sample.file <<< A.filter _.sample.whole

-- | 読む波形 (最初に使う順、重複なし)。見出しを読んだ後に呼ぶ。
-- | 使う範囲は鳴らすときと同じ voiceOf で決めるので、ここで読んだものと、startRegion が探すものは必ず同じ key になる
samplesFor :: Array Use -> Effect (Array SampleRef)
samplesFor uses = distinct _.key <$> for uses \u -> do
  s <- resolve u.sample
  let v = voiceOf u.ev u.key s u.gens
  pure (sampleRef u.id s v.start v.end)

-- | f の値が同じものを、最初の 1 つだけ残す (並びは変えない)。
-- | A.nubBy は値で並べ替えて調べるので、曲全体の音 (何万個) でも速い
distinct :: forall a b. Ord b => (a -> b) -> Array a -> Array a
distinct f xs = A.mapWithIndex Tuple xs
  # A.nubBy (\(Tuple _ a) (Tuple _ b) -> compare (f a) (f b))
  # map \(Tuple _ a) -> a

-- | SFZ の波形の仮の値を、音声ファイルの見出しで補う (指定があるものは、指定を使う)
withHeader :: Header -> Sample -> Sample
withHeader h s = s
  { rate = h.rate
  , end = max 1 (if s.end > 0 then min h.frames s.end else h.frames)
  , loopStart = if noLoop then -1 else if s.loopStart >= 0 then s.loopStart else h.loopStart
  , loopEnd = if noLoop then -1 else if s.loopEnd >= 0 then s.loopEnd else h.loopEnd
  }
  where
  -- ループの指定がない波形は、ファイルにループが書かれているときだけ繰り返す
  noLoop = s.autoLoop && h.loopEnd <= 0

-- | 鳴らす前の形にした波形 (SF2 はそのまま。SFZ は、読んである見出しで補う)
resolve :: Sample -> Effect Sample
resolve s
  | s.whole = headerOf s.file <#> \h -> maybe s (\x -> withHeader x s) (toMaybe h)
  | otherwise = pure s

-- | 音を鳴らすのに要る波形がそろってから、続きを行う (そろっていれば、待たずにその場で)。
-- | SFZ は、要る音声ファイルの見出しを読んでから、中身を読む (使わないファイルは開かない)
prepare :: Font -> Array EngineEvent -> Effect Unit -> Effect Unit
prepare font events k = do
  let uses = usesOf font events
  readHeaders (audioFiles uses) do
    samples <- samplesFor uses
    loadSamples font.buffers samples k

-- | 曲の再生の準備: 初めの leadSeconds 秒の波形がそろったら続きを行い、残りは鳴らす順に裏で読んでおく。
-- | events の t は秒 (時刻順。再生を始める位置から)
prepareSong :: Font -> Array EngineEvent -> Effect Unit -> Effect Unit
prepareSong font events k = prepare font (A.takeWhile (\e -> e.t < from + leadSeconds) events) do
  -- 残りは、曲で使うファイルだけを、見出し → 中身の順に裏で読む (待たずに k へ進む)
  let uses = usesOf font events
  readHeaders (audioFiles uses) (samplesFor uses >>= prefetchSamples font.buffers)
  k
  where
  -- 途中からの再生では、最初の音の時刻から数える
  from = maybe 0.0 _.t (A.head events)

-- | 鳴らし方の指定 g と波形 s から、鍵 key を鳴らすための値をすべて決める (ここでは、まだ鳴らさない)。
-- | start・end は波形のうち使う範囲 (サンプルの番号)、release は離したときの消音の時間 (秒)、params はそのほかのつまみ。
-- | 規格の単位 (セント・0.1 dB・タイムセント) は、ここで秒・Hz・比に直す
-- |
-- | 音を出す操作を含まない計算だけの関数なので、値の決め方をここだけで追える (npm test もこの結果を確かめる)
voiceOf :: EngineEvent -> Int -> Sample -> Gens -> { start :: Int, end :: Int, release :: Number, params :: VoiceParams }
voiceOf ev key s g =
  let
    -- 位置をずらす指定 (細かい方と大まかな方の合計。サンプル数)
    offset fine coarse = gen g fine + gen g coarse * coarseStep
    -- 使う範囲。壊れた指定でも波形の外に出ず、少なくとも 1 サンプルは残るように抑える
    start = clamp s.start (s.end - 1) (s.start + offset param.startOffset param.startCoarse)
    end = clamp (start + 1) s.end (s.end + offset param.endOffset param.endCoarse)
    loopStart = s.loopStart + offset param.loopStartOffset param.loopStartCoarse
    loopEnd = s.loopEnd + offset param.loopEndOffset param.loopEndCoarse
    rate = sampleRateOf s
    -- ループの位置が使う範囲に収まっていないときは、ループさせずに鳴らす。
    -- 種類 (sampleModes) は、1 と 3 がループする
    loop = gen g param.sampleModes `mod` 2 == 1 && loopStart >= start && loopEnd <= end && loopEnd > loopStart
    -- 波形がそのままの高さになる鍵: 指定 → 波形の見出し → 中央のド の順に、使える値を探す
    root = if gen g param.rootKey >= 0 then gen g param.rootKey else if s.key <= maxNote then s.key else middleC
    -- その鍵からのずれ (セント)。scaleTuning は隣の鍵との間隔で、普通は 100
    cents = Int.toNumber ((key - root) * gen g param.scaleTuning + gen g param.coarseTune * 100 + gen g param.fineTune + s.correction)
    -- フィルタの高さ (8.176 Hz からのセント)
    fc = clamp minCutoff openCutoff (gen g param.filterFc)
    -- 高い音ほど短くする指定のある時間 (中央のドを基準に、1 鍵ごとに perKey の分だけ変える)
    keyScaled oper perKey = seconds (clamp noTime maxTime (gen g oper + (middleC - key) * gen g perKey))
    -- 音量の下げ幅と、サステインまでの下げ幅 (dB。指定は 0.1 dB 単位)
    attenuation = attenuationFactor * Int.toNumber (clamp 0 maxAttenuation (gen g param.attenuation)) / 10.0
    sustainDb = Int.toNumber (clamp 0 1000 (gen g param.sustain)) / 10.0
    -- 短すぎるとプツッと鳴り、長すぎると音がたまるので、範囲を決めておく
    release = clamp minRelease maxRelease (seconds (gen g param.release))
    -- エンベロープでフィルタを動かす幅 (セント。負なら閉じる向き)
    envCents = depth param.modEnvToFc
    -- モジュレーションの sustain は、最大からの下がり (0.1% 単位)。decay は全部下がりきるまでの時間
    modDrop = Int.toNumber (clamp 0 1000 (gen g param.modSustain)) / 1000.0
    -- 揺れや動きの深さの指定 (セント) を、範囲に収めて読む
    depth i = Int.toNumber (clamp (-maxDepth) maxDepth (gen g i))
    -- LFO でフィルタを揺らす幅 (セント)
    lfoCutoff = depth param.modLfoToFc
    -- カットオフが開いたままで、動かないときは、フィルタを通さない
    filtered = fc < openCutoff || envCents < 0.0 || lfoCutoff /= 0.0
    -- 8.176 Hz からのセント → Hz
    hertz c = centZeroHz * ratioOf (Int.toNumber c)
    -- 音量の揺れ (指定は 0.1 dB 単位)。大きくなりすぎないように ±24 dB までにする
    tremolo = Int.toNumber (clamp (-maxTremolo) maxTremolo (gen g param.modLfoToVolume)) / 10.0
    params =
      { speed: ratioOf cents
      , loop
      -- 作る波形は start から始まるので、ループの位置もそこから数え、秒に直す
      , loopStart: Int.toNumber (loopStart - start) / rate
      , loopEnd: Int.toNumber (loopEnd - start) / rate
      -- 指数で変わる指定には 0 が使えないので、無音でもごく小さい値にする
      , gain: max 1.0e-4 (ev.gain * outputLevel * amplitude attenuation)
      -- 音色の定位 (-500〜500) と、MML の定位 (0〜127、中央 64) を足す
      , pan: clamp (-1.0) 1.0 (Int.toNumber (gen g param.pan) / 500.0 + Int.toNumber (ev.pan - centerPan) / 63.0)
      , delay: seconds (gen g param.delay)
      , attack: seconds (gen g param.attack)
      , hold: keyScaled param.hold param.keyToHold
      -- 規格の decay は 100 dB 下がる時間なので、サステインの大きさまでの分にする
      , decay: max minDecay (keyScaled param.decay param.keyToDecay * sustainDb / 100.0)
      , sustain: amplitude sustainDb
      -- 0 は「フィルタを通さない」の印
      , cutoff: if filtered then hertz fc else 0.0
      -- 規格の Q は 0 で平ら、Web Audio の Q は -3.01 dB で平らなので、その分をずらす
      , q: Int.toNumber (gen g param.filterQ) / 10.0 - 3.01
      , envCents
      -- フィルタのエンベロープが落ち着く位置と、そこまでの時間 (下がりきる時間のうち、下がる割合の分)
      , envSustain: envCents * (1.0 - modDrop)
      , envDelay: seconds (gen g param.modDelay)
      , envAttack: seconds (gen g param.modAttack)
      , envHold: keyScaled param.modHold param.keyToModHold
      , envDecay: max minDecay (keyScaled param.modDecay param.keyToModDecay * modDrop)
      , vibDelay: seconds (gen g param.vibLfoDelay)
      , vibFreq: hertz (gen g param.vibLfoFreq)
      -- MML の m (ビブラートの深さ) は、SoundFont の標準の割り当て (モジュレーションホイール) と同じく、最大 ±50 セントを足す
      , vibPitch: depth param.vibLfoToPitch + Int.toNumber ev.modDepth / 127.0 * wheelVibrato
      , lfoDelay: seconds (gen g param.modLfoDelay)
      , lfoFreq: hertz (gen g param.modLfoFreq)
      , lfoPitch: depth param.modLfoToPitch
      , lfoCutoff
      , lfoVolume: tremolo
      }
    -- SFZ の繰り返す波形は、繰り返しの終わりより後ろが鳴らないので、そこまでしか読まない (置き場を節約して、読み直しを減らす)
    used = if s.whole && loop then loopEnd else end
  in
    { start, end: used, release, params }

-- | 1 つの鳴らし方を、時刻 t に始める (波形がないとき・読めなかったときは Nothing)。loops は繰り返して鳴り続けるか
startRegion :: forall ctx node. Font -> ctx -> node -> EngineEvent -> Int -> Region -> Number -> Effect (Maybe { s :: Sounding, loops :: Boolean })
startRegion font ctx out ev key r t = do
  s <- resolve r.sample
  let v = voiceOf ev key s r.gens
  -- SFZ は、ファイルを読むまでループの有無が決まらないので、実際に繰り返すかで見る
  let loops = if s.whole then v.params.loop else gen r.gens param.sampleModes `mod` 2 == 1
  -- 波形は prepare が読んでおいたもの
  found <- toMaybe <$> findSample font.buffers (sampleRef r.id s v.start v.end).key
  for found \buffer -> do
    voice <- startVoice ctx out buffer v.params t
    pure { s: { voice, release: v.release }, loops }

-- | 音を鳴らす。波形をまだ読んでいなければ、読み終えてから鳴らす (その分だけ遅れる)。
-- | 「離す」が「鳴らす」を追い越さないように、待っている音があれば、その後ろに並べて順に鳴らす。
-- |
-- | waiting の使い方: 渡された音のまとまりを後ろに足し、先頭のまとまりを鳴らし終えたら取り除く。
-- |   足す前に空だった → 動いている処理がないので、ここで next を始める
-- |   空でなかった     → 前のまとまりの next が、終わった後に続けて処理する
-- | 波形がそろっていれば prepare は待たないので、普段はこの中ですべて終わる。
-- |
-- | clock は今の時刻 (秒) を読む操作。待った後の時刻が要るので、値ではなく操作で受け取る
play :: forall ctx node. Player -> ctx -> node -> Effect Number -> (EngineEvent -> Number) -> Array EngineEvent -> Effect Unit
play player ctx out clock at events = do
  before <- Ref.read player.waiting
  Ref.write (A.snoc before events) player.waiting
  when (A.null before) next
  where
  -- 先頭のまとまりを用意して鳴らし、なくなるまで繰り返す
  next = Ref.read player.waiting >>= A.head >>> case _ of
    Nothing -> pure unit
    Just first -> prepare player.font first do
      -- 待っている間に止められた音は、列から除かれているので、読み直す
      queue <- Ref.read player.waiting
      Ref.write (A.drop 1 queue) player.waiting
      now <- clock
      for_ (A.head queue) (playNow player ctx out now at)
      next

-- | 音を鳴らす (波形は prepare でそろえておく)。now は今の時刻 (秒)、at はイベントの時刻 (秒) を返す関数 (過ぎていれば now にする)
playNow :: forall ctx node. Player -> ctx -> node -> Number -> (EngineEvent -> Number) -> Array EngineEvent -> Effect Unit
playNow player ctx out now at events = do
  -- 鳴り終わった音を忘れる
  when player.live do
    old <- Ref.read player.sounding
    kept <- A.filterA (\x -> (_ > now) <$> voiceEnd x.s.voice) old
    Ref.write kept player.sounding
  for_ events \ev -> do
    let t = max now (at ev)
    if ev.on then noteOn t ev else noteOff t ev.v
  where
  -- 鳴らす: 鍵と強さに合う鳴らし方 (いくつか重なることもある) を、すべて同時に始める
  noteOn t ev = do
    let
      { to, regions: matched } = matching player.font ev
      classes = A.nub (A.filter (_ /= 0) (map (\r -> gen r.gens param.exclusive) matched))
      classKey c = presetKey to.bank to.program * 128 + c
    -- 同じボイスで鳴っている音と、同じ排他クラスの音を止める
    noteCut t ev.v
    for_ classes \c -> do
      ex <- Ref.read player.exclusive
      for_ (fromMaybe [] (Map.lookup (classKey c) ex)) \s -> releaseVoice s.voice t cutSeconds
    started <- map A.catMaybes $ for matched \r ->
      map (map \x -> { s: x.s, loops: x.loops, cls: gen r.gens param.exclusive, oneShot: gen r.gens oneShotGen == 1 }) (startRegion player.font ctx (busOf out to.drum) ev to.key r t)
    -- ドラムは離す操作を無視して、波形の終わりまで鳴らす (ループする波形を除く)
    let held = map _.s (A.filter (\x -> x.loops || not (to.drum || x.oneShot)) started)
    Ref.modify_ (Map.insert ev.v held) player.held
    for_ classes \c ->
      Ref.modify_ (Map.insert (classKey c) (map _.s (A.filter (\x -> x.cls == c) started))) player.exclusive
    when player.live $ Ref.modify_ (_ <> map (\x -> { v: ev.v, s: x.s }) started) player.sounding
  -- 離す: 音色の指定した長さで消していく
  noteOff t v = do
    h <- Ref.read player.held
    for_ (fromMaybe [] (Map.lookup v h)) \s -> releaseVoice s.voice t s.release
    Ref.write (Map.delete v h) player.held
  -- 切る: 同じボイスの次の音のために、ごく短く消す
  noteCut t v = do
    h <- Ref.read player.held
    for_ (fromMaybe [] (Map.lookup v h)) \s -> releaseVoice s.voice t cutSeconds
    Ref.write (Map.delete v h) player.held

-- | WAV 書き出しで、予約を何秒ぶんずつ進めるか
renderStep :: Number
renderStep = 1.0

-- | 曲全体を OfflineAudioContext に描く (events の t は秒、時刻順)。最初に全部を予約すると、音の数だけノードができて遅いので、
-- | renderStep 秒ごとに止めながら、次の区間の音を足していく。波形も区間ごとに読む。
-- | 最初の区間の用意ができたら k を呼ぶ (そこで書き出しを始める)
render :: forall ctx node. Font -> ctx -> node -> Number -> Array EngineEvent -> Effect Unit -> Effect Unit
render font ctx out duration events k = do
  player <- newPlayer font false
  let
    -- 区間 i (i 番目の renderStep 秒) の音を予約する。0 番は 1 番の分もまとめる
    part i done = do
      let es = A.filter (\e -> e.t < Int.toNumber (i + 2) * renderStep && (i == 0 || e.t >= Int.toNumber (i + 1) * renderStep)) events
      prepare font es (playNow player ctx out 0.0 _.t es *> done)
  -- 途中で止める場所は、書き出しを始める前に決めておく決まりなので、先に登録してから、最初の区間を用意する
  onEachStep ctx renderStep (Int.ceil (duration / renderStep)) part
  part 0 k

-- | 指定したボイスの、予約した音を取り消し、鳴っている音を消音する (曲の停止)
stopVoices :: Player -> Number -> (Int -> Boolean) -> Effect Unit
stopVoices player now isTarget = do
  xs <- Ref.read player.sounding
  _ <- traverse stop (A.filter (\x -> isTarget x.v) xs)
  Ref.write (A.filter (\x -> not (isTarget x.v)) xs) player.sounding
  Ref.modify_ (Map.filterKeys (not <<< isTarget)) player.held
  -- 波形を待っている音も取り消す (中身だけを除き、空のまとまりは残す。
  -- 列から消すと、play が「動いている処理がない」と見なして、next を二重に始めてしまう)
  Ref.modify_ (map (A.filter (\e -> not (isTarget e.v)))) player.waiting
  where
  stop x =
    if voiceStart x.s.voice > now then killVoice x.s.voice
    else releaseVoice x.s.voice now x.s.release

-- | 全部の音をすぐに止める
panic :: Player -> Effect Unit
panic player = do
  xs <- Ref.read player.sounding
  for_ xs \x -> killVoice x.s.voice
  Ref.write [] player.sounding
  Ref.modify_ (map (const [])) player.waiting -- まとまりの数は変えない (stopVoices と同じ)
  Ref.write Map.empty player.held
  Ref.write Map.empty player.exclusive
