-- | 音色の型と定数、アルゴリズム (オペレータのつなぎ方)、プリセット音色バンク
-- |
-- |   @0〜@127   メロディ楽器 128 音色 (GM の並び順に準拠した 16 系統 × 8 音色)
-- |   @128〜@159 拡張音色 32 音色 (FM らしい音・チップチューンなど 4 系統 × 8 音色。gm は MIDI 書き出し時の楽器番号)
-- |   @160〜@177 ドラムキット 18 音色 (MML のリズムトラック R で B S H O C Y T M L P W K F G U N X Q として使う)
-- |
-- | 音色の値は src/Presets.json にある (並び順が音色番号)。tools/gen_data.mjs がビルドのときに確かめてまとめ、Presets.js が取り込む。
-- |
-- | 各オペレータ: AR(0-31) DR(0-31) SR(0-31) RR(0-15) SL(0-15) TL(0-127) KS(0-3) MUL(0-15) DT(-7〜7) AM WAVE
-- |   MUL 0 は 0.5 倍。TL は 1 段 0.75 dB の減衰。
-- |   WAVE: 0 サイン / 1 ハーフサイン / 2 絶対値サイン / 3 矩形 / 4 ノコギリ / 5 ノイズ
-- | ドラム音色は note (発音する音程) と pan (定位) を持つ。gm は拡張音色だけ (それ以外は -1)。
module Presets
  ( Op
  , Lfo
  , Pitch
  , Patch
  , presetBank
  , Drum
  , NamePattern
  , instruments
  , drumOf
  , drumKeys
  , extFirst
  , drumFirst
  , bankSize
  , familySize
  , offOp
  , opCount
  , algCount
  , Algorithm
  , algorithms
  , paramRanges
  , keyLayout
  , waveNoise
  , maxNote
  , maxPan
  , middleC
  , centerPan
  , defLfo
  , defPitch
  ) where

import Prelude

import Data.Array as A
import Data.Maybe (Maybe)
import Data.String as S
import Foreign.Object as O

-- | オペレータ 1 つの設定。
-- | ar・dr・sr・rr 立ち上がり・最初の減衰・その後の減衰・離した後の減衰の速さ (大きいほど速い)、
-- | sl DR から SR に移る音量、tl 全体の音量 (どちらも大きいほど小さい音)、ks 高い音ほどエンベロープを速くする度合い、
-- | mul 音程に対する周波数の倍率、dt わずかな音程のずれ、am LFO で音量を揺らすか、wave 波形の番号
type Op =
  { ar :: Int, dr :: Int, sr :: Int, rr :: Int, sl :: Int, tl :: Int, ks :: Int, mul :: Int, dt :: Int, am :: Boolean, wave :: Int }

-- | 音の揺れ。freq 速さ (Hz)、pmd 音程を揺らす深さ (セント)、amd 音量を揺らす深さ (dB)
type Lfo = { freq :: Number, pmd :: Number, amd :: Number }

-- | ピッチエンベロープ。start 鳴り始めのずれ (半音)、time 元の音程に戻る速さ (時定数、秒)
type Pitch = { start :: Number, time :: Number }

-- | 音色 1 つ。
-- | name 名前、alg オペレータのつなぎ方の番号、fb OP1 が自分を変調する強さ (0〜7)、lfo・pitch 音の揺れと鳴り始めの音程、
-- | ops オペレータ 4 つ、gm 拡張音色を MIDI に書き出すときの代わりの GM 番号 (なければ負の数)、
-- | note・pan ドラムを鳴らす音程と定位 (ドラムだけで使う)
type Patch =
  { name :: String
  , alg :: Int
  , fb :: Int
  , lfo :: Lfo
  , pitch :: Pitch
  , ops :: Array Op
  , gm :: Int
  , note :: Int
  , pan :: Int
  }

-- | 打楽器 1 つ。key リズムトラックと PC キーの文字、gm 書き出すときの GM のドラム番号、
-- | from この打楽器として読み込む GM のドラム番号、line 五線上の位置 (第 1 線が 0)、head 符頭の形 (Score.Editor.Base の drumHeadOf)
type Drum = { key :: String, gm :: Int, from :: Array Int, line :: Int, head :: String }

-- | 楽器の名前に合う正規表現と、GM の番号
type NamePattern = { pattern :: String, number :: Int }

-- | 楽器の対応表 (src/Instruments.json)。
-- | drums 打楽器 (並び順がドラム番号)、programsByName・drumsByName 番号の書かれていない MusicXML のための、名前から番号を決める表、
-- | soundFontByName SFZ・EXS のファイル名から割り当てる音色を決める表、
-- | drumsByPosition ドラム譜の位置 ("C5" など) と符頭の形から GM のドラム番号を決める表 (無いものは負の数)、
-- | dynamics 強弱記号とベロシティ
foreign import instruments ::
  { drums :: Array Drum
  , programsByName :: Array NamePattern
  , soundFontByName :: Array NamePattern
  , drumsByName :: Array NamePattern
  , drumsByPosition :: Array { at :: String, normal :: Int, cross :: Int }
  , dynamics :: Array { mark :: String, velocity :: Number }
  }

-- | 文字 (B, S, H …) の打楽器
drumOf :: String -> Maybe Drum
drumOf key = A.find (\d -> d.key == key) instruments.drums

-- | 打楽器の文字の並び (ドラム番号の順)。リズムトラックの文字と、PC キーで鳴らすときのキーになる
drumKeys :: String
drumKeys = S.joinWith "" (map _.key instruments.drums)

-- | 拡張音色 (GM 128 音の外に足した音色) の最初の番号
extFirst :: Int
extFirst = 128

-- | ドラム音色の最初の番号 (160〜177 の 18 種)
drumFirst :: Int
drumFirst = 160

-- | ドラム音色の数
drumCount :: Int
drumCount = A.length instruments.drums

-- | 音色バンクの大きさ (メロディ + 拡張 + ドラム)
bankSize :: Int
bankSize = drumFirst + drumCount

-- | 1 つの系統の音色の数 (音色番号 / familySize が系統の番号)
familySize :: Int
familySize = 8

-- | 1 音色のオペレータの数
opCount :: Int
opCount = 4

-- | アルゴリズム (オペレータのつなぎ方と、音色エディタの図での並べ方)。OP1〜OP4 は 0〜3 の番号。
-- | edges は変調する側 (from) と変調される側 (to)、carriers は音を出力するオペレータ (キャリア)、
-- | positions は図の中の、OP1 から順の位置 (列 x と行 y)
type Algorithm =
  { edges :: Array { from :: Int, to :: Int }
  , carriers :: Array Int
  , positions :: Array { x :: Number, y :: Number }
  }

-- | アルゴリズムの一覧 (音色の alg の番号の順)。値は src/Algorithms.json にある (そちらのオペレータの番号は 1〜4)。
-- | 音源の係数表 (Synth.Engine の routing) と、音色エディタの図 (App.PatchEditor) はここから作る。
-- | 音源は番号の順に計算するので、変調する側のほうが小さい番号になる (tools/gen_data.mjs が確かめる)
foreign import algorithms :: Array Algorithm

-- | 音色の値の範囲と刻み。キーは音色エディタの項目の名前 (App.Bank の ParamDef の key) と、つまみのない alg・wave。
-- | 値は src/Params.json にあり、つまみの範囲、読み込んだ音色の検査、プリセット音色の検査 (tools/gen_data.mjs) に使う
foreign import paramRanges :: O.Object { min :: Number, max :: Number, step :: Number }

-- | PC キーの割り当て (KeyboardEvent.code。値は src/Keys.json)。
-- | lower・upper 鍵盤の下段と上段 (低い音から半音ずつ)、noteNames 楽譜の音符入力で使うドからシ
foreign import keyLayout :: { lower :: Array String, upper :: Array String, noteNames :: Array String }

-- | アルゴリズムの数 (音源は番号を algCount - 1 でマスクするので、2 の累乗にする)
algCount :: Int
algCount = A.length algorithms

-- | ノイズ波形の番号 (UiText.json の names.waves の最後)
waveNoise :: Int
waveNoise = 5

-- | MIDI のノート番号の最大 (0〜127)
maxNote :: Int
maxNote = 127

-- | 定位の最大 (0 左端 〜 127 右端)
maxPan :: Int
maxPan = 127

-- | 中央の定位
centerPan :: Int
centerPan = 64

-- | 中央のド (o4 の c) のノート番号。ドラム以外の音色の note にも入れる
middleC :: Int
middleC = 60

-- | 鳴らさないオペレータ (TL を最大にして無音)
offOp :: Op
offOp = { ar: 31, dr: 0, sr: 0, rr: 15, sl: 0, tl: 127, ks: 0, mul: 1, dt: 0, am: false, wave: 0 }

-- | 既定の LFO (5 Hz、効果なし)
defLfo :: Lfo
defLfo = { freq: 5.0, pmd: 0.0, amd: 0.0 }

-- | 既定のピッチエンベロープ (なし)
defPitch :: Pitch
defPitch = { start: 0.0, time: 0.05 }

-- | 工場出荷時の音色バンク全体 (メロディ + 拡張 + ドラムの bankSize 個。値は src/Presets.json)
foreign import presetBank :: Array Patch
