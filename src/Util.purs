-- | 小さな補助関数と、画面の各部で共有するもの (音名・トラックの色・楽譜エディタとアプリ本体の窓口)
module Util where

import Prelude

import Data.Array as A
import Data.Char (toCharCode)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as N
import Data.String as S
import Effect (Effect)

-- | i 番目の文字コード (範囲外なら -1)
foreign import codeAt :: Int -> String -> Int
-- | JS の parseFloat (数でなければ NaN)。下の parseNum から使う
foreign import parseFloatImpl :: String -> Number
-- | JS の toFixed。引数は、桁数と数
foreign import toFixedImpl :: Int -> Number -> String
-- | 有限の数か (NaN と無限大は false)
foreign import isFiniteNum :: Number -> Boolean
-- | 安定ソート (数値のキー)
-- | 安定ソート (比較関数が負・0・正の数を返す)
foreign import sortWithImpl :: forall a. (a -> a -> Number) -> Array a -> Array a
-- | 値を JSON の文字列にする
foreign import jsonStringify :: forall a. a -> String
-- | 値を、字下げして読みやすくした JSON の文字列にする
foreign import jsonStringifyPretty :: forall a. a -> String
-- | 文字コードの配列 → 文字列
foreign import fromCharCodes :: Array Int -> String
-- | ブラウザの localStorage に、設定や編集中のものを保存するキーの一覧。
-- | 名前を変えると、使っている人の保存済みの値が読めなくなるので、書き方がそろっていなくても変えない
storageKeys
  :: { song :: String, bank :: String, oldBank :: String, polyLimit :: String, soundSource :: String, keepCopy :: String, sheetTitle :: String, sheetComposer :: String
     , playlist :: String, playlists :: String, openLists :: String, listsShown :: String, editorShown :: String, keyboardShown :: String, soundShown :: String, mmlShown :: String, eq :: String, volume :: String, reading :: String
     , rollFps :: String, rollHeight :: String, keyHint :: String -> String
     , keyLang :: String, partsOpen :: String, verticalMap :: String, scoreHeight :: String, mapTop :: String, midi :: String, unreadableSong :: String
     }
storageKeys =
  -- 再生: 編集中の曲 (MML)、音色バンク、同時発音数の上限、音源 ("fm" か "sf")、開いた SoundFont の写しを保存するか、楽譜に書く題名と作曲者名の表記
  { song: "fme.song.v1"
  , unreadableSong: "fme.song.unreadable" -- 読み込めなかった編集中の曲の写し (本文だけ)
  , bank: "fme.bank.v3" -- 形式を変えたら版数を上げて、古い保存と混ざらないようにする
  , oldBank: "fme.bank.v2" -- 拡張音色を入れる前の形式の保存
  , polyLimit: "fmPolyLimit"
  , soundSource: "fm.soundSource"
  , keepCopy: "fm.keepSoundFontCopy"
  , sheetTitle: "fmsynth.sheetTitle"
  , sheetComposer: "fmsynth.sheetComposer"
  -- 曲選択: 作業中の曲リスト、名前を付けて保存した曲リスト、再生パネルで開いているリスト、リスト一覧の開閉、読みの表示
  , playlist: "fmPlaylist"
  , playlists: "fmPlaylists"
  , openLists: "fmOpenLists"
  , listsShown: "fmListsShown"
  , editorShown: "fme.editorShown" -- 音色編集の欄を開いているか
  , keyboardShown: "fme.keyboardShown" -- 鍵盤の欄を開いているか
  , mmlShown: "fme.mmlShown" -- MML の欄を開いているか
  , soundShown: "fme.soundShown" -- 波形・スペクトラム・イコライザーの欄を開いているか
  , volume: "fme.volume" -- 音量 (0〜200%)
  , eq: "fme.eq" -- イコライザーの値 (帯の順に、コンマで区切る)
  , reading: "fmShowYomi"
  -- 鍵盤: ピアノロールの fps と高さ、キー表示の入切 (row は "upper" か "lower")
  , rollFps: "fm.rollFps"
  , rollHeight: "fm.rollHeight"
  , keyHint: \row -> "fmKbdHint_" <> row
  -- 楽譜: 調の名前の言語、パートの一覧の開閉、右の小地図の表示
  , keyLang: "fmKeyLang"
  -- 鍵盤: MIDI 鍵盤をつないだことがあるか
  , midi: "fm.midi"
  , partsOpen: "fmPartsOpen"
  , verticalMap: "fmVMap"
  , scoreHeight: "fme.scoreHeight" -- 楽譜の表示の高さ (px)
  , mapTop: "fme.mapTop" -- 曲全体の小地図を楽譜の上に置くか
  }

-- | 最後の 1 回の結果を覚えておく関数にする (同じ文字列なら計算し直さない)
foreign import memoLast :: forall b. (String -> b) -> String -> b
-- | 配列ごとに結果を覚えておく関数にする (中身を比べず、同じ配列かどうかで見分ける)。
-- | どちらも、引数を付けずに定義した値に使う (f = memoArray \\xs -> … 。引数を付けると、呼ぶたびに空から始まる)
foreign import memoArray :: forall a b. (Array a -> b) -> Array a -> b
-- | css/style.css の :root で定義した変数の値 (例: cssVar "--accent")。canvas に描く色はここから読む
foreign import cssVar :: String -> String

-- | 文字列 → 数 (JS の parseFloat。数でなければ Nothing)
parseNum :: String -> Maybe Number
parseNum s = let x = parseFloatImpl s in if isFiniteNum x then Just x else Nothing

-- | 小数 n 桁の文字列にする (JS の toFixed)
toFixed :: Int -> Number -> String
toFixed = toFixedImpl


-- | 整数 x を lo〜hi の範囲に収める (clampI lo hi x)
clampI :: Int -> Int -> Int -> Int
clampI lo hi x = max lo (min hi x)

-- | 小数 x を lo〜hi の範囲に収める (clampN lo hi x)
clampN :: Number -> Number -> Number -> Number
clampN lo hi x = max lo (min hi x)

-- | JS の x | 0 (小数点以下切り捨て、範囲外は 0)
truncI :: Number -> Int
truncI x = fromMaybe 0 (Int.fromNumber (if x < 0.0 then N.ceil x else N.floor x))

-- | 整数 → 小数
toN :: Int -> Number
toN = Int.toNumber

-- | 小数があれば最大 3 桁、なければ整数で
fmtNum :: Number -> String
fmtNum x =
  let r = N.round (x * 1000.0) / 1000.0
  in if r == N.floor r then show (truncI r) else trimZ (toFixed 3 r)

-- | 小数の末尾の余分な 0 を除く (1.500 → 1.5)
foreign import trimZ :: String -> String

-- | 割り算の余り (常に 0 以上)
modP :: Int -> Int -> Int
modP a m = ((a `mod` m) + m) `mod` m

-- | 切り捨ての割り算 (負の数も小さい方へ)
divF :: Int -> Int -> Int
divF a b = Int.floor (toN a / toN b)

-- | 配列の i 番目 (範囲外は既定値)
at :: forall a. a -> Int -> Array a -> a
at d i xs = fromMaybe d (A.index xs i)

-- | JS の String(x) と同じ書き方
foreign import numStr :: Number -> String

-- | 文字列を UTF-8 のバイト列にする
foreign import utf8Bytes :: String -> Array Int

-- | 自動保存した曲 ({ text, dirty } の JSON) を読む。壊れていれば ok: false
foreign import readSavedSong :: String -> { ok :: Boolean, text :: String, dirty :: Boolean }

-- ================================================================== 画面の各部で共有するもの

-- | 1 オクターブの音名 (C, C#, D …)
noteNames :: Array String
noteNames = [ "C", "C#", "D", "D#", "E", "F", "F#", "G", "G#", "A", "A#", "B" ]

-- | MIDI のノート番号 → 音名とオクターブ (60 → "C4")
noteName :: Int -> String
noteName n = at "" (n `mod` 12) noteNames <> show (Int.floor (Int.toNumber n / 12.0) - 1)

-- | トラック名ごとの色。A, B, … Z, A2, … の順の番号から色相をずらして決める
-- | (鮮やかさ・明るさと、リズム R の色は css/style.css の --part-*)
trackColor :: String -> String
trackColor name
  | name == "R" = cssVar "--part-rhythm"
  | otherwise =
      let
        n = (codeAt 0 name - toCharCode 'A') + 26 * fromMaybe 0 (Int.fromString (S.drop 1 name))
        lightness = cssVar (if n `mod` 16 < 8 then "--part-lightness" else "--part-lightness-alt")
      in
        "hsl(" <> show ((n * 47 + 175) `mod` 360) <> " " <> cssVar "--part-saturation" <> " " <> lightness <> ")"

-- | PC・マウスで押さえている鍵の色 (パートの色と区別するオレンジ)
kbdColor :: String
kbdColor = cssVar "--kbd-press"

-- | アプリ本体が楽譜エディタに渡す窓口
type AppApi =
  { getMML :: Effect String
  -- | 楽譜エディタで編集した結果を MML 欄に書き戻す (再生中なら止める)
  , setMML :: String -> Effect Unit
  -- | 曲の途中 (秒) から再生
  , play :: Number -> Effect Unit
  , stop :: Effect Unit
  , isPlaying :: Effect Boolean
  -- | 再生中なら曲の中の位置 (秒、ループ分は折り返す)
  , songTime :: Effect (Maybe Number)
  -- | 試聴: patch note ms pan
  , previewNote :: Int -> Int -> Int -> Int -> Effect Unit
  -- | 試聴: ドラム番号 ms
  , previewDrum :: Int -> Int -> Effect Unit
  , patchName :: Int -> Effect String
  -- | サンプル曲・ファイルを読み込んだとき
  , onSongLoaded :: Effect Unit -> Effect Unit
  -- | 画面の更新のたびに (動いている間は毎フレーム) 呼ぶ処理を登録する
  , onFrame :: Effect Unit -> Effect Unit
  -- | MIDI 鍵盤の打鍵を受け取る処理を登録する (ノート番号、ほかの鍵を押さえているか)。楽譜に入れたら true
  , onMidiNote :: (Int -> Boolean -> Effect Boolean) -> Effect Unit
  }

-- | 曲の長さの表示: 秒 → 「3:05」。1 時間以上なら「1:02:03」。0 (長さが分からない曲や空の曲) は何も出さない
-- | (再生位置の表示は 1/10 秒まで出す fmtTime。こちらは一覧用なので、秒までにする)
fmtLength :: Int -> String
fmtLength seconds =
  if seconds <= 0 then ""
  else if hours > 0 then show hours <> ":" <> two minutes <> ":" <> two rest
  else show minutes <> ":" <> two rest
  where
  hours = seconds / 3600
  minutes = (seconds / 60) `mod` 60 -- `mod` は / より先に計算されるので、かっこが要る
  rest = seconds `mod` 60
  -- 2 桁にそろえる
  two n = if n < 10 then "0" <> show n else show n

-- | 画面の鍵盤の範囲 (MIDI ノート番号。36 = C2 から 96 = C7)。ピアノロールも同じ範囲を使う
kbdLow :: Int
kbdLow = 36

-- | 画面の鍵盤の最高音 (96 = C7)
kbdHigh :: Int
kbdHigh = 96

-- | ノート番号が黒鍵か (C から数えて 1, 3, 6, 8, 10 番目)
isBlack :: Int -> Boolean
isBlack n = A.elem (n `mod` 12) [ 1, 3, 6, 8, 10 ]

-- | 黒鍵の形: 左端を白鍵の境目から左へずらす量と、幅 (どちらも白鍵の幅に対する比)。画面の鍵盤とピアノロールで共通
blackKeyShift :: Number
blackKeyShift = 0.32

-- | 黒鍵の幅
blackKeyWidth :: Number
blackKeyWidth = 0.64
