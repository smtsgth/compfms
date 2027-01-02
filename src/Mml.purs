-- | MML (Music Macro Language) パーサ
-- |
-- | 書式: 行頭にトラック名 + 空白 + MML。同じトラック名の行は連結される。
-- |       トラック名は大文字 1 文字 + 数字 (省略可)。例: A, B, Q, A2, C10。R だけはリズムトラック。
-- |       メロディのトラックは 64 個まで。ボイスは最初に出てきた順に、トラックの最大同時発音数 (和音の音数) ぶん割り当てる。
-- |       ';' 以降はコメント。トラック名のない行は直前のトラック (最初なら A) の続き。
-- |       '#' で始まる行は無視される (楽譜エディタ用の "#meter 3/4" などの指定に使う)。
-- |
-- | リズムトラック R: 大文字 1 文字がドラム 1 種類。並べて書くと同時に鳴る (例 "BH8 H8 SH8 H8")
-- |   B バスドラム / S スネア / H クローズハイハット / O オープンハイハット / C クラッシュ / Y ライド
-- |   T ハイタム / M ミッドタム / L ロータム / P クラップ / W リムショット / K カウベル
-- |   F フロアタム / G ハイコンガ / U ローコンガ / N タンバリン / X シェイカー / Q クラベス
-- |   H と O は同じボイスなので、クローズがオープンの余韻を止める。
-- |
-- | 和音: 'ceg'4 のように ' で囲んだ音を同時に鳴らす。中の > < o はその和音の中だけで有効。
-- |   'ceg'4&8 や 'ceg'4&'ceg'8 でタイ。
module Mml
  ( Note
  , Track
  , Section
  , Event
  , Tempo
  , TempoSeg
  , Song
  , compile
  , tpq
  , whole
  , defaultBpm
  , clampBpm
  , defaultVol
  , maxVol
  , volStepDb
  , defaultQ
  , minQ
  , qDivisions
  , defaultOctave
  , maxOctave
  , noteOfC
  , noteValues
  , makeTempoMap
  , secPerTick
  , drums
  , drumChar
  , maxTracks
  , melodicVoices
  , toSecWith
  , drumIndex
  ) where

import Prelude

import Control.Monad.ST (ST, foreach, run, while)
import Data.Array as A
import Data.Array.ST as STA
import Data.Char (toCharCode)
import Data.Either (Either(..))
import Data.Foldable (foldl, for_, null)
import Data.Int as Int
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Traversable (mapAccumL)
import Data.Number (pow)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (match, split, replace, test) as Re
import Data.String.Regex.Flags (noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Control.Monad.ST.Ref (STRef)
import Control.Monad.ST.Ref as Ref
import Data.Array.NonEmpty as NEA
import Data.Tuple (Tuple(..))
import Data.Tuple.Nested ((/\))
import Presets (centerPan, drumKeys, maxNote, maxPan)
import Synth.Types as Types
import Util (clampI, clampN, codeAt, fromCharCodes, memoLast, parseNum, sortWithImpl, truncI, toN)
import UiText as Txt

-- | 1 四分音符あたりのティック数 (時間の最小単位)。48 なら 32 分音符 = 6 ティック、3 連符も割り切れる
tpq :: Int
tpq = 48

-- | 全音符の長さ (ティック)
whole :: Number
whole = toN (tpq * 4)

-- | トラック (パート) の最大数。これを超える分は無視してエラーにする
maxTracks :: Int
maxTracks = 64

-- | メロディ用のボイス 0〜223 (和音の分も含む)。ボイス全体の割り当ては Synth.Types
melodicVoices :: Int
melodicVoices = Types.melodicVoices

-- ------------------------------------------------------------------ 指定の既定値と範囲
-- 楽譜モデル・楽譜エディタ・MIDI の読み書きも、同じ値を使う

-- | テンポ t の指定がないときの BPM と、指定できる範囲
defaultBpm :: Number
defaultBpm = 120.0

-- | 指定できるテンポの下限
minBpm :: Number
minBpm = 20.0

-- | 指定できるテンポの上限
maxBpm :: Number
maxBpm = 400.0

-- | テンポを指定できる範囲に収める
clampBpm :: Number -> Number
clampBpm = clampN minBpm maxBpm

-- | 音量 v は 0〜maxVol。1 段は volStepDb (dB)
defaultVol :: Int
defaultVol = 12

-- | 音量 v の最大値。このとき振幅が 1.0
maxVol :: Int
maxVol = 15

-- | 音量 v を 1 下げるごとに小さくなる量 (dB)
volStepDb :: Number
volStepDb = 2.0

-- | ビブラートの深さ m は 0〜maxModDepth (MIDI のモジュレーション CC1 と同じ)。最大で ±modCents セント揺れる
maxModDepth :: Int
maxModDepth = 127

-- | ゲート q は minQ〜qDivisions。音長の q / qDivisions だけ鳴らす
defaultQ :: Number
defaultQ = 7.0

-- | ゲート q の最小値
minQ :: Number
minQ = 1.0

-- | ゲート q の分母で、最大値でもある (q8 なら切れ目なし)
qDivisions :: Number
qDivisions = 8.0

-- | オクターブ o は 0〜maxOctave
defaultOctave :: Int
defaultOctave = 4

-- | オクターブ o の最大値
maxOctave :: Int
maxOctave = 8

-- | オクターブ o の c の MIDI ノート番号 (o4 の c が中央のド 60)
noteOfC :: Int -> Int
noteOfC o = (o + 1) * 12

-- | 長さを省いたとき (l の指定がないとき) の音長。4 分音符
defaultLen :: Number
defaultLen = whole / 4.0

-- | 音符の種類 (全音符〜64 分音符)
noteValues :: Array Int
noteValues = [ 1, 2, 4, 8, 16, 32, 64 ]

-- | 1 トラックで記録するエラーの数の上限
maxErrorsPerTrack :: Int
maxErrorsPerTrack = 5

-- | リズムトラックの文字の並び ("BSHOCYTMLPWKFGUNXQ")。文字の位置がドラム番号 (0〜17) になる。
-- | どの文字がどの打楽器かは src/Instruments.json の "drums"、画面に出す名前は src/UiText.json の names.drums にある
drums :: String
drums = drumKeys

-- | ドラム番号 → リズムトラックの文字 (B, S, H …)
drumChar :: Int -> String
drumChar d = SCU.slice d (d + 1) drums

-- | ドラム用のボイスの先頭 (メロディ用の後ろ)
drumVoiceBase :: Int
drumVoiceBase = melodicVoices

-- | ドラムの番号 (drums の何番目か) → ボイス。H (クローズハイハット) と O (オープン) は同じボイスにするので、
-- | O から後ろは 1 つ詰める
drumVoice :: Int -> Int
drumVoice k
  | k < 0 || k >= SCU.length drums = 0
  | k >= drumIndex 'O' = k - 1
  | otherwise = k

-- | 文字 → ドラム番号 (無ければ -1)
drumIndex :: Char -> Int
drumIndex c = fromMaybe (-1) (SCU.indexOf (S.Pattern (SCU.singleton c)) drums)

-- | 繰り返し ([ ] と :) を展開した後の最大文字数。入れ子の繰り返しで巨大になって固まるのを防ぐ
maxExpanded :: Int
maxExpanded = 2000000

-- | 1 つの和音に書ける音の最大数
maxChord :: Int
maxChord = 16

-- | リズムトラックの名前 (パート名 R)
rhythmName :: String
rhythmName = "R"

-- | 音量 v → 振幅。maxVol が 1.0 で、1 段下がるごとに volStepDb 小さくする
volToGain :: Int -> Number
volToGain v = if v <= 0 then 0.0 else pow 10.0 ((-(toN (maxVol - v)) * volStepDb) / 20.0)

-- | 音符。ドラムは drum >= 0 (note は -1)、メロディは drum = -1
type Note =
  { tick :: Number
  , gate :: Number
  , len :: Number
  , note :: Int
  , drum :: Int
  , gain :: Number
  , vol :: Int
  , patch :: Int
  , pan :: Int
  , modDepth :: Int
  , legato :: Boolean
  , lane :: Int
  }

-- | 1 つのトラックを読んだ結果。
-- | name トラック名、rhythm リズムトラックか、notes 音符 (ティック単位)、endTick トラックの終わり、
-- | lanes 使うボイスの数 (最大の同時発音数)、voice 最初のボイスの番号 (リズムは -1。ドラムごとに決まったボイスを使う)
type Track =
  { name :: String
  , rhythm :: Boolean
  , notes :: Array Note
  , endTick :: Number
  , lanes :: Int
  , voice :: Int
  }

-- | 時刻 (秒) 順に並んだイベント。on = false ならノートオフ
type Event =
  { time :: Number
  , on :: Boolean
  , v :: Int
  , note :: Int
  , drum :: Int
  , gain :: Number
  , pan :: Int
  , patch :: Int
  , modDepth :: Int
  , track :: String
  }

-- | テンポの指定。tick からの速さが bpm (1 分あたりの 4 分音符の数)
type Tempo = { tick :: Number, bpm :: Number }

-- | テンポが一定の区間。tick 区間の始まり、sec その時刻 (秒)、spt 1 ティックの長さ (秒)、bpm 速さ。
-- | ティックを秒に直すときは、入っている区間を探して sec + (ティック - tick) × spt とする
type TempoSeg = { tick :: Number, sec :: Number, spt :: Number, bpm :: Number }

-- | 曲の区切り (楽章など)。tick から後は、拍子 num/den、調号 key (♯ の数。♭ は負)。name は区切りの名前
type Section = { tick :: Number, num :: Int, den :: Int, key :: Int, name :: String }

-- | "#section 384 3/4 -1 第 2 楽章" の行 (始まりの位置は 4 分音符の数) を、位置の順に読む。
-- | 音には影響しない ('#' の行は本文として読まない)。書き方が違う行は無視する
sectionsOf :: String -> Array Section
sectionsOf text = sortWithImpl (\a b -> a.tick - b.tick) (A.mapMaybe one (S.split (S.Pattern "\n") text))
  where
  one line = do
    m <- Re.match (Re.unsafeRegex "^\\s*#section\\s+([0-9.]+)\\s+(\\d+)/(\\d+)\\s+([+-]?\\d+)\\s*(.*?)\\s*$" Re.noFlags) line
    let at i = join (NEA.index m i)
    beats <- at 1 >>= parseNum
    num <- at 2 >>= Int.fromString
    den <- at 3 >>= Int.fromString
    key <- at 4 >>= \s -> Int.fromString (if S.take 1 s == "+" then S.drop 1 s else s)
    if beats <= 0.0 || num < 1 || num > 32 || not (A.elem den [ 1, 2, 4, 8, 16 ]) || key < -7 || key > 7 then Nothing
    else Just { tick: beats * toN tpq, num, den, key, name: fromMaybe "" (at 5) }

-- | MML を読んだ結果。
-- | tracks トラックごとの音符、events 全トラックの発音・消音 (時刻順)、duration 曲の長さ (秒)、bpm 最初のテンポ、
-- | errors 見つかったエラーの文、tempos テンポの指定、endTick 曲の終わり (ティック)、segs テンポの区間 (ティックと秒の変換用)
type Song =
  { sections :: Array Section
  , tracks :: Array Track
  , events :: Array Event
  , duration :: Number
  , bpm :: Number
  , errors :: Array String
  , tempos :: Array Tempo
  , endTick :: Number
  , segs :: Array TempoSeg
  }

-- 文字コード。MML は 1 文字ずつ数値で調べるので、調べる文字に名前を付けてある (空白は全角などを含む)
cSpace :: Int
cSpace = toCharCode ' '
-- | 空白として読み飛ばす文字: タブ、改行、復帰、垂直タブ、改ページ、改行しない空白 (U+00A0)、全角の空白 (U+3000)
cTab :: Int
cTab = toCharCode '\t'
-- | 改行 (LF)
cLF :: Int
cLF = toCharCode '\n'
-- | 復帰 (CR。Windows の改行は CR と LF の 2 文字)
cCR :: Int
cCR = toCharCode '\r'
-- | 垂直タブ
cVTab :: Int
cVTab = toCharCode '\x0B'
-- | 改ページ
cFF :: Int
cFF = toCharCode '\x0C'
-- | 改行しない空白 (U+00A0)。Web ページから写した文字に混ざることがある
cNbsp :: Int
cNbsp = toCharCode '\xA0'
-- | 全角の空白 (U+3000)
cIdeoSpace :: Int
cIdeoSpace = toCharCode '\x3000'
-- | 小節の区切り (読みやすくするためのもので、読み飛ばす)
cBar :: Int
cBar = toCharCode '|'
-- | タイ・スラー
cAmp :: Int
cAmp = toCharCode '&'
-- | 長さを足す (c4^8)
cHat :: Int
cHat = toCharCode '^'
-- | ティック数での長さの指定 (c%36)
cPct :: Int
cPct = toCharCode '%'
-- | 付点
cDot :: Int
cDot = toCharCode '.'
-- | ♯ (+ も # も同じ)
cPlus :: Int
cPlus = toCharCode '+'
-- | ♭
cMinus :: Int
cMinus = toCharCode '-'
-- | ♯ (+ と同じ意味)
cSharp :: Int
cSharp = toCharCode '#'
-- | 和音の始まりと終わり
cQuote :: Int
cQuote = toCharCode '\''
-- | 繰り返しの始まり
cLBr :: Int
cLBr = toCharCode '['
-- | 繰り返しの終わり (後ろに回数)
cRBr :: Int
cRBr = toCharCode ']'
-- | 繰り返しの最後の回に、ここで抜ける
cColon :: Int
cColon = toCharCode ':'
-- | オクターブを 1 つ上げる
cGt :: Int
cGt = toCharCode '>'
-- | オクターブを 1 つ下げる
cLt :: Int
cLt = toCharCode '<'
-- | 音量を下げる
cLParen :: Int
cLParen = toCharCode '('
-- | 音量を上げる
cRParen :: Int
cRParen = toCharCode ')'
-- | 音色番号
cAt :: Int
cAt = toCharCode '@'
-- | ここから cUpperZ までは、数字と英大文字の範囲を調べるための両端
c0 :: Int
c0 = toCharCode '0'
-- | 数字の終わり
c9 :: Int
c9 = toCharCode '9'
-- | 英大文字 (リズムトラックの打楽器とトラック名) の範囲
cUpperA :: Int
cUpperA = toCharCode 'A'
-- | 英大文字の範囲の終わり
cUpperZ :: Int
cUpperZ = toCharCode 'Z'
-- | ここから cG までが音名 (b は「シ」)
cA :: Int
cA = toCharCode 'a'
-- | シ
cB :: Int
cB = toCharCode 'b'
-- | ド
cC :: Int
cC = toCharCode 'c'
-- | レ
cD :: Int
cD = toCharCode 'd'
-- | ミ
cE :: Int
cE = toCharCode 'e'
-- | ファ
cF :: Int
cF = toCharCode 'f'
-- | ソ
cG :: Int
cG = toCharCode 'g'
-- | 移調
cK :: Int
cK = toCharCode 'k'
-- | 長さを省いたときの音長
cL :: Int
cL = toCharCode 'l'
-- | ビブラートの深さ
cM :: Int
cM = toCharCode 'm'
-- | オクターブ
cO :: Int
cO = toCharCode 'o'
-- | 定位
cP :: Int
cP = toCharCode 'p'
-- | ゲート (音を切る割合)
cQ :: Int
cQ = toCharCode 'q'
-- | 休符
cR :: Int
cR = toCharCode 'r'
-- | テンポ
cT :: Int
cT = toCharCode 't'
-- | 音量
cV :: Int
cV = toCharCode 'v'

-- | 文字コードが数字 (0〜9) か
isDigit :: Int -> Boolean
isDigit c = c >= c0 && c <= c9

-- | 文字コードが空白か (半角・全角スペース、タブ、改行などを含む)
isWs :: Int -> Boolean
isWs c = c == cSpace || c == cTab || c == cLF || c == cCR || c == cVTab || c == cFF || c == cNbsp || c == cIdeoSpace

-- | 文字コードが英大文字か
isUpper :: Int -> Boolean
isUpper c = c >= cUpperA && c <= cUpperZ

-- | 英大文字なら小文字にする (MML の音名・コマンドは大文字小文字を区別しない)
lower :: Int -> Int
lower c = if isUpper c then c + (cA - cUpperA) else c

-- | c d e f g a b の半音 (それ以外は -1)
noteOff :: Int -> Int
noteOff c
  | c == cC = 0
  | c == cD = 2
  | c == cE = 4
  | c == cF = 5
  | c == cG = 7
  | c == cA = 9
  | c == cB = 11
  | otherwise = -1

-- | 文字コード → 1 文字の文字列 (負なら空)
chr :: Int -> String
chr c = if c < 0 then "" else fromCharCodes [ c ]

-- | トラックごとに MML を集める (出てきた順)
splitTracks :: String -> { names :: Array String, srcs :: Array String, errors :: Array String }
splitTracks text = run do
  names <- STA.new
  srcs <- STA.new
  errors <- STA.new
  lastRef <- Ref.new Nothing
  let
    lines = Re.split (Re.unsafeRegex "\\r?\\n" Re.noFlags) text
    -- ; から後ろはコメント。# か // で始まる行は、曲の情報などの行なので読み飛ばす
    reComment = Re.unsafeRegex ";.*$" Re.noFlags
    reSkip = Re.unsafeRegex "^\\s*(#|\\/\\/)" Re.noFlags
    -- 行の先頭の「A 」「B1 」のような名前。名前のない行は、前の行の続きとみなす
    reHead = Re.unsafeRegex "^\\s*([A-Z]\\d*)(?:\\s+|$)(.*)$" Re.noFlags
  -- 行が 1 万を超える MML もある。for_ は行の数だけ呼び出しが深くなってスタックがあふれるので、foreach (繰り返し) を使う
  foreach (A.mapWithIndex (\i l -> { i, l }) lines) \{ i: li, l: raw } -> do
    let line = Re.replace reComment "" raw
    if S.trim line == "" || Re.test reSkip line then pure unit
    else do
      lastName <- Ref.read lastRef
      let
        -- nb 行頭の「A 」などから読んだトラック名と、残りの部分。名前がない行は、直前のトラックの続き (最初の行なら A)
        nb = case Re.match reHead line of
          Just m | Just (Just n) <- NEA.index m 1 -> { name: n, body: fromMaybe "" (join (NEA.index m 2)) }
          _ -> { name: fromMaybe "A" lastName, body: line }
      ns <- STA.freeze names
      -- 同じ名前の行は 1 本につなげる。間に空白を入れて、行をまたいで命令がくっつかないようにする
      case A.elemIndex nb.name ns of
        Just k -> do
          ss <- STA.freeze srcs
          _ <- STA.poke k (fromMaybe "" (A.index ss k) <> " " <> nb.body) srcs
          void $ Ref.write (Just nb.name) lastRef
        -- 初めての名前なら、トラックを加える。多すぎるトラックは、知らせて読み飛ばす (ドラムの R は数に入れない)
        Nothing ->
          if nb.name /= rhythmName && A.length (A.filter (_ /= rhythmName) ns) >= maxTracks then
            void $ STA.push (Txt.mml.tooManyTracks { line: show (li + 1), max: show maxTracks, name: nb.name }) errors
          else do
            _ <- STA.push nb.name names
            _ <- STA.push (" " <> nb.body) srcs
            void $ Ref.write (Just nb.name) lastRef
  n <- STA.freeze names
  s <- STA.freeze srcs
  e <- STA.freeze errors
  pure { names: n, srcs: s, errors: e }

-- | [ ... ]n のループを展開する。':' は最終回にそこで抜ける。
-- | out は展開した文字列 (大きすぎるときは、その理由)、errors はほかに見つかった間違い (読むのは続ける)。
-- |
-- | 先頭から 1 回だけ読む。'[' に来たら、いま書きためている分を outer に積んで中へ入り、']' に来たら、
-- | 中身を回数分並べて、積んでおいた外側の続きに足す (入れ子は、積む深さが増えるだけ)
-- |
-- | 例: "c [d [e]3 : f]2 g" は、2 つ目の '[' で outer が 2 段になる。1 つ目の ']' で "e e e" ができて d の続きに入り、
-- | 2 つ目の ']' で "d e e e f d e e e" ができて c の続きに入る。最後に g を足して終わる
expandLoops :: String -> String -> { out :: Either String String, errors :: Array String }
expandLoops src track = go { i: 0, total: 0, cur: "", parts: [], outer: Nil, errors: [] }
  where
  -- 位置と長さは UTF-16 単位 (codeAt・SCU.slice と同じ数え方。下の Reader の説明を参照)
  len = SCU.length src
  -- エラーの文に、どのトラックかを添える
  failed message = Txt.mml.trackError { track, message }
  -- 状態を渡しながら自分を呼び直して進む (どの枝も最後が go なので、長い曲でも呼び出しは深くならない)
  go :: LoopState -> { out :: Either String String, errors :: Array String }
  go s
    | s.i >= len = case s.outer of
        Nil -> { out: Right (S.joinWith "" (A.snoc s.parts s.cur)), errors: s.errors }
        -- 閉じる ] がないまま終わったとき。曲の終わりで閉じたものとして扱う
        _ -> closed (s { errors = A.snoc s.errors (failed Txt.mml.unclosedLoop) })
    | otherwise =
        let
          ch = codeAt s.i src
          next = s { i = s.i + 1 }
          inLoop = not (null s.outer)
        in
          -- 中へ入る: 外側の書きかけを積み、中身を空から書き始める
          if ch == cLBr then go (next { cur = "", parts = [], outer = { cur: s.cur, parts: s.parts } : s.outer })
          else if ch == cRBr then
            if inLoop then closed next
            -- ループの外の ] は間違いとして記録し、読み飛ばす
            else go (next { errors = A.snoc s.errors (failed Txt.mml.unmatchedLoopEnd) })
          -- : ここまでを 1 つの部分として区切る
          else if ch == cColon && inLoop then go (next { cur = "", parts = A.snoc s.parts s.cur })
          -- 特別な文字が出るまでまとめて写す
          else let j = scanPlain src s.i len inLoop in go (s { i = j, cur = s.cur <> SCU.slice s.i j src })
  -- 閉じ忘れが何重にもあれば、go に戻るたびに 1 つずつ閉じる (エラーも 1 つずつ増える)。
  -- ループを 1 つ閉じて続ける。展開が大きすぎれば、そこでやめる
  closed s = case closeLoop src s of
    Just s' -> go s'
    Nothing -> { out: Left (failed Txt.mml.loopTooLarge), errors: s.errors }

-- | ループを展開している途中の状態。i 読んでいる位置、total これまでに展開した文字数、cur 書きためている部分、
-- | parts その前の、':' で区切りの済んだ部分、outer 外側のループの書きかけ (内側から順)、errors 見つかった間違い
type LoopState =
  { i :: Int
  , total :: Int
  , cur :: String
  , parts :: Array String
  , outer :: List { cur :: String, parts :: Array String }
  , errors :: Array String
  }

-- | いちばん内側のループを閉じる。i は ] の次の位置で、続く数字が回数 (なければ 2 回)。
-- | 展開後の長さの合計 (total) は、入れ子の内側とも共有する (内側だけ小さくても、外側で何倍にもなるため)。
-- | 上限を超えたら Nothing
closeLoop :: String -> LoopState -> Maybe LoopState
closeLoop src s = case s.outer of
  -- ループの外では呼ばれないので、ここには来ない (来ても何も変えない)
  Nil -> Just s
  up : outer ->
    let
      -- 回数の数字の桁数。大きすぎて整数にできない数は、回数なしと同じ 2 回にする
      digits = countDigits src s.i
      count = if digits > 0 then fromMaybe 2 (Int.fromString (SCU.slice s.i (s.i + digits) src)) else 2
    in
      -- 書きかけの cur が、最後の部分になる。並べた結果は外側の書きかけの続きに足し、外側の状態に戻る
      repeatBody (A.snoc s.parts s.cur) count s.total <#> \r ->
        s { i = s.i + digits, total = r.total, cur = up.cur <> r.text, parts = up.parts, outer = outer }

-- | ループの中身 (':' で区切った部分) を count 回並べる。最後の回は最初の ':' で抜ける。
-- | 例: [c d : e]3 は、parts = ["c d ", " e"]、count = 3 で、「c d e c d e c d」にあたる文字列になる。
-- |
-- | total は、これまでの展開で作った文字数 (途中の長さもすべて足す)。maxExpanded を超えたら Nothing
repeatBody :: Array String -> Int -> Int -> Maybe { text :: String, total :: Int }
repeatBody parts count = go 0 " "
  where
  -- first は毎回入る部分 (最初の ':' まで)、rest は最後の回だけ飛ばす部分 (':' が無ければ空)
  first = fromMaybe "" (A.head parts)
  rest = S.joinWith "" (A.drop 1 parts)
  -- 繰り返しの境目に空白を入れる (リズムトラックで "…H" と "B…" がつながって 1 打にならないように)
  -- 1 回分を足すたびに上限を調べ、[c]999999 のような指定でもメモリを使い切る前にやめる
  go k text total
    | k >= count = Just { text, total }
    | otherwise =
        let
          text' = text <> first <> (if k < count - 1 then rest else "") <> " "
          total' = total + SCU.length text'
        in
          if total' > maxExpanded then Nothing else go (k + 1) text' total'

-- | [ ] : 以外の文字が続くところまで (位置は UTF-16 単位。codeAt・SCU.slice と同じ数え方)
scanPlain :: String -> Int -> Int -> Boolean -> Int
scanPlain s i len inLoop = go (i + 1)
  where
  go j
    | j >= len = j
    | otherwise =
        let c = codeAt j s in if c == cLBr || c == cRBr || (c == cColon && inLoop) then j else go (j + 1)

-- | s の i 番目から数字が何文字続くか
countDigits :: String -> Int -> Int
countDigits s i = go i
  where
  go j = if isDigit (codeAt j s) then go (j + 1) else j - i

-- | トラック 1 本を音符の列にする
compileTrack
  :: forall r
   . String
  -> String
  -> STA.STArray r Tempo
  -> STA.STArray r String
  -> ST r (Either String { notes :: Array Note, endTick :: Number, lanes :: Int })
compileTrack name src tempos errors = do
  let ex = expandLoops src name
  for_ ex.errors \e -> STA.push e errors
  case ex.out of
    Left e -> pure (Left e)
    Right s -> Right <$> compileBody name s tempos errors

-- | 展開済みのトラック 1 本を先頭から 1 文字ずつ読み、音符の列にする。
-- |
-- | 最初の 1 文字を見て、次の読み取り関数へ渡す (途中の状態は Reader にまとめてある)。
-- |   空白・小節線 '|'              読み飛ばす
-- |   大文字 (リズムトラックのみ)   readDrums       ドラムの打撃
-- |   a〜g                          readNote        音符
-- |   '                             readChordNotes  和音
-- |   r                             readRest        休符
-- |   それ以外                      readCommand     o l t v @ q p k m などの指定
-- | メロディのトラックは大文字・小文字を区別しない。リズムトラックでは大文字がドラム、小文字が休符と指定になる。
-- | 返り値の lanes はこのトラックが同時に使う音の数 (和音の最大音数。ボイスの割り当てに使う)
compileBody
  :: forall r
   . String
  -> String
  -> STA.STArray r Tempo
  -> STA.STArray r String
  -> ST r { notes :: Array Note, endTick :: Number, lanes :: Int }
compileBody name s tempos errors = do
  rd <- newReader name s tempos errors
  let rhythm = name == rhythmName
  while ((_ < rd.end) <$> Ref.read rd.pos) do
    raw <- peek rd
    let c = lower raw -- 音符とコマンドは小文字にそろえて調べる
    if isWs c || c == cBar then advance rd 1
    -- ドラムはここでは読み進めない (readDrums が、続く大文字もまとめて読む)
    else if rhythm && isUpper raw then readDrums rd
    else do
      advance rd 1 -- 下の読み取り関数は、最初の 1 文字を読んだ後の位置から読む
      len <- Ref.read rd.len -- 既定の音長 (l)。音長を省略した音符・和音・休符が使う
      if noteOff c >= 0 then
        if rhythm then do
          report rd (Txt.mml.noteInRhythm { char: chr raw })
          void $ readLength rd len
        else readNote rd len c
      else if c == cQuote then
        if rhythm then do
          -- 閉じの ' まで読み飛ばす
          report rd Txt.mml.chordInRhythm
          while ((\j -> j < rd.end && codeAt j s /= cQuote) <$> Ref.read rd.pos) (advance rd 1)
          advance rd 1
        else readChordNotes rd len
      else if c == cR then readRest rd len
      else readCommand rd len c raw
  ns <- STA.freeze rd.notes
  endTick <- Ref.read rd.tick
  pure { notes: ns, endTick, lanes: foldl (\m n -> max m (n.lane + 1)) 1 ns }

-- ------------------------------------------------------------------ 読み取り中の状態と、小さな読み取り

-- | トラック 1 本を読んでいる途中の状態。読み位置と、指定 (コマンド) で変わる現在値を ST の参照で持つ。
-- |
-- | 読み取り関数はこの Reader を受け取り、pos を進めながら notes などへ書き足す。
-- | ST を使うので、compile は外から見て純粋な関数のまま、中では手続き型の読み取りができる。
-- |
-- | 位置は UTF-16 単位 (codeAt や Data.String.CodeUnits と同じ数え方)。
-- | Data.String の length・slice はコードポイント単位で、呼ぶたびに長さに比例した時間がかかるので使わない
-- | (使うと長い曲でとても遅くなり、絵文字などがあると位置もずれる)
type Reader r =
  { src :: String -- 読んでいる本文 (繰り返しは展開済み)
  , name :: String -- トラック名 (エラーの表示に使う)
  , end :: Int -- src の長さ
  , pos :: STRef r Int -- 読み位置 (文字の番号)
  , tick :: STRef r Number -- 現在の時刻 (ティック)
  , oct :: STRef r Int -- オクターブ (o > <)
  , len :: STRef r Number -- 既定の音長 (l)
  , vol :: STRef r Int -- 音量 (v ( ))
  , patch :: STRef r Int -- 音色 (@)
  , pan :: STRef r Int -- 定位 (p)
  , modDepth :: STRef r Int -- ビブラートの深さ (m)
  , q :: STRef r Number -- ゲート (q。音長の q/8 だけ鳴らす)
  , trans :: STRef r Int -- 移調 (k)
  , errCount :: STRef r Int -- このトラックのエラーの数 (記録するのは 5 件まで)
  , notes :: STA.STArray r Note -- 読み取った音符 (出てきた順)
  , tempos :: STA.STArray r Tempo -- テンポの指定 t (全トラックで共有する)
  , errors :: STA.STArray r String -- エラーの一覧 (全トラックで共有する)
  }

-- | 読み始めの状態を作る。最初の値は o4 (defaultOctave)、l4 (defaultLen)、v12 (defaultVol)、@0、中央の定位、
-- | q7 (defaultQ。音長の 7/8 だけ鳴らす)、移調なし、ビブラートなし
newReader :: forall r. String -> String -> STA.STArray r Tempo -> STA.STArray r String -> ST r (Reader r)
newReader name src tempos errors = do
  notes <- STA.new
  pos <- Ref.new 0
  tick <- Ref.new 0.0
  oct <- Ref.new defaultOctave
  len <- Ref.new defaultLen
  vol <- Ref.new defaultVol
  patch <- Ref.new 0
  pan <- Ref.new centerPan
  modDepth <- Ref.new 0
  q <- Ref.new defaultQ
  trans <- Ref.new 0
  errCount <- Ref.new 0
  pure { src, name, end: SCU.length src, pos, tick, oct, len, vol, patch, pan, modDepth, q, trans, errCount, notes, tempos, errors }

-- | 読み位置の文字コード (末尾を越えたら -1)
peek :: forall r. Reader r -> ST r Int
peek rd = (\i -> codeAt i rd.src) <$> Ref.read rd.pos

-- | 読み位置を n 文字進める
advance :: forall r. Reader r -> Int -> ST r Unit
advance rd n = void $ Ref.modify (_ + n) rd.pos

-- | エラーを記録する (1 トラックにつき maxErrorsPerTrack 件まで)
report :: forall r. Reader r -> String -> ST r Unit
report rd msg = do
  n <- Ref.modify (_ + 1) rd.errCount
  when (n <= maxErrorsPerTrack) $ void $ STA.push (Txt.mml.trackError { track: rd.name, message: msg }) rd.errors

-- | 読み取った音符を 1 つ追加する
pushNote :: forall r. Reader r -> Note -> ST r Unit
pushNote rd n = void $ STA.push n rd.notes

-- | 符号のない数を読む (/\d+(\.\d+)?/)。数字がなければ Nothing (読み位置はそのまま)。
-- | 小数はテンポ (t92.5) などで使う
readUInt :: forall r. Reader r -> ST r (Maybe Number)
readUInt rd = do
  i <- Ref.read rd.pos
  let d = countDigits rd.src i
  if d == 0 then pure Nothing
  else do
    let
      j = i + d
      frac = if codeAt j rd.src == cDot && isDigit (codeAt (j + 1) rd.src) then 1 + countDigits rd.src (j + 1) else 0
      e = j + frac
    _ <- Ref.write e rd.pos
    pure (parseNum (SCU.slice i e rd.src))

-- | 符号つきの整数を読む (/[+-]?\d+/)。移調 k で使う。
-- | 数字がなければ Nothing (符号だけのときは読み進めない)
readInt :: forall r. Reader r -> ST r (Maybe Int)
readInt rd = do
  i <- Ref.read rd.pos
  let
    sign = codeAt i rd.src
    st = if sign == cPlus || sign == cMinus then i + 1 else i
    d = countDigits rd.src st
  if d == 0 then pure Nothing
  else do
    _ <- Ref.write (st + d) rd.pos
    let n = fromMaybe 0 (Int.fromString (SCU.slice st (st + d) rd.src))
    pure (Just (if sign == cMinus then -n else n))

-- | 空白と小節線 '|' を読み飛ばす (タイ '&' の前後などで使う)
skipWs :: forall r. Reader r -> ST r Unit
skipWs rd = do
  i <- Ref.read rd.pos
  let
    go j = if j < rd.end && (isWs (codeAt j rd.src) || codeAt j rd.src == cBar) then go (j + 1) else j
  void $ Ref.write (go i) rd.pos

-- | 音長を読んで、ティック数で返す。
-- |   数字 n   n 分音符 (4 = 48 ティック、8 = 24、12 = 3 連の 8 分 = 16)
-- |   %n       n ティックそのまま
-- |   省略     既定値 def
-- | 続く '.' は付点。直前に足した長さの半分をさらに足す (4.. なら 48 + 24 + 12)。
-- | 数字の 0 はエラーにして def を使う
readLength :: forall r. Reader r -> Number -> ST r Number
readLength rd def = do
  c <- peek rd
  t0 <-
    -- %n はティックの数で直接書いた長さ
    if c == cPct then do
      advance rd 1
      n <- readUInt rd
      pure (fromMaybe def n)
    else do
      -- n 分音符。数がなければ既定の長さ (l の指定か、和音の最初の長さ)
      n <- readUInt rd
      case n of
        Nothing -> pure def
        Just x | x <= 0.0 -> report rd Txt.mml.zeroLength *> pure def
        Just x -> pure (whole / x)
  -- 付点: 1 つごとに、前に足した長さの半分を足す
  tR <- Ref.new t0
  dR <- Ref.new t0
  while ((_ == cDot) <$> peek rd) do
    advance rd 1
    d <- Ref.modify (_ / 2.0) dR
    void $ Ref.modify (_ + d) tR
  Ref.read tR

-- | 音名の文字 letter (小文字の文字コード。読み済み) に続く # + - を読み、MIDI ノート番号を返す。
-- | # と + は半音上げ、- は半音下げで、いくつでも重ねられる。
-- | 番号 = (オクターブ + 1) × 12 + 半音 + 移調。0〜127 に入るかは呼ぶ側で調べる
readPitch :: forall r. Reader r -> Int -> ST r Int
readPitch rd letter = do
  semi <- Ref.new (noteOff letter)
  let
    loop = do
      c <- peek rd
      if c == cPlus || c == cSharp then advance rd 1 *> void (Ref.modify (_ + 1) semi) *> loop
      else if c == cMinus then advance rd 1 *> void (Ref.modify (_ - 1) semi) *> loop
      else pure unit
  loop
  o <- Ref.read rd.oct
  tr <- Ref.read rd.trans
  sm <- Ref.read semi
  pure (noteOfC o + sm + tr)

-- | ' の直後から閉じ ' までを読んで、音程の配列 (低い順、重複なし) を返す。
-- |   - 中のオクターブ指定 (o > <) は和音の中だけで、閉じると元に戻る
-- |   - 音名の後ろの数字は無視する (和音の音長は閉じ ' の後ろに書く)
-- |   - maxChord (16) 音を超えた分は、高い音から省く
-- |   - 閉じ ' がないときと、音が 1 つもないときは Nothing
readChord :: forall r. Reader r -> ST r (Maybe (Array Int))
readChord rd = do
  -- 和音の中の o < > は外に影響しないように、終わったらオクターブを戻す
  saveOct <- Ref.read rd.oct
  out <- Ref.new []
  let
    loop = do
      i <- Ref.read rd.pos
      if i < rd.end && codeAt i rd.src /= cQuote then do
        let ch = lower (codeAt i rd.src)
        advance rd 1
        if isWs ch then loop
        -- 音名: 同じ高さが 2 回書かれていれば 1 つにする。音ごとの長さの指定は読み飛ばす (長さは閉じる引用符の後に書く)
        else if noteOff ch >= 0 then do
          m <- readPitch rd ch
          void $ Ref.modify (\xs -> if A.elem m xs then xs else A.snoc xs m) out
          void (readUInt rd)
          loop
        else if ch == cGt then Ref.modify (\o -> min maxOctave (o + 1)) rd.oct *> loop
        else if ch == cLt then Ref.modify (\o -> max 0 (o - 1)) rd.oct *> loop
        else if ch == cO then do
          n <- readUInt rd
          for_ n \x -> Ref.write (clampI 0 maxOctave (truncI x)) rd.oct
          loop
        else do
          report rd (Txt.mml.badCharInChord { char: chr ch })
          loop
      else pure unit
  loop
  -- ループを抜けたのは、閉じる引用符か、トラックの終わり
  c <- peek rd
  if c /= cQuote then do
    report rd Txt.mml.unclosedChord
    _ <- Ref.write saveOct rd.oct
    pure Nothing
  else do
    advance rd 1
    _ <- Ref.write saveOct rd.oct
    xs <- Ref.read out
    if A.null xs then pure Nothing
    else do
      -- 低い音から並べる (この順番が、使うボイスの順番になる)
      let sorted = A.sort xs
      if A.length sorted > maxChord then do
        report rd (Txt.mml.chordTooBig { max: show maxChord })
        pure (Just (A.take maxChord sorted))
      else pure (Just sorted)

-- | 音長の始まりになる文字か (数字・%・付点)
isLenStart :: Int -> Boolean
isLenStart c = isDigit c || c == cPct || c == cDot

-- | タイ・スラーの印 '&' ('^' も同じ) があるか調べる。空白と小節線を飛ばした先にあれば、
-- | その後ろの空白も飛ばして true。なければ読み位置を元に戻して false
tieMark :: forall r. Reader r -> ST r Boolean
tieMark rd = do
  save <- Ref.read rd.pos
  skipWs rd
  c <- peek rd
  if c /= cAmp && c /= cHat then Ref.write save rd.pos *> pure false
  else advance rd 1 *> skipWs rd *> pure true

-- ------------------------------------------------------------------ 音符・和音・休符・ドラム・コマンド

-- | 音符 1 つを読む (音名の文字 letter は読み済み)。len は音長を省略したときの長さ。
-- | 音程 (# -)、音長の順に読み、続く & (^) でつなぐ。& の後ろが
-- |   音長 (c4&8)          タイ。長さを足す
-- |   同じ高さ (c4&c8)     タイ。長さを足す
-- |   違う高さ (c4&d4)     スラー。この音は次の音まで切れ目なく鳴らす (legato)。
-- |                        次の音は読まずに残し、次の周で普通の音符として読む
-- |   そのほか             & を読み捨てる
-- | 鳴らす長さ (gate) は、legato なら音長の全部、そうでなければ q/8。
-- | 音量 0 の音は鳴らさず、時間だけ進める
readNote :: forall r. Reader r -> Number -> Int -> ST r Unit
readNote rd len letter = do
  midi <- readPitch rd letter
  legR <- Ref.new false -- 次の音へスラーでつながるか
  -- & の後ろが音長でないときの判断: 音名でなければ終わり。音名なら高さまで読んで、同じかを比べる
  -- (c&d- のように # - が付くことがあるので、文字だけでは決められない)
  dur <- readTied rd len \c ->
    if noteOff (lower c) < 0 then pure false
    else do
      back <- Ref.read rd.pos -- 違う高さだったらここへ戻す
      advance rd 1
      next <- readPitch rd (lower c)
      -- 違う高さはスラー: 読む前に戻して、その音は次の周で普通の音符として読ませる。
      -- 同じ高さはタイ: 読んだままにして true を返すと、readTied が続きの音長を足す
      when (next /= midi) do
        _ <- Ref.write back rd.pos
        void $ Ref.write true legR
      pure (next == midi)
  -- 単音は、音が 1 つの和音として並べる (lane は 0 になる)
  legato <- Ref.read legR
  pushPitches rd dur legato [ midi ]

-- | 音長と、その後ろに続くタイ (& か ^) を読み、合わせた長さを返す。len は音長を省略したときの長さ。
-- | again は、& の後ろが音長でないときに、その文字を渡して呼ぶ。同じ音がもう一度書かれていれば、
-- | それを読んで true を返す (続けてその音長を読む)。そうでなければ何も読まずに false を返す (ここで終わる)
readTied :: forall r. Reader r -> Number -> (Int -> ST r Boolean) -> ST r Number
readTied rd len again = readLength rd len >>= go
  where
  -- total はここまでに足した長さ。1 回で & 1 つ分を読み、続きがなくなるまで繰り返す
  go total = do
    ok <- tieMark rd
    if not ok then pure total
    else do
      c <- peek rd
      -- c4&8 のように音長が続けば、そのまま足す。それ以外は、呼び出した側 (音符か和音か) に決めてもらう。
      -- ここで終わるときも、& 自体はもう読んでいるので残らない (c4& の後に何もなくてもエラーにしない)
      more <- if isLenStart c then pure true else again c
      if more then readLength rd len >>= \d -> go (total + d) else pure total

-- | いまの設定 (音量・音色・定位など) で、同じ時刻に始まる音を並べ、時刻を長さ dur だけ進める。
-- | pitches は低い順で、その番号が lane (トラックの何番目のボイスを使うか) になる。
-- | 出せる高さを外れた音はエラーにして除く。音量 0 なら、音は出さずに時刻だけ進める
pushPitches :: forall r. Reader r -> Number -> Boolean -> Array Int -> ST r Unit
pushPitches rd dur legato pitches = do
  -- 和音の音はどれも同じ時刻・同じ設定なので、先に 1 回だけ読む
  vol <- Ref.read rd.vol
  tick <- Ref.read rd.tick
  q <- Ref.read rd.q
  patch <- Ref.read rd.patch
  pan <- Ref.read rd.pan
  modDepth <- Ref.read rd.modDepth
  -- 高さの検査は音量より先にする (音量 0 で書いた所の間違いも知らせるため)。
  -- 除いた音の分も lane の番号は詰めない (残った音のボイスの割り当てが変わらない)
  for_ (A.mapWithIndex Tuple pitches) \(Tuple lane note) ->
    if note < 0 || note > maxNote then report rd (Txt.mml.outOfRange { note: show note })
    else when (vol > 0) $
      -- スラーの音は次の音まで切れ目なく鳴らすので、gate は音長の全部。それ以外は q の割合
      pushNote rd { tick, gate: if legato then dur else gateOf dur q, len: dur, note, drum: -1, gain: volToGain vol, vol, patch, pan, modDepth, legato, lane }
  -- 時刻を進めるのは最後に 1 回だけ (鳴らした音の数によらず、和音 1 つ分)
  void $ Ref.write (tick + dur) rd.tick

-- | ゲート q で鳴らす長さ (音長の q / qDivisions。少なくとも 1 ティック)
gateOf :: Number -> Number -> Number
gateOf dur q = max 1.0 ((dur * q) / qDivisions)

-- | 和音 1 つを読む (最初の ' は読み済み)。音長は閉じ ' の後ろに書く。
-- | タイは &長さ か、まったく同じ音の和音 &'…' でつなぐ。和音にスラーはなく、q の割合だけ鳴らす。
-- | 音には低い順に lane = 0, 1, 2 … を付ける (トラックは lane の数だけボイスを使う)
readChordNotes :: forall r. Reader r -> Number -> ST r Unit
readChordNotes rd len = do
  chord <- readChord rd
  -- 閉じ ' がない和音や、音のない和音 (Nothing) は、readChord がエラーを知らせているので何もしない
  for_ chord \pitches -> do
    dur <- readTied rd len \c ->
      if c /= cQuote then pure false
      else do
        back <- Ref.read rd.pos -- 違う和音だったらここへ戻す
        advance rd 1
        next <- readChord rd
        -- readChord の結果は低い順で重複がないので、書いた順が違っても ('ceg' と 'gec')、同じ音の組なら等しくなる
        let same = next == Just pitches
        -- 違う和音は読む前に戻し、次の周で別の和音として読ませる (和音にスラーはない)
        unless same $ void $ Ref.write back rd.pos
        pure same
    pushPitches rd dur false pitches

-- | 休符を読む (r は読み済み)。&長さ (^長さ) で伸ばせる。音符のタイと同じく、& の前後の空白と小節線は飛ばす。
-- | & の後ろが長さでないときは & を残す (次の周で、知らない文字としてエラーになる)
readRest :: forall r. Reader r -> Number -> ST r Unit
readRest rd len = do
  d <- readLength rd len
  _ <- Ref.modify (_ + d) rd.tick
  goR <- Ref.new true
  while (Ref.read goR) do
    save <- Ref.read rd.pos
    marked <- tieMark rd
    c <- peek rd
    if marked && isLenStart c then do
      d2 <- readLength rd len
      void $ Ref.modify (_ + d2) rd.tick
    else do
      _ <- Ref.write save rd.pos -- 伸ばす長さがなければ、& も読まなかったことにする
      void $ Ref.write false goR

-- | ドラムを読む。続けて書いた大文字 (例 BH8) は同時に鳴らす 1 打にまとめ、その後ろの音長
-- | (省略なら l の長さ) だけ進む。gate は音長の全部。
-- | 音色と定位は再生するときにドラム音色から取るので、ここでは仮の値を入れる
readDrums :: forall r. Reader r -> ST r Unit
readDrums rd = do
  hits <- Ref.new []
  -- 大文字が続く間、打楽器を集める。知らない文字は知らせて飛ばし、同じ打楽器を 2 度書いても 1 つにする
  while ((\j -> j < rd.end && isUpper (codeAt j rd.src)) <$> Ref.read rd.pos) do
    ch <- peek rd
    let k = drumIndexCode ch
    if k < 0 then report rd (Txt.mml.unknownDrum { char: chr ch, drums: S.joinWith " " (map SCU.singleton (SCU.toCharArray drums)) })
    else void $ Ref.modify (\xs -> if A.elem k xs then xs else A.snoc xs k) hits
    advance rd 1
  len <- Ref.read rd.len
  dur <- readLength rd len
  vol <- Ref.read rd.vol
  tick <- Ref.read rd.tick
  hs <- Ref.read hits
  -- 集めた打楽器を、全部同じ時刻に置く (音量 0 なら置かずに、時間だけ進める)
  when (vol > 0) $ for_ hs \k ->
    pushNote rd { tick, gate: dur, len: dur, note: -1, drum: k, gain: volToGain vol, vol, patch: 0, pan: centerPan, modDepth: 0, legato: false, lane: 0 }
  void $ Ref.write (tick + dur) rd.tick

-- | 音符・休符以外の指定を読む (c は小文字にした文字コード、raw は書かれたままの文字コード。
-- | 指定の文字は読み済み)。
-- |   o n      オクターブ (0〜8)           > <         オクターブを 1 つ上げる・下げる
-- |   l 音長   既定の音長                  t n         テンポ (20〜400 BPM。この時刻から全トラックに効く)
-- |   v n      音量 (0〜15)                ( n、) n    音量を n 下げる・上げる (省略は 1)
-- |   @ n      音色番号                    q n         ゲート (1〜8。音長の q/8 だけ鳴らす)
-- |   p n      定位 (0〜127、64 が中央)    k ±n        移調 (半音)
-- |   m n      ビブラートの深さ (0〜127、0 でなし)
-- | 必要な数字がないときや、知らない文字はエラーにする
readCommand :: forall r. Reader r -> Number -> Int -> Int -> ST r Unit
readCommand rd len c raw
  | c == cO = withNumber rd (Txt.mml.needNumber { command: "o" }) \x -> void $ Ref.write (clampI 0 maxOctave (truncI x)) rd.oct
  | c == cGt = void $ Ref.modify (\o -> min maxOctave (o + 1)) rd.oct
  | c == cLt = void $ Ref.modify (\o -> max 0 (o - 1)) rd.oct
  | c == cL = do
      nc <- peek rd
      if not (isDigit nc || nc == cPct) then report rd Txt.mml.needLength
      else do
        l <- readLength rd len
        void $ Ref.write l rd.len
  | c == cT = withNumber rd Txt.mml.needTempo \x -> do
      tick <- Ref.read rd.tick
      void $ STA.push { tick, bpm: clampBpm x } rd.tempos
  | c == cV = withNumber rd (Txt.mml.needNumber { command: "v" }) \x -> void $ Ref.write (clampI 0 maxVol (truncI x)) rd.vol
  | c == cLParen = do -- 音量を下げる
      n <- readUInt rd -- 省略は 1
      void $ Ref.modify (\v -> max 0 (v - maybe 1 truncI n)) rd.vol
  | c == cRParen = do -- 音量を上げる
      n <- readUInt rd
      void $ Ref.modify (\v -> min maxVol (v + maybe 1 truncI n)) rd.vol
  | c == cAt = withNumber rd Txt.mml.needPatch \x -> void $ Ref.write (truncI x) rd.patch
  | c == cQ = withNumber rd (Txt.mml.needNumber { command: "q" }) \x -> void $ Ref.write (clampN minQ qDivisions x) rd.q
  | c == cP = withNumber rd (Txt.mml.needNumber { command: "p" }) \x -> void $ Ref.write (clampI 0 maxPan (truncI x)) rd.pan
  | c == cM = withNumber rd (Txt.mml.needNumber { command: "m" }) \x -> void $ Ref.write (clampI 0 maxModDepth (truncI x)) rd.modDepth
  | c == cK = do
      n <- readInt rd
      case n of
        Nothing -> report rd (Txt.mml.needNumber { command: "k" })
        Just x -> void $ Ref.write x rd.trans
  | otherwise = report rd (Txt.mml.unknownCommand { char: chr raw })

-- | 数字を読んで f に渡す (数字がなければ msg を記録する)
withNumber :: forall r. Reader r -> String -> (Number -> ST r Unit) -> ST r Unit
withNumber rd msg f = readUInt rd >>= case _ of
  Nothing -> report rd msg
  Just x -> f x

-- | 文字コード → ドラム番号 (drums の位置。無ければ -1)
drumIndexCode :: Int -> Int
drumIndexCode c = go 0
  where
  go k
    | k >= SCU.length drums = -1
    | codeAt k drums == c = k
    | otherwise = go (k + 1)

-- | テンポの区切り。同じ時刻のテンポは後のものが有効
makeTempoMap :: Array Tempo -> Array TempoSeg
makeTempoMap tempos =
  let
    sorted = sortWithImpl (\a b -> a.tick - b.tick) tempos
    -- 曲の先頭にテンポがなければ、既定のテンポから始める
    list = case A.head sorted of
      Just t | t.tick <= 0.0 -> sorted
      _ -> A.cons { tick: 0.0, bpm: defaultBpm } sorted
    -- 同じ時刻に 2 つ書かれていたら、後のものを使う (次も同じ時刻のものを捨てる)
    used = A.filter isJust (A.mapWithIndex (\i t -> if map _.tick (A.index list (i + 1)) == Just t.tick then Nothing else Just t) list)
    -- 区間の始まりの時刻 (秒) = 前の区間の始まり + 前の区間の長さ。
    -- (テンポは数十万個書けるので、区間を 1 つ足すたびに配列を写さない)
    step prev t =
      let
        sec = case prev of
          Just p -> p.sec + (t.tick - p.tick) * p.spt
          Nothing -> 0.0
        seg = { tick: t.tick, sec, spt: secPerTick t.bpm, bpm: t.bpm }
      in
        { accum: Just seg, value: seg }
  in
    (mapAccumL step Nothing (A.catMaybes used)).value

-- | テンポ bpm のときの 1 ティックの秒数
secPerTick :: Number -> Number
secPerTick bpm = 60.0 / (bpm * toN tpq)

-- | ティック → 秒。tick を含むテンポ区切りを探し、その区切りの開始秒に (経過ティック × 1 ティックの秒数) を足す
toSecWith :: Array TempoSeg -> Number -> Number
toSecWith segs tick = seg.sec + (tick - seg.tick) * seg.spt
  where
  -- 区切りがないとき (makeTempoMap の結果では起きない) の代わり
  first = { tick: 0.0, sec: 0.0, spt: secPerTick defaultBpm, bpm: defaultBpm }
  -- tick 以前で最後の区切り。時刻順に並んでいるので、範囲を半分ずつ狭めて探す
  -- (音符の数だけ呼ばれるので、テンポを細かく変える曲で、端から順に探すと遅い)
  seg = fromMaybe first (A.index segs (go 0 (A.length segs)))
  go lo hi
    | hi - lo <= 1 = lo
    | otherwise =
        let mid = (lo + hi) / 2
        in case A.index segs mid of
          Just s | s.tick <= tick -> go mid hi
          _ -> go lo mid

-- | MML のテキストを曲にする (このモジュールの本体)。
-- | 1. トラックに分ける (splitTracks)。
-- | 2. トラックごとに、繰り返しを展開して 1 文字ずつ読み、音符・休符・コマンド (T テンポ、@ 音色、V 音量、O オクターブ、
-- |    L 長さ、タイ・スラー、和音、リズムなど) を、ティック単位の発音・消音イベントに変える。
-- | 3. テンポの区切りで、ティックを秒に直す。
-- | 4. 全トラックのイベントを時刻順に並べる。
-- | エラーは例外にせず errors に溜め、読める所までは曲にして返す
-- |
-- | 曲を開くと、長さの表示・楽譜・再生が同じ MML を続けて読むので、最後の 1 曲の結果を覚えておいて使い回す
compile :: String -> Song
compile = memoLast compileText

-- | compile の本体 (結果を覚えておく仕組みを除いたもの)
compileText :: String -> Song
compileText text = run do
  errors <- STA.new
  tempos <- STA.new
  -- トラックの行に分け、トラックごとに読む。エラーは errors、テンポの指定は全トラックの分を tempos に集める
  let sp = splitTracks text
  for_ sp.errors \e -> STA.push e errors
  tracks <- STA.new
  -- トラックは書かれた順に割り当てるので、ボイスが足りないときに音が省かれるのは後ろのトラックから
  -- 次に割り当てるボイスの番号
  voiceR <- Ref.new 0
  for_ (A.zip sp.names sp.srcs) \(name /\ src) -> do
    r <- compileTrack name src tempos errors
    case r of
      -- ループの展開が大きすぎたトラックは、丸ごと除く (ほかのトラックは鳴らす)
      Left e -> void $ STA.push e errors
      Right t -> do
        voice <- Ref.read voiceR
        let fitted = fitVoices name voice t
        for_ fitted.error \message -> STA.push (Txt.mml.trackError { track: name, message }) errors
        _ <- STA.push fitted.track tracks
        void $ Ref.write fitted.next voiceR
  -- 全トラックを読み終えてから、テンポの区間を作り、ティックを秒に直す (テンポは、どのトラックに書いても全体に効く)
  ts <- STA.freeze tracks
  tps <- STA.freeze tempos
  errs <- STA.freeze errors
  let
    segs = makeTempoMap tps
    toSec = toSecWith segs
    endTick = foldl (\m t -> max m t.endTick) 0.0 ts
  pure
    { sections: sectionsOf text
    , tracks: ts
    -- 時刻順に並べる。同じ時刻では「離す」を先にする (同じボイスの次の音を、すぐ離してしまわないように)
    , events: sortWithImpl (\a b -> if a.time /= b.time then a.time - b.time else order a - order b) (A.concatMap (trackEvents toSec) ts)
    , duration: toSec endTick
    , bpm: maybe defaultBpm _.bpm (A.head segs)
    , errors: errs
    , tempos: map (\g -> { tick: g.tick, bpm: g.bpm }) segs
    , endTick
    , segs
    }
  where
  -- 同じ時刻のときの順番。小さい方が先
  order e = if e.on then 1.0 else 0.0

-- | 読んだトラックに、同時発音数 (lanes) の分のボイスを voice 番から割り当てる。next は、次のトラックが使える番号。
-- | 残りのボイスが足りなければ、和音の上の音から省いて error で知らせる。
-- | リズムトラックは、打楽器ごとに決まったボイス (drumVoiceBase から後ろ) を使うので、割り当てない
fitVoices :: String -> Int -> { notes :: Array Note, endTick :: Number, lanes :: Int } -> { track :: Track, next :: Int, error :: Maybe String }
fitVoices name voice t
  | name == rhythmName = { track: { name, rhythm: true, notes: t.notes, endTick: t.endTick, lanes: t.lanes, voice: -1 }, next: voice, error: Nothing }
  | otherwise =
      let
        -- 実際に使えるボイスの数。残りがなければ 0 になり、音符はすべて省かれる (トラックの長さは残る)
        lanes = max 0 (min t.lanes (melodicVoices - voice))
        -- lane は和音の中の低い方からの番号なので、番号の大きい音 (上の音) が省かれる
        notes = if lanes < t.lanes then A.filter (\n -> n.lane < lanes) t.notes else t.notes
        error
          -- 1 つも残っていないときと、一部だけ足りないときで、文を分ける
          | voice >= melodicVoices = Just Txt.mml.noVoices
          | lanes < t.lanes = Just Txt.mml.voicesTrimmed
          | otherwise = Nothing
      in
        { track: { name, rhythm: false, notes, endTick: t.endTick, lanes, voice }, next: voice + lanes, error }

-- | トラックの音符 1 つずつを、鳴らすイベントと離すイベントの 2 つにする (toSec はティック → 秒)。
-- | ドラムの音色と定位は、鳴らすときにドラムの番号から決まるので、ここでは決まった値を入れる
trackEvents :: (Number -> Number) -> Track -> Array Event
trackEvents toSec t = t.notes >>= \n ->
  let
    -- 鳴らす側。v はボイスの番号で、ドラムは打楽器ごと、メロディは「トラックの最初のボイス + 和音の中の番号」。
    -- note と drum は、使わない方を -1 にする
    event =
      if n.drum >= 0 then
        { time: toSec n.tick, on: true, v: drumVoiceBase + drumVoice n.drum, note: -1, drum: n.drum, gain: n.gain, pan: centerPan, patch: 0, modDepth: 0, track: t.name }
      else
        { time: toSec n.tick, on: true, v: t.voice + n.lane, note: n.note, drum: -1, gain: n.gain, pan: n.pan, patch: n.patch, modDepth: n.modDepth, track: t.name }
  in
    -- 離す側は、時刻が gate の分だけ後になるほかは同じ値を持つ (どの音を離すかは v で決まる)
    [ event, event { time = toSec (n.tick + n.gate), on = false, gain = 0.0 } ]

