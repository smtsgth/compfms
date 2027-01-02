-- | 楽譜モデルと MML ⇄ 楽譜の相互変換
-- |
-- |   Score = { meter, key, tempos: [{tick, bpm}], endTick, parts }
-- |   Part  = { name, rhythm, patch, vol, pan, q, clef, notes }   (notes は tick 順)
-- |   SNote = メロディ: note (drum = -1)。同じ tick の音は和音 (長さをそろえる)
-- |           リズム : drum (note = -1)
-- |   vol / patch / pan / q はパートの既定値と違うときだけ持つ (持たないときは -1)。
-- |   id は編集中に音符を見分けるための番号 (楽譜の中で重ならない)。
module Score.Model
  ( SNote
  , Part
  , Score
  , Meter
  , Spelled
  , noteMin
  , noteMax
  , defaultMeter
  , meterDens
  , maxMeterNum
  , maxKeyAccs
  , emptyScore
  , newPart
  , barTicksOf
  , barAt
  , barStart
  , barCeil
  , isBarHead
  , sectionAt
  , localAt
  , keyAt
  , keyAccs
  , spell
  , naturalPC
  , keyName
  , meterOf
  , keyOf
  , importMML
  , exportMML
  , sortNotes
  , tooDense
  , notesEnd
  , resolveOverlaps
  , clearRange
  , renumber
  , maxId
  , tempoSegs
  , tickToSec
  , secToTick
  , mkNote
  , override
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (foldl, maximum, sum)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Int as Int
import Data.List (List(..), (:))
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number as N
import Data.Set as Set
import Data.Traversable (mapAccumL)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (match) as Re
import Data.String.Regex.Flags (multiline) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Data.Array.NonEmpty as NEA
import Data.Tuple (Tuple(..), fst, snd)
import Mml as Mml
import Presets (centerPan, middleC)
import Util (fmtNum, clampI, clampN, divF, modP, sortWithImpl, toN, truncI)
import UiText as Txt

-- | 楽譜の音符 1 つ。
-- | id 音符の番号 (選択や編集で見分ける)、tick 始まり、len 長さ (ティック)、note 音高 (MIDI のノート番号。ドラムは -1)、
-- | drum ドラム番号 (メロディは -1)、vol・patch・pan・modDepth・q この音だけの音量・音色・定位・ビブラート・ゲート
-- | (-1 ならパートの設定に従う)、slur 次の音へつなげて弾くか
type SNote =
  { id :: Int
  , tick :: Number
  , len :: Number
  , note :: Int
  , drum :: Int
  , vol :: Int
  , patch :: Int
  , pan :: Int
  , modDepth :: Int
  , q :: Number
  , slur :: Boolean
  }

-- | パート 1 つ。
-- | name 名前 (MML のトラック名)、rhythm リズムのパートか、patch・vol・pan・modDepth・q パート全体の
-- | 音色・音量・定位・ビブラートの深さ・ゲート、clef 音部記号 ("auto" なら音の高さから決める)、notes 音符 (時刻順)
type Part =
  { name :: String
  , rhythm :: Boolean
  , patch :: Int
  , vol :: Int
  , pan :: Int
  , modDepth :: Int
  , q :: Number
  , clef :: String
  , notes :: Array SNote
  }

-- | 拍子。num 分子、den 分母
type Meter = { num :: Int, den :: Int }

-- | 楽譜。meter 拍子 (曲の途中では変わらない)、key 調号 (♯ の数。♭ は負の数、指定がなければ Nothing)、
-- | tempos テンポの指定、endTick 楽譜の終わり (ティック)、parts パート (上から順)
type Score =
  { meter :: Meter
  , key :: Maybe Int
  , tempos :: Array Mml.Tempo
  , endTick :: Number
  , parts :: Array Part
  , sections :: Array Mml.Section
  }

-- ---------------------------------------------------------------- 区切りと小節
-- meter と key は曲の頭のもの。区切り (sections) があれば、そこから後は区切りの拍子と調になる。
-- 小節は区切りの位置から数え直す (番号は通し)。区切りのない楽譜では、どの小節も同じ長さ

-- | 同じ拍子が続く範囲: 始まりの位置と小節番号 (0 から)、1 小節の長さ
type Span = { tick :: Number, bar :: Int, len :: Number }

-- | 楽譜を、拍子が同じ範囲に分ける (曲の頭と、区切りごと)。小節の位置と番号の計算は、すべてこれを使う
spansOf :: Score -> Array Span
spansOf s = foldl add [ { tick: 0.0, bar: 0, len: barTicksOf s.meter } ] s.sections
  where
  add acc sec = case A.last acc of
    Just p | sec.tick > p.tick -> A.snoc acc { tick: sec.tick, bar: p.bar + max 1 (truncI (N.ceil ((sec.tick - p.tick) / p.len))), len: barTicksOf { num: sec.num, den: sec.den } }
    _ -> acc

-- | tick を含む小節の番号 (0 から)
barAt :: Score -> Number -> Int
barAt s tick = case A.last (A.takeWhile (\p -> p.tick <= tick) spans) of
  Just p ->
    let b = p.bar + truncI (N.floor ((tick - p.tick) / p.len))
    -- 区切りの直前の半端な小節は、次の範囲の番号を超えないようにする
    in maybe b (\q -> min b (q.bar - 1)) (A.find (\q -> q.tick > tick) spans)
  Nothing -> 0
  where
  spans = spansOf s

-- | i 番目 (0 から) の小節が始まる位置
barStart :: Score -> Int -> Number
barStart s i = case A.last (A.takeWhile (\p -> p.bar <= i) (spansOf s)) of
  Just p -> p.tick + toN (i - p.bar) * p.len
  Nothing -> toN i * barTicksOf s.meter

-- | tick が小節の頭か
isBarHead :: Score -> Number -> Boolean
isBarHead s tick = N.abs (barStart s (barAt s tick) - tick) < 0.5

-- | tick 以後の、最初の小節の頭
barCeil :: Score -> Number -> Number
barCeil s tick = let b = barAt s tick in if isBarHead s tick then tick else barStart s (b + 1)

-- | tick で有効な区切り (曲の頭の範囲なら Nothing)
sectionAt :: Score -> Number -> Maybe Mml.Section
sectionAt s tick = A.last (A.takeWhile (\x -> x.tick <= tick) s.sections)

-- | tick で有効な拍子と調号を持つ楽譜にする (描く・書き出すときに、その位置の指定を使う)
localAt :: Number -> Score -> Score
localAt tick s = case sectionAt s tick of
  Just x -> s { meter = { num: x.num, den: x.den }, key = Just x.key }
  Nothing -> s

-- | tick で有効な調号
keyAt :: Score -> Number -> Int
keyAt s tick = fromMaybe 0 (localAt tick s).key

-- | MML で書ける範囲 (o0 c 〜 o8 b)。楽譜エディタで置ける音の範囲
noteMin :: Int
noteMin = Mml.noteOfC 0

-- | 置ける音の上限
noteMax :: Int
noteMax = Mml.noteOfC Mml.maxOctave + 11

-- | 拍子の指定がないときの 4/4
defaultMeter :: Meter
defaultMeter = { num: 4, den: 4 }

-- | 拍子の分母に書ける値と、分子の上限
meterDens :: Array Int
meterDens = [ 1, 2, 4, 8, 16 ]

-- | 拍子の分子の上限
maxMeterNum :: Int
maxMeterNum = 32

-- | 調号の ♯・♭ の数の上限 (調号は -maxKeyAccs〜maxKeyAccs)
maxKeyAccs :: Int
maxKeyAccs = 7

-- | 空の楽譜と、音のない MML を読み込んだときの小節数
defaultBars :: Number
defaultBars = 8.0

-- | MML に書き出すとき、この小節数ごとに改行する
barsPerLine :: Int
barsPerLine = 4

-- | 1 つの記号で書けない長さは、この数までの記号に分けてタイでつなぐ (それでも書けなければ %ティック数)
maxTiedParts :: Int
maxTiedParts = 3

-- | 全音符の長さ (ティック)。MML と同じ
whole :: Number
whole = Mml.whole

-- | 音符を作る (開始・長さ・音高・ドラム番号。音高かドラムのどちらかは使わず -1 にする)。
-- | vol・patch・pan・modDepth・q が -1 なのは「パートの設定に従う」の意味。id は後で renumber / newId が振る
mkNote :: Number -> Number -> Int -> Int -> SNote
mkNote tick len note drum = { id: 0, tick, len, note, drum, vol: -1, patch: -1, pan: -1, modDepth: -1, q: -1.0, slur: false }

-- | 音符ごとの指定の値。パートの設定 base と違えばその値、同じなら -1 (指定なし = パートの設定に従う)。
-- | 違う音にだけ値を持たせるので、書き出した MML が短くなり、パートの設定を変えたときに一緒に変わる
override :: Int -> Int -> Int
override base v = if v == base then -1 else v

-- | パートを作る (名前・リズムか・音色)。音量・定位・ゲートは既定値、音部記号は自動 (clef = "auto")
newPart :: String -> Boolean -> Int -> Part
newPart name rhythm patch = { name, rhythm, patch, vol: Mml.defaultVol, pan: centerPan, modDepth: 0, q: Mml.defaultQ, clef: "auto", notes: [] }

-- | 空の楽譜 (4/4、ハ長調、既定のテンポ、defaultBars 小節、パート A だけ)
emptyScore :: Score
emptyScore =
  { meter: defaultMeter, key: Just 0, tempos: [ { tick: 0.0, bpm: Mml.defaultBpm } ], endTick: whole * defaultBars
  , parts: [ newPart "A" false 0 ]
  , sections: []
  }

-- | 1 小節の長さ (ティック)。拍子 num/den から (4/4 なら全音符 = 192)
barTicksOf :: Meter -> Number
barTicksOf m = N.round ((whole * toN m.num) / toN m.den)

-- ---------------------------------------------------------------- 調号と音名の綴り
-- | 半音の位置 (0〜11、C = 0) → 音名の番号 (C D E F G A B = 0〜6)。黒鍵は ♯ で綴る (C♯ → C)
letterOfPC :: Array Int
letterOfPC = [ 0, 0, 1, 1, 2, 3, 3, 4, 4, 5, 5, 6 ]

-- | 半音の位置 → ♯ の有無 (黒鍵が 1)
accOfPC :: Array Int
accOfPC = [ 0, 1, 0, 1, 0, 0, 1, 0, 1, 0, 1, 0 ]

-- | 音名の番号 (C D E F G A B) → 半音の位置 (0 2 4 5 7 9 11)
naturalPC :: Array Int
naturalPC = [ 0, 2, 4, 5, 7, 9, 11 ]

-- | 配列の i 番目 (範囲外は 0)
ix :: Array Int -> Int -> Int
ix xs i = fromMaybe 0 (A.index xs i)

-- | F C G D A E B (C = 0 … B = 6)
sharpOrder :: Array Int
sharpOrder = [ 3, 0, 4, 1, 5, 2, 6 ]

-- | B E A D G C F
flatOrder :: Array Int
flatOrder = [ 6, 2, 5, 1, 4, 0, 3 ]

-- | 調号 k での各音名 (C〜B) の変化 (+1 / -1 / 0)
keyAccs :: Int -> Array Int
keyAccs k =
  A.range 0 6 <#> \l ->
    if k > 0 && A.elem l (A.take k sharpOrder) then 1
    else if k < 0 && A.elem l (A.take (-k) flatOrder) then -1
    else 0

-- | 変化記号の付かない音 (白鍵) のノート番号 → 全音階番号 (1 オクターブに 7 つ。五線上の位置の基準)
diatonicNat :: Int -> Int
diatonicNat nat = (divF nat 12 - 1) * 7 + ix letterOfPC (modP nat 12)

-- | 音の綴り。d 全音階番号 (五線上の位置のもと)、acc 変化記号 (-1 ♭ / 0 なし / 1 ♯)。
-- | 同じ高さの音でも、調号によって C♯ と D♭ のように変わる
type Spelled = { d :: Int, acc :: Int }

-- | MIDI ノート番号を調号に合わせて綴る → { d: 全音階番号 (オクターブ×7 + 音名), acc: -1 / 0 / +1 }
spell :: Int -> Int -> Spelled
spell midi k =
  let
    ka = keyAccs k
    pc = modP midi 12
  in
    case A.find (\l -> modP (ix naturalPC l + ix ka l + 12) 12 == pc) (A.range 0 6) of
      Just l -> { d: diatonicNat (midi - ix ka l), acc: ix ka l }
      Nothing
        | ix accOfPC pc == 0 -> { d: diatonicNat midi, acc: 0 }
        | k >= 0 -> { d: diatonicNat (midi - 1), acc: 1 }
        | otherwise -> { d: diatonicNat (midi + 1), acc: -1 }

-- | 調号 k (♯ の数、♭ は負) → 調の名前 "ハ長調 / イ短調" の形 (日本語)
keyName :: Int -> String
keyName k = fromMaybe "" (A.index Txt.names.keysJa (k + 7))

-- | 音符の高さから調を推定する (音階から外れる音が一番少ない調。同じなら調号の少ない方)
detectKey :: Array Part -> Int
detectKey parts =
  let
    -- w 12 の音 (ド=0) ごとに、鳴っている長さの合計。リズムのパートは数えない
    w = foldl (\acc n -> fromMaybe acc (A.modifyAt (modP n.note 12) (_ + n.len) acc)) (A.replicate 12 0.0)
      (A.concatMap (\p -> if p.rhythm then [] else p.notes) parts)
    total = sum w
    -- 調 k (♯の数。♭は負) の音階に入らない音の長さ (out) を求め、今までで一番少なければ乗り換える。
    -- わずかな差 (全体の 1 % 以内) では乗り換えないので、先に調べる、調号の少ない調が残る
    pick st k =
      let
        ka = keyAccs k
        -- 調号を付けた 7 つの音
        inScale = map (\l -> modP (ix naturalPC l + ix ka l + 12) 12) (A.range 0 6)
        out = sum (A.mapWithIndex (\pc x -> if A.elem pc inScale then 0.0 else x) w)
      in
        if out < st.bestOut - total * 0.01 then { best: k, bestOut: out } else st
  in
    if total == 0.0 then 0
    else (foldl pick { best: 0, bestOut: N.infinity } [ 0, 1, -1, 2, -2, 3, -3, 4, -4, 5, -5, 6, -6 ]).best

-- | ティック順 (同じなら音の高さ・ドラムの番号順)
sortNotes :: Part -> Part
sortNotes p = p { notes = sortWithImpl cmp p.notes }
  where
  cmp a b = if a.tick /= b.tick then a.tick - b.tick else toN (val a - val b)
  val n = if n.drum >= 0 then n.drum else n.note

-- | 楽譜に表示できる音符の数の上限 (1 パートの 1 小節に掛かる数と、曲全体の数)。
-- | 短い MML でもループで何十万個も作れて、描画・編集・清書が固まるので、超える曲は楽譜にしない (MML と演奏はそのまま)。
-- | 2048 は 32/1 拍子を 64 分音符で埋めた数。内蔵曲の全体の音符は 13 万個ほど
maxBarNotes :: Int
maxBarNotes = 2048

maxScoreNotes :: Int
maxScoreNotes = 300000

-- | テンポの指定の数の上限 (楽譜の描画と清書は、指定の数だけ手間が掛かる)。内蔵曲は 300 個ほど
maxScoreTempos :: Int
maxScoreTempos = 5000

-- | 音符かテンポの指定が上限を超える楽譜か (各パートの音符は時刻順に並んでいること)。
-- | 音符が始まる小節ごとに、そこまでに始まった数から、小節の前に鳴り終わった数を引いて数える
tooDense :: Score -> Boolean
tooDense s =
  A.length s.tempos > maxScoreTempos || sum (map (\p -> A.length p.notes) s.parts) > maxScoreNotes || A.any dense s.parts
  where
  -- 音符は数十万個あるので、再帰ではなく foldlWithIndex でたどる (呼び出しがあふれないように)
  dense p = A.length p.notes > maxBarNotes && (foldlWithIndex step { done: 0, over: false } p.notes).over
    where
    ends = A.sort (map (\n -> n.tick + n.len) p.notes)
    step i acc n
      | acc.over = acc
      | otherwise =
          let done = skip (barStart s (barAt s n.tick)) acc.done
          in { done, over: i + 1 - done > maxBarNotes }
    skip b0 d = case A.index ends d of
      Just e | e <= b0 -> skip b0 (d + 1)
      _ -> d

-- | 全パートの音符のうち、一番最後に終わる時刻 (ティック)
notesEnd :: Array Part -> Number
notesEnd parts = foldl (\m p -> foldl (\mm n -> max mm (n.tick + n.len)) m p.notes) 0.0 parts

-- | 音符に通し番号を振り直す
renumber :: Score -> Score
renumber s =
  let
    step acc p =
      let ns = A.mapWithIndex (\i n -> n { id = acc.next + i }) p.notes
      in { next: acc.next + A.length ns, parts: A.snoc acc.parts (p { notes = ns }) }
    r = foldl step { next: 1, parts: [] } s.parts
  in
    s { parts = r.parts }

-- | 楽譜の中で一番大きい音符の id (新しい id を振るときの基準)
maxId :: Score -> Int
maxId s = fromMaybe 0 (maximum (A.concatMap (\p -> map _.id p.notes) s.parts))

-- ---------------------------------------------------------------- MML → 楽譜
gateToQ :: Mml.Note -> Number
gateToQ n
  | n.len <= 0.0 = Mml.defaultQ
  | n.gate <= 1.0 && n.len > 1.0 = Mml.minQ
  | otherwise = clampN Mml.minQ Mml.qDivisions (N.round ((n.gate * Mml.qDivisions / n.len) * 100.0) / 100.0)

-- | 行頭の空白は改行を含めない (^\s* にすると、空行が何十万行も続くときに、どの行頭からも残りの行を調べ直して画面が固まる)
-- | MML の #meter 行から拍子を読む (分母は meterDens、分子は 1〜maxMeterNum。読めなければ Nothing)
meterOf :: String -> Maybe Meter
meterOf text = case Re.match (Re.unsafeRegex "^[^\\S\\r\\n\\u2028\\u2029]*#meter\\s+(\\d+)\\s*\\/\\s*(\\d+)" Re.multiline) text of
  Just m -> do
    n <- join (NEA.index m 1) >>= Int.fromString
    d <- join (NEA.index m 2) >>= Int.fromString
    if A.elem d meterDens then Just { num: clampI 1 maxMeterNum n, den: d } else Nothing
  Nothing -> Nothing

-- | MML の #key 行から調号 (♯ の数。♭ は負) を読む
keyOf :: String -> Maybe Int
keyOf text = case Re.match (Re.unsafeRegex "^[^\\S\\r\\n\\u2028\\u2029]*#key\\s+([+-]?\\d+)" Re.multiline) text of
  Just m -> clampI (-maxKeyAccs) maxKeyAccs <$> (join (NEA.index m 1) >>= \s -> Int.fromString (if S.take 1 s == "+" then S.drop 1 s else s))
  Nothing -> Nothing

-- | "#clef A bass" の行 (パート名と音部記号 treble / bass) を読む
clefsOf :: String -> Array (Tuple String String)
clefsOf text = A.mapMaybe one (S.split (S.Pattern "\n") text)
  where
  one line =
    let ws = A.filter (_ /= "") (S.split (S.Pattern " ") (S.trim line))
    in case ws of
      [ "#clef", nm, c ] | c == "treble" || c == "bass" -> Just (Tuple nm c)
      _ -> Nothing

-- | MML のトラック 1 つ → パート。音量・音色・定位・ゲートは、最初の音の値をパートの設定にして、
-- | 違う音にだけ値を持たせる (持たないときは -1)
partOf :: Mml.Track -> Part
partOf t =
  let
    p0 = newPart t.name t.rhythm 0
    -- パートの設定は、最初の音符の値にする。q (音の長さの割合) は、スラーでない最初の音から決める
    p = case A.head t.notes of
      Nothing -> p0
      Just f ->
        if t.rhythm then p0 { vol = f.vol }
        else p0
          { vol = f.vol
          , patch = f.patch
          , pan = f.pan
          , modDepth = f.modDepth
          , q = maybe p0.q gateToQ (A.find (not <<< _.legato) t.notes)
          }
    -- q は、スラーの音では書かれた長さの全部を鳴らしているので、指定なしにする
    conv n =
      if t.rhythm then (mkNote n.tick n.len (-1) n.drum) { vol = override p.vol n.vol }
      else
        let
          q = gateToQ n
        in
          (mkNote n.tick n.len n.note (-1))
            { vol = override p.vol n.vol
            , patch = override p.patch n.patch
            , pan = override p.pan n.pan
            , modDepth = override p.modDepth n.modDepth
            -- vol などは override を使えるが、q は小数で、スラーかどうかも関わるので、ここで決める
            , slur = n.legato
            , q = if not n.legato && q /= p.q then q else -1.0
            }
  in
    sortNotes (p { notes = map conv t.notes })

-- | MML のテキスト → 楽譜。Mml.compile の結果 (音符・休符・テンポなど) を、楽譜エディタが扱うパートと音符に直す。
-- | #meter・#key・#clef の指定、音量・音色・定位・ゲートの変化も、パートまたは音符ごとの設定として取り込む
importMML :: String -> { score :: Score, errors :: Array String }
importMML text =
  let
    res = Mml.compile text
    -- 拍子・調・音部記号は、MML では音に影響しないので、コメントの行 (#meter など) に書いてある
    meter = fromMaybe defaultMeter (meterOf text)
    clefs = clefsOf text
    withClef p = case A.find (\t -> fst t == p.name) clefs of
      Just t | not p.rhythm -> p { clef = snd t }
      _ -> p
    parts0 = map (withClef <<< partOf) res.tracks
    parts = if A.null parts0 then [ newPart "A" false 0 ] else parts0
    endTick = if res.endTick == 0.0 then barTicksOf meter * defaultBars else res.endTick
    -- 調が書かれていなければ、使われている音から推定する
    key = case keyOf text of
      Just k -> k
      Nothing -> detectKey parts
  in
    { score: renumber
        { meter
        , key: Just key
        , tempos: if A.null res.tempos then [ { tick: 0.0, bpm: Mml.defaultBpm } ] else res.tempos
        , endTick
        , parts
        , sections: res.sections
        }
    , errors: res.errors
    }

-- ---------------------------------------------------------------- 楽譜 → MML
-- | 1 つの音長を表す MML の書き方 (4, 8., 12 など)。登録順を保つ
lenTokens :: Array (Tuple Number String)
lenTokens =
  let
    base = A.concatMap
      ( \n ->
          let t = whole / toN n
          in [ Tuple t (show n) ] <> (if n <= 32 then [ Tuple (t * 1.5) (show n <> ".") ] else []) <> (if n <= 16 then [ Tuple (t * 1.75) (show n <> "..") ] else [])
      )
      Mml.noteValues
    uniq = foldl (\acc x -> if isJust (lookupTok (fst x) acc) then acc else A.snoc acc x) [] base
  in
    -- 3 連符の長さ (3, 6, …, 96 分 = 2 分〜64 分の 3 連符)
    foldl (\acc n -> let t = whole / toN n in if isJust (lookupTok t acc) then acc else A.snoc acc (Tuple t (show n))) uniq (map (\v -> v * 3 / 2) (A.drop 1 Mml.noteValues))

-- | 長さ (ティック) → MML の長さの書き方 (4, 8. など) を表から探す
lookupTok :: Number -> Array (Tuple Number String) -> Maybe String
lookupTok t xs = snd <$> A.find (\x -> fst x == t) xs

-- | 長さ (ティック) を 1 つの MML の長さ記号で書けるなら、その書き方
tokOf :: Number -> Maybe String
tokOf t = lookupTok t lenTokens

-- | 1 つの記号で書ける整数の長さを、長い順に並べたもの (長さを分割するとき、長い方から切り出す)
greedy :: Array Number
greedy = A.reverse (A.sort (A.filter (\t -> t == N.floor t) (map fst lenTokens)))

-- | 長さを MML の長さ記号の並びにする。1 つで書けなければ長い方から最大 maxTiedParts 個に分け (タイでつなぐ)、
-- | それでも書けなければ %ティック数 の形にする
lenParts :: Number -> Array String
lenParts ticks = case tokOf ticks of
  Just s -> [ s ]
  Nothing ->
    let
      go rem out
        | rem > 0.0 && A.length out <= maxTiedParts = case A.find (_ <= rem) greedy of
            Just t -> go (rem - t) (A.snoc out (fromMaybe "" (tokOf t)))
            Nothing -> { rem, out }
        | otherwise = { rem, out }
      r = go ticks []
    in
      if r.rem > 0.0 || A.length r.out > maxTiedParts then [ "%" <> fmtTick ticks ] else r.out

-- | ティック数を文字にする (整数なら小数点なし)
fmtTick :: Number -> String
fmtTick t = if t == N.floor t then show (truncI t) else show t

-- | q やテンポの書き方 (小数 2 桁まで)
fmtQ :: Number -> String
fmtQ v =
  let r = N.round (v * 100.0) / 100.0
  in if r == N.floor r then show (truncI r) else show r

-- | パートの中で一番よく使われている音の長さ (MML の L 指定にして、各音符の長さ記号を省略するため)
mostCommonLen :: Part -> Number
mostCommonLen p =
  let
    cnt = map _.len (A.filter (isJust <<< tokOf <<< _.len) p.notes)
    counted = foldl (\acc l -> case A.findIndex (\x -> fst x == l) acc of
        Just i -> fromMaybe acc (A.modifyAt i (\(Tuple a c) -> Tuple a (c + 1)) acc)
        Nothing -> A.snoc acc (Tuple l 1)) [] cnt
  in
    fst (foldl (\best x -> if snd x > snd best then x else best) (Tuple (toN Mml.tpq) 0) counted)

-- | 音名の文字 (番号 0〜6 → c d e f g a b)
lettersS :: String
lettersS = "cdefgab"

-- | 楽譜 → MML テキスト。ヘッダ (#meter・#key・#clef・テンポ) とパートごとの本文を出す。
-- | 和音・休符・タイ・ゲート・音量・音色・定位の変化を必要なときだけ書き、同じ時刻の音は和音にまとめる。title は先頭のコメントに入れる。
-- | 調号が未設定なら音から推定する。テンポ変更は音の途中に書けないので、その時刻に音が鳴っていないパートの切れ目に置く。
-- | 本文は barsPerLine 小節ごとに改行し、先頭のパートには曲の終わりの位置を渡す (emitPart が使う)。
-- |
-- | パートごとに emitPart で語 (@0、c4、r8、| など) の列を作り、wrapLines で行に組み立てる
exportMML :: Score -> String -> String
exportMML s title = S.joinWith "\n" (header <> A.concat (A.mapWithIndex partLines s.parts)) <> "\n"
  where
  -- 調号が未設定なら、音から推定する (下の音名の書き方 (# か -) も、この調に合わせる)
  key = fromMaybe (detectKey s.parts) s.key
  -- 見出し: 拍子、調号 (読む人のために調の名前も添える)、自動でない音部記号のパート、題名
  header =
    [ "#meter " <> show s.meter.num <> "/" <> show s.meter.den
    , "#key " <> show key <> "   ; " <> keyName key
    ]
      <> A.mapMaybe (\p -> if not p.rhythm && (p.clef == "treble" || p.clef == "bass") then Just ("#clef " <> p.name <> " " <> p.clef) else Nothing) s.parts
      <> map (\x -> "#section " <> fmtNum (x.tick / toN Mml.tpq) <> " " <> show x.num <> "/" <> show x.den <> " " <> show x.key <> " " <> x.name) s.sections
      <> [ "; " <> (if title == "" then Txt.score.mmlTitle else title) ]
  -- 曲の終わり (楽譜の長さと、はみ出した音の終わりの遅い方)
  end = foldl max s.endTick (map (\p -> foldl (\m n -> max m (n.tick + n.len)) 0.0 p.notes) s.parts)
  -- テンポ変更と、それを書くパートの番号。パートごとに自分の分だけを取り出して使う
  placed = placeTempos s
  -- パート 1 つ分。テンポの時刻は「音符や休符を切る位置」としても渡す。
  -- 曲の終わりまで休符で埋めるのは先頭のパートだけ (曲の長さを残すには 1 パートで足りる)
  partLines i p =
    let tempos = map _.tempo (A.filter (\t -> t.part == i) placed)
    in wrapLines p (emitPart p s (map _.tick tempos) tempos (if i == 0 then end else 0.0) key)

-- | テンポ変更を、どのパートに書くか決める。テンポは「音の切れ目」にしか書けないので、その時刻に音が鳴っていない
-- | 最初のパートにする (リズムは休符に分けて書けるので、いつでも置ける)。
-- | どこにも置けなければ先頭のパートに書き、その音はそこで切る
placeTempos :: Score -> Array { part :: Int, tempo :: Mml.Tempo }
placeTempos s = sortWithImpl (\a b -> a.tick - b.tick) s.tempos <#> \tempo ->
  -- 時刻 0 のテンポは、いつも先頭のパートの始めに書く
  { part: if tempo.tick > 0.0 then fromMaybe 0 (A.findIndex (free tempo.tick) s.parts) else 0, tempo }
  where
  -- 時刻 t をまたいで鳴る音がなければ置ける (ちょうど t で始まる音や終わる音は、切らずに済むのでよい)
  free t p = p.rhythm || not (A.any (\n -> n.tick < t && n.tick + n.len > t) p.notes)

-- | パート 1 つ分の語 (@0、c4、| など) を行に組み立てる。barsPerLine 小節ごとに改行し、
-- | どの行もパート名 (3 文字幅にそろえる) で始める。音符のないパートも、名前と設定の行は残す
wrapLines :: Part -> Array String -> Array String
wrapLines p tokens = r.lines <> (if S.trim r.line /= "" || A.null p.notes then [ prefix <> S.trim r.line ] else [])
  where
  prefix = padEnd 3 p.name
  -- bars はここまでの小節線の数、lines は出来上がった行、line は組み立て中の行
  r = foldl step { bars: 0, lines: [], line: "" } tokens
  step st tok
    -- 普通の語: 空白 1 つで区切ってつなぐ (小節線の後には、もう空白がある)
    | tok /= "|" = st { line = st.line <> (if st.line /= "" && SCU.takeRight 1 st.line /= " " then " " else "") <> tok }
    -- 行の最後の小節線: 線は書かずに改行する (小節線は読むときに無視されるので、なくても同じ曲になる)
    | (st.bars + 1) `mod` barsPerLine == 0 = { bars: st.bars + 1, lines: A.snoc st.lines (prefix <> S.trim st.line), line: "" }
    -- 行の途中の小節線
    | otherwise = st { bars = st.bars + 1, line = st.line <> " | " }
  padEnd n str = if S.length str >= n then str else padEnd n (str <> " ")

-- | パート 1 つを書き出すときの、途中で変わらない値
type EmitCtx =
  { part :: Part -- 書き出すパート
  , score :: Score -- 小節線の位置を調べる楽譜
  , cutTicks :: Array Number -- ここでタイを切る位置 (このパートに書くテンポ変更の時刻)
  , tempos :: Array Mml.Tempo -- このパートに書くテンポ変更
  , key :: Int -- 調号 (音名の綴り方に使う)
  , defTok :: String -- l で指定する既定の音長
  }

-- | 書き出しの途中の状態。書き出しの関数は Emit を受け取り、語を足した新しい Emit を返す。
-- | out は新しい順 (末尾の語を直すことがあるので、逆順にためて最後に戻す)。
-- | 配列の末尾に 1 つずつ足すと、そのたびに全体を写すので長い曲でとても遅くなるため、リストの先頭に足す
type Emit =
  { out :: List String
  , tick :: Number -- ここまで書いた時刻
  , oct :: Maybe Int -- 今のオクターブ (まだ指定していなければ Nothing)
  , ti :: Int -- 次に書くテンポ変更の番号
  , patch :: Int -- 今の音色 (@)
  , vol :: Int -- 今の音量 (v)
  , pan :: Int -- 今の定位 (p)
  , modDepth :: Int -- 今のビブラートの深さ (m)
  , q :: Number -- 今のゲート (q)
  }

-- | パート 1 つ分のトークン列を作る (padTo0 まで休符で埋める)。
-- |   1. 時刻 0 のテンポがあれば書き、先頭の指定 (@ v p q l。リズムは v l だけ) を書く。
-- |      l には一番よく使う音長を指定して、同じ長さの音符は長さを省く
-- |   2. 同じ時刻の音をまとめ (groupsOf)、順に書く (rhythmGroup か melodyGroup)。間が空けば休符を入れる
-- |   3. 最後の音の後は padTo0 (と、書き残したテンポ変更の時刻) まで休符で埋め、残りのテンポを書く
emitPart :: Part -> Score -> Array Number -> Array Mml.Tempo -> Number -> Int -> Array String
emitPart p score cutTicks tempos padTo0 key =
  let
    defTok = fromMaybe "4" (tokOf (mostCommonLen p))
    ctx = { part: p, score, cutTicks, tempos, key, defTok }
    head =
      (if p.rhythm then [] else [ "@" <> show p.patch ])
        <> [ "v" <> show p.vol ]
        <> (if p.rhythm then [] else [ "p" <> show p.pan, "q" <> fmtQ p.q ])
        -- ビブラートは、使うパートだけ書く (MML の既定は 0)
        <> (if p.rhythm || p.modDepth == 0 then [] else [ "m" <> show p.modDepth ])
        <> [ "l" <> defTok ]
    st0 = pushTempoUpTo ctx 0.0 { out: Nil, tick: 0.0, oct: Nothing, ti: 0, patch: p.patch, vol: p.vol, pan: p.pan, modDepth: p.modDepth, q: p.q }
    st1 = foldl (flip push) st0 head
    groups = groupsOf p.notes
    nextOf i = A.index groups (i + 1)
    withNext = A.mapWithIndex (\i g -> { g, next: nextOf i }) groups
    st2 = foldl (if p.rhythm then rhythmGroup ctx else melodyGroup ctx) st1 withNext
    padTo = foldl max padTo0 (map _.tick tempos)
    st3 = if padTo > st2.tick then rest ctx st2.tick padTo st2 else st2
  in
    A.reverse (A.fromFoldable (pushTempoUpTo ctx N.infinity st3).out) -- 残りのテンポ変更を全部書く

-- | 語を 1 つ足す (リストの先頭 = 出力の末尾)
push :: String -> Emit -> Emit
push t st = st { out = t : st.out }

-- | 時刻 t までのテンポ変更を書く
pushTempoUpTo :: EmitCtx -> Number -> Emit -> Emit
pushTempoUpTo ctx t st = case A.index ctx.tempos st.ti of
  Just tp | tp.tick <= t -> pushTempoUpTo ctx t (push ("t" <> fmtQ tp.bpm) st { ti = st.ti + 1 })
  _ -> st

-- | 音長の記号の並び。最初の記号は、既定の音長 (l) と同じなら省略する (タイでつなぐ 2 つ目以降は省略できない)
lenTok :: EmitCtx -> Number -> Array String
lenTok ctx ticks = A.mapWithIndex (\i x -> if i == 0 && x == ctx.defTok then "" else x) (lenParts ticks)

-- | 時刻 a〜b の中 (両端を除く) の、小節線とテンポ変更の位置 (時刻順)。音や休符はここで区切って書く
cuts :: EmitCtx -> Number -> Number -> Array Number
cuts ctx a b =
  let
    i0 = barAt ctx.score a
    bars = A.filter (_ < b) (map (\k -> barStart ctx.score (i0 + k)) (A.range 1 (max 1 (barAt ctx.score b - i0 + 1))))
    cs = A.filter (\c -> c > a && c < b) ctx.cutTicks
  in
    A.nub (A.sort (bars <> cs))

-- | t が小節の頭なら '|' を書く
barMark :: EmitCtx -> Number -> Emit -> Emit
barMark ctx t st = if t > 0.0 && isBarHead ctx.score t then push "|" st else st

-- | 時刻 a〜b の休符 (小節線とテンポ変更の位置で区切る)。区切りごとに、小節線とテンポ変更を書いてから
-- | r を書く。1 つの記号で書けない長さは r…&… にする
rest :: EmitCtx -> Number -> Number -> Emit -> Emit
rest ctx a b st0 =
  let
    step st c =
      let st' = pushTempoUpTo ctx st.s0 (barMark ctx st.s0 st.e)
      in { e: push ("r" <> S.joinWith "&" (lenTok ctx (c - st.s0))) st', s0: c }
  in
    (foldl step { e: st0, s0: a } (A.snoc (cuts ctx a b) b)).e

-- | オクターブを o にする (隣なら > <、それ以外は o)
setOct :: Int -> Emit -> Emit
setOct o st = case st.oct of
  Just cur | cur == o -> st
  Just cur | o == cur + 1 -> push ">" st { oct = Just o }
  Just cur | o == cur - 1 -> push "<" st { oct = Just o }
  _ -> push ("o" <> show o) st { oct = Just o }

-- | 同じ時刻に始まる音 (len はその中で一番長いもの)
type Group = { tick :: Number, len :: Number, notes :: Array SNote }

-- | 同じ時刻の打撃をまとめて書く (例 BH8)。ドラムはタイでつなげないので、1 つの記号で書けない長さや、
-- | 小節線をまたぐ分は休符にする。次の打撃までより長い音は、次の打撃の位置で切る。
-- | 音量は、同時に打つ音のうち一番大きいもの
rhythmGroup :: EmitCtx -> Emit -> { g :: Group, next :: Maybe Group } -> Emit
rhythmGroup ctx st { g, next } =
  if g.tick < st.tick then st -- 前の打撃と重なる (通常は起きない)
  else
    let
      p = ctx.part
      stA = if g.tick > st.tick then rest ctx st.tick g.tick st else st
      -- 打楽器の音の終わりは、次の打撃まで
      e = min (g.tick + g.len) (maybe N.infinity _.tick next)
      vol = fromMaybe p.vol (maximum (map (\h -> if h.vol >= 0 then h.vol else p.vol) g.notes))
      stB = pushTempoUpTo ctx g.tick (barMark ctx g.tick stA)
      stC = if vol /= stB.vol then push ("v" <> show vol) stB { vol = vol } else stB
      -- 同時に鳴る打楽器の文字を並べる。音量は、その中の一番大きいもの (上の vol)
      letters = S.joinWith "" (map Mml.drumChar (A.sort (A.nub (map _.drum g.notes))))
      cs = cuts ctx g.tick e
      first = fromMaybe e (A.head cs)
      -- 長さが 1 つの音符で書けないときは、最初の分だけを打楽器の長さにし、残りを休符にする
      toks = lenTok ctx (first - g.tick)
      stD = push (letters <> fromMaybe "" (A.head toks)) stC
      stE = if A.length toks > 1 then push ("r" <> S.joinWith "&" (A.drop 1 toks)) stD else stD
      stF = if not (A.null cs) then rest ctx first e stE else stE
    in
      stF { tick = e }

-- | 同じ時刻の音 (1 音か和音) を書く。長い音は小節線とテンポ変更の位置でタイに分ける。
-- | 音色・音量などは一番低い音の指定を使い、長さは一番長い音に合わせる。
-- | 次の音がすぐ後ろに続く違う高さの単音で、この単音にスラーが付いていれば、末尾に & を付ける。
-- | 前の音と重なる分は書かない (重なりは resolveOverlaps で除いてあるので、通常は起きない)
melodyGroup :: EmitCtx -> Emit -> { g :: Group, next :: Maybe Group } -> Emit
melodyGroup ctx st { g, next } =
  if g.tick < st.tick then st
  else
    let
      -- 前の音との間が空いていれば、休符で埋める
      stA = if g.tick > st.tick then rest ctx st.tick g.tick st else st
      stB = pushTempoUpTo ctx g.tick (barMark ctx g.tick stA)
      -- 低い音から並べる。設定は、一番低い音 (n) のものを使う
      notes = sortWithImpl (\a b -> toN (a.note - b.note)) g.notes
      n = fromMaybe (mkNote 0.0 0.0 middleC (-1)) (A.head notes)
      chord = A.length notes > 1
      slur = not chord && n.slur
      stC = noteParams ctx.part n slur stB
      body = if chord then chordBody ctx notes stC else noteBody ctx n.note stC
      e = g.tick + g.len
      stD = tied ctx g.tick e body.text body.st
      -- スラー (次の違う音へ & でつなぐ)
      stE = case next of
        Just nx | slur && nx.tick == e && A.length nx.notes == 1 && map _.note (A.head nx.notes) /= Just n.note ->
          stD { out = modifyHead (_ <> "&") stD.out }
        _ -> stD
    in
      stE { tick = e }

-- | 音色・音量・定位・ビブラート・ゲートが変わるときだけ書く (スラーの音ではゲートを変えない)
noteParams :: Part -> SNote -> Boolean -> Emit -> Emit
noteParams p n slur st =
  let
    patch = if n.patch >= 0 then n.patch else p.patch
    vol = if n.vol >= 0 then n.vol else p.vol
    pan = if n.pan >= 0 then n.pan else p.pan
    modDepth = if n.modDepth >= 0 then n.modDepth else p.modDepth
    q = if n.q >= 0.0 then n.q else p.q
    st1 = if patch /= st.patch then push ("@" <> show patch) st { patch = patch } else st
    st2 = if vol /= st1.vol then push ("v" <> show vol) st1 { vol = vol } else st1
    st3 = if pan /= st2.pan then push ("p" <> show pan) st2 { pan = pan } else st2
    st4 = if modDepth /= st3.modDepth then push ("m" <> show modDepth) st3 { modDepth = modDepth } else st3
  in
    if not slur && q /= st4.q then push ("q" <> fmtQ q) st4 { q = q } else st4

-- | MIDI ノート番号の、調に合わせた音名とオクターブ
spelled :: Int -> Int -> { oct :: Int, name :: String }
spelled key midi =
  let sp = spell (clampI noteMin noteMax midi) key
  in { oct: clampI 0 Mml.maxOctave (divF sp.d 7), name: letterName (modP sp.d 7) <> (if sp.acc > 0 then "+" else if sp.acc < 0 then "-" else "") }
  where
  letterName k = SCU.slice k (k + 1) lettersS

-- | 単音の音名 (text)。オクターブが変わるときは、先に o / > / < を書いた状態 (st) を返す
noteBody :: EmitCtx -> Int -> Emit -> { text :: String, st :: Emit }
noteBody ctx midi st =
  let sp = spelled ctx.key midi
  in { text: sp.name, st: setOct sp.oct st }

-- | 和音: 一番低い音のオクターブにして、中では > で上げる (和音の中のオクターブ指定はその場限り)
chordBody :: EmitCtx -> Array SNote -> Emit -> { text :: String, st :: Emit }
chordBody ctx notes st =
  let
    sps = map (spelled ctx.key) (A.nub (map (\x -> clampI noteMin noteMax x.note) notes))
    o0 = fromMaybe Mml.defaultOctave (_.oct <$> A.head sps)
    inner = foldl (\acc sp -> let ups = max 0 (sp.oct - acc.o) in { o: acc.o + ups, s: acc.s <> S.joinWith "" (A.replicate ups ">") <> sp.name }) { o: o0, s: "" } sps
  in
    { text: "'" <> inner.s <> "'", st: setOct o0 st }

-- | 音 (body) を時刻 a〜e の長さで書く。小節線とテンポ変更の位置で区切り、& でつなぐ (例 c4& | c8)。
-- | テンポ変更がこの音の途中にくる (ほかに置けるパートがなかった) ときは、タイを切って弾き直す
tied :: EmitCtx -> Number -> Number -> String -> Emit -> Emit
tied ctx a e body st0 =
  (foldl step { st: st0, s0: a } (A.mapWithIndex Tuple (A.snoc (cuts ctx a e) e))).st
  where
  step acc (Tuple ci c) =
    let
      -- 小節線をまたいだ所 (2 つ目の部分から) では、小節の区切りを入れる
      acc1 =
        if ci > 0 then
          let stM = barMark ctx acc.s0 acc.st
          in
            -- ここでテンポが変わる (他に置けるパートがなかった) ときはタイを切って弾き直す
            case A.index ctx.tempos stM.ti of
              Just tp | tp.tick <= acc.s0 -> pushTempoUpTo ctx acc.s0 (stM { out = dropTie stM.out })
              _ -> stM
        else acc.st
      -- この部分の音符。まだ続きがあれば、& でつなぐ
      tok = body <> S.joinWith "&" (lenTok ctx (c - acc.s0)) <> (if c < e then "&" else "")
    in
      { st: push tok acc1, s0: c }

-- | 先頭 (最後に足した語) を f で変える
modifyHead :: forall a. (a -> a) -> List a -> List a
modifyHead f = case _ of
  x : xs -> f x : xs
  Nil -> Nil

-- | 最後の '|' でないトークンの末尾の & を消す
dropTie :: List String -> List String
dropTie = case _ of
  "|" : xs -> "|" : dropTie xs
  t : xs -> (if SCU.takeRight 1 t == "&" then SCU.dropRight 1 t else t) : xs
  Nil -> Nil

-- | 同じ時刻の音をまとめる (notes は tick 順)
groupsOf :: Array SNote -> Array Group
groupsOf notes = map group (A.groupBy (\a b -> a.tick == b.tick) notes)
  where
  group g =
    let first = NEA.head g
    in { tick: first.tick, len: foldl (\m n -> max m n.len) first.len g, notes: NEA.toArray g }


-- ---------------------------------------------------------------- 重なりの解決
-- | 置いた音符 (placed の id) と重なる他の音符を消す・切り詰める。
-- | メロディは「同じ時刻に始まる音 = 和音 (長さをそろえる)」の並び。join なら同じ時刻の音を残して和音にし、
-- | そうでなければ置き換える。
resolveOverlaps :: Set.Set Int -> Boolean -> Part -> Part
resolveOverlaps placed join p =
  p { notes = if p.rhythm then replaceHits isPlaced p.notes else foldl (giveWay isPlaced join) aligned.notes aligned.spans }
  where
  aligned = alignPlaced isPlaced p.notes
  isPlaced n = Set.member n.id placed

-- | リズムのパート: 置いた打楽器と同じ時刻・同じ打楽器の、前からある音を消す (打楽器どうしは重なってよい)
replaceHits :: (SNote -> Boolean) -> Array SNote -> Array SNote
replaceHits isPlaced notes = A.filter (\n -> isPlaced n || not (Set.member (Tuple n.tick n.drum) keys)) notes
  where
  keys = Set.fromFoldable (map (\n -> Tuple n.tick n.drum) (A.filter isPlaced notes))

-- | メロディのパート: 置いた音どうしの重なりを直す。
-- | 同じ時刻の音は、一番長い音に長さをそろえて 1 つの和音にし、次の和音に食い込む分は切り詰める。
-- | 同じ時刻・同じ高さの音が 2 つあれば、1 つにする。spans は、できた和音の始まり (s) と終わり (e)
alignPlaced :: (SNote -> Boolean) -> Array SNote -> { notes :: Array SNote, spans :: Array { s :: Number, e :: Number } }
alignPlaced isPlaced notes = { notes: A.catMaybes (mapAccumL unique Set.empty (map fit notes)).value, spans }
  where
  placed = A.filter isPlaced notes
  chords = A.sort (A.nub (map _.tick placed)) <#> \t ->
    { s: t, e: t + fromMaybe 0.0 (maximum (map _.len (A.filter (\n -> n.tick == t) placed))) }
  spans = A.mapWithIndex (\i sp -> maybe sp (\next -> sp { e = min sp.e next.s }) (A.index chords (i + 1))) chords
  fit n
    | isPlaced n = maybe n (\sp -> n { len = sp.e - sp.s }) (A.find (\sp -> sp.s == n.tick) spans)
    | otherwise = n
  -- 配列を 1 音ごとに写すと音の数の二乗の時間が掛かるので、残す音に印を付けてから 1 回で集める
  unique seen n
    | not (isPlaced n) = { accum: seen, value: Just n }
    | n.len <= 0.0 || Set.member (Tuple n.tick n.note) seen = { accum: seen, value: Nothing }
    | otherwise = { accum: Set.insert (Tuple n.tick n.note) seen, value: Just n }

-- | 前からある音に、置いた和音 sp の範囲をあけさせる。前から伸びてきている音は、和音の手前で切る。
-- | 同じ時刻に始まる違う高さの音は、join なら長さをそろえて和音に加える。範囲の中で始まるほかの音は消す
giveWay :: (SNote -> Boolean) -> Boolean -> Array SNote -> { s :: Number, e :: Number } -> Array SNote
giveWay isPlaced join notes sp
  | sp.e <= sp.s = notes
  | otherwise = A.mapMaybe yield notes
      where
      pitches = map _.note (A.filter (\n -> isPlaced n && n.tick == sp.s) notes)
      yield n
        | isPlaced n || n.tick + n.len <= sp.s || n.tick >= sp.e = Just n
        | n.tick < sp.s = Just n { len = sp.s - n.tick }
        | n.tick == sp.s && join && not (A.elem n.note pitches) = Just n { len = sp.e - sp.s }
        | otherwise = Nothing

-- | 範囲 [s, e) の音符を消す (休符入力)
clearRange :: Number -> Number -> Part -> Part
clearRange s e p = p { notes = A.mapMaybe f p.notes }
  where
  f n =
    let
      ns = n.tick
      ne = n.tick + n.len
    in
      if ne <= s || ns >= e then Just n
      else if p.rhythm then (if ns < s then Just n else Nothing)
      else if ns < s then Just n { len = s - ns }
      else Nothing

-- ---------------------------------------------------------------- テンポ (tick ⇄ 秒)
tempoSegs :: Array Mml.Tempo -> Array Mml.TempoSeg
tempoSegs = Mml.makeTempoMap

-- | ティック → 秒。テンポ変化を考慮する
tickToSec :: Array Mml.Tempo -> Number -> Number
tickToSec tempos = Mml.toSecWith (tempoSegs tempos)

-- | 秒 → ティック (tickToSec の逆)。テンポ変化を考慮する
secToTick :: Array Mml.Tempo -> Number -> Number
secToTick tempos sec =
  let
    segs = tempoSegs tempos
    g0 = fromMaybe { tick: 0.0, sec: 0.0, spt: 1.0, bpm: Mml.defaultBpm } (A.head segs)
    g = foldl (\acc sg -> if sg.sec <= sec then sg else acc) g0 segs
  in
    g.tick + (sec - g.sec) / g.spt

