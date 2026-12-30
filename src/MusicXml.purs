-- | MusicXML (楽譜ソフトの間で楽譜をやりとりする形式) の読み込み・書き出し
-- |
-- | readTree bytes       → XML の木 (.musicxml / .xml と、圧縮した .mxl)
-- | toScore tree         → { score, title, warnings }   楽譜モデル (Score.Model) に変換
-- | fromMML text opts    → { text, errors }             MusicXML 4.0 (score-partwise)
-- |
-- | 読み込みの流れ
-- |   1. readPart     パートごとに、小節を順に読む (音・強弱・テンポ・繰り返しの記号。時刻は小節の頭から)
-- |   2. playOrder    繰り返し・1 番かっこ・D.C.・D.S.・Coda・Fine を展開して、弾く順の小節の並びにする
-- |   3. performPart  弾く順に音を並べ、タイをつなぐ
-- |   4. lanesOf      声部ごとに MML のパートへ分ける (1 つのパートは、単音か、同じ長さの和音だけ)
-- |
-- | 読み込み時の変換
-- |   - 時刻は 4 分音符 = 48 ティックに直して丸める (5 連符なども、位置のずれは 1 ティック以内)
-- |   - 移調楽器は実際に鳴る高さに直す
-- |   - 強弱記号 = 音量、スタッカート = 短いゲート、スラーとテヌート = 切らないゲート
-- |   - 装飾音 (音価のない小さな音符) は、次の音の頭に短く入れる (次の音がその分短くなる。詳しくは placeGraces)
-- |   - クレッシェンド・ディミヌエンド (くさび形の記号と cresc. dim. の文字) は、音ごとに少しずつ音量を変える (applyDynamics)
-- |   - トリル・モルデント・ターン・トレモロは、実際に弾く音に展開する (expandOrnament)
-- |   - 拍子は曲の先頭のものだけを使う
module MusicXml
  ( Xml
  , readTree
  , looksLikeXml
  , toScore
  , fromMML
  ) where

import Prelude

import Data.Array as A
import Data.Array.NonEmpty as NEA
import Data.Either (Either(..))
import Data.Foldable (any, foldl, maximum)
import Data.Int as Int
import Data.List (List(..), (:))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Number as N
import Data.Set as Set
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Regex (match, replace, split, test) as Re
import Data.String.Regex.Flags (global, ignoreCase, noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Data.Tuple (Tuple(..), snd)
import Effect (Effect)
import Midi (drumToGM, gmToDrum, limitLanes, maxMidiChord, mostCommon, partNames, shiftTempos, velOf, volOf)
import Mml as Mml
import Presets (NamePattern, centerPan, instruments, maxNote)
import Score.Editor.Base (clefOf, drumHeadOf, drumPosOf)
import Score.Model as SM
import UiText as Txt
import Util (at, clampI, clampN, divF, fmtNum, modP, parseNum, sortWithImpl, toN, truncI)

-- ------------------------------------------------------------------ XML の木
-- | XML の要素 1 つ: 名前、属性、文字 (子の要素があれば空)、子の要素
newtype Xml = Xml { name :: String, attrs :: Array { k :: String, v :: String }, text :: String, kids :: Array Xml }

-- | XML を読む本体 (実体は MusicXml.js。圧縮した .mxl もここで開く)。引数は、ファイルのバイト列、失敗したとき、読めたとき
foreign import readTreeImpl :: Array Int -> Effect Unit -> (Xml -> Effect Unit) -> Effect Unit
-- | ファイルの先頭が MusicXML に見えるか
foreign import looksLikeXml :: Array Int -> Boolean

-- | ファイルのバイト列を読んで、XML の木を渡す (読めなければ Nothing)
readTree :: Array Int -> (Maybe Xml -> Effect Unit) -> Effect Unit
readTree bytes k = readTreeImpl bytes (k Nothing) (k <<< Just)

-- | 要素の名前
nameOf :: Xml -> String
nameOf (Xml x) = x.name

-- | 要素に書かれた文字
textOf :: Xml -> String
textOf (Xml x) = x.text

-- | 子の要素すべて (書かれた順)
allKids :: Xml -> Array Xml
allKids (Xml x) = x.kids

-- | 名前が name の子 (全部 / 最初の 1 つ / あるか)
kids :: String -> Xml -> Array Xml
kids name (Xml x) = A.filter (\c -> nameOf c == name) x.kids

-- | 名前が name の最初の子
kid :: String -> Xml -> Maybe Xml
kid name (Xml x) = A.find (\c -> nameOf c == name) x.kids

-- | 名前が name の子があるか
has :: String -> Xml -> Boolean
has name = isJust <<< kid name

-- | 名前をたどった先の要素
path :: Array String -> Xml -> Maybe Xml
path names x = foldl (\m n -> m >>= kid n) (Just x) names

-- | 属性の値
attr :: String -> Xml -> Maybe String
attr k (Xml x) = _.v <$> A.find (\a -> a.k == k) x.attrs

-- | 子の要素に書かれた文字・数・整数
kidText :: String -> Xml -> Maybe String
kidText name x = textOf <$> kid name x

-- | 子の要素に書かれた数 (要素がないか、数でなければ Nothing)
kidNum :: String -> Xml -> Maybe Number
kidNum name x = kidText name x >>= parseNum

-- | 子の要素に書かれた整数 (小数は四捨五入)
kidInt :: String -> Xml -> Maybe Int
kidInt name x = truncI <<< N.round <$> kidNum name x

-- | 属性に書かれた数
attrNum :: String -> Xml -> Maybe Number
attrNum k x = attr k x >>= parseNum

-- | 文字列が正規表現に合うか (大文字と小文字は区別しない)
matches :: String -> String -> Boolean
matches pat = Re.test (Re.unsafeRegex pat Re.ignoreCase)

-- ------------------------------------------------------------------ 変換に使う値
-- | 4 分音符のティック数 (MML と同じ。書き出しの divisions もこの値)
tpq :: Number
tpq = toN Mml.tpq

-- | 強さの指定がない音のベロシティ。MusicXML の dynamics は、これを 100 とする割合
baseVelocity :: Number
baseVelocity = 90.0

-- | 音の切り方: スラー・テヌートは切らない (q8)、スタッカートは半分 (q4)、スタッカーティシモは 4 分の 1 (q2)
qLegato :: Number
qLegato = Mml.qDivisions

-- | スタッカートのゲート
qStaccato :: Number
qStaccato = 4.0

-- | スタッカーティシモのゲート
qStaccatissimo :: Number
qStaccatissimo = 2.0

-- | 強弱記号 → ベロシティ。sf などその音だけの強調は、音量の指定としては扱わない
dynamicVelocity :: String -> Maybe Number
dynamicVelocity mark = _.velocity <$> A.find (\d -> d.mark == mark) instruments.dynamics

-- | 楽器の名前の表 (正規表現 → 番号) から、上から順に調べて最初に合ったものを選ぶ
lookupName :: Array NamePattern -> String -> Maybe Int
lookupName table name = if name == "" then Nothing else _.number <$> A.find (\p -> matches p.pattern name) table

-- | 楽器の指定がない打楽器: 五線の位置 (display-step と display-octave) と符頭の形 (× 印か) → GM のドラム番号
-- | (よく使われるドラム譜の書き方。表は src/Instruments.json の "drumsByPosition")
drumByPosition :: Boolean -> String -> Maybe Int
drumByPosition cross pos = do
  p <- A.find (\d -> d.at == pos) instruments.drumsByPosition
  let n = if cross then p.cross else p.normal
  if n < 0 then Nothing else Just n

-- ================================================================== 読み込み

-- | 楽器の設定 (part-list の score-instrument と midi-instrument)。使わない・書かれていない値は Nothing
type Instrument =
  { id :: String
  , program :: Int -- 音色番号 (0〜127)
  , drumNote :: Maybe Int -- 打楽器の GM のドラム番号
  , volume :: Number -- チャンネル音量 (0〜100)
  , pan :: Int
  , drumChannel :: Boolean -- 打楽器のチャンネル (10) か
  }

-- | 小節の中の音 1 つ。at は小節の頭からの時刻、note か drum のどちらかは -1
type MNote =
  { at :: Number
  , len :: Number
  , note :: Int
  , drum :: Int
  , voice :: String
  , staff :: Int
  , vel :: Number -- 始まりの強さ (音に書かれた指定がなければ、applyDynamics が決めるまで -1)
  , velEnd :: Number -- 終わりの強さ (トレモロなど、細かい音に展開するときに使う)
  , q :: Number -- ゲート (指定がなければ -1)
  , inst :: Int -- 楽器の番号 (Instrument の配列の何番目か)
  , tieStart :: Boolean
  , tieStop :: Boolean
  , step :: Int -- 楽譜に書かれた高さの全音階番号 (移調する前。ドラムは -1)
  , alter :: Int -- 楽譜に書かれた変化 (♯ なら 1)
  , ornament :: Maybe Ornament
  }

-- | 装飾記号。高さは、主な音からの半音の数 (上は正、下は負)
data Ornament
  = Trill { upper :: Int, fromUpper :: Boolean } -- 上の音と交互に。fromUpper なら上の音から始める
  | Mordent Int -- 主な音 → 隣の音 → 主な音
  | Turn { first :: Int, second :: Int, late :: Boolean } -- 主な音を回り込む 4 つの音。late なら、主な音を伸ばしてから
  | Tremolo { unit :: Number, fast :: Boolean, side :: Int } -- 同じ音の連打 (side = 0) か、2 つの音の交互 (1 つ目が 1、2 つ目が 2)

-- | だんだん強く・弱くする記号の、始まりか終わり。up は Just true がクレッシェンド、Just false がディミヌエンド、Nothing が終わり。
-- | words は、終わりの記号がない文字 (cresc. など) か
type Wedge = { at :: Number, number :: String, up :: Maybe Boolean, words :: Boolean }

-- | 弾く順を決める記号。back は繰り返しの終わりで弾く回数 (0 なら記号なし)、ending は「1 番かっこ」の番号
type Marks =
  { forward :: Boolean -- 繰り返しの始まり
  , back :: Int
  , ending :: Array Int
  , endingStop :: Boolean -- かっこの終わり
  , daCapo :: Boolean
  , dalSegno :: Boolean
  , segno :: Boolean
  , coda :: Boolean
  , toCoda :: Boolean -- D.C. / D.S. の後に、ここからコーダへ飛ぶ
  , fine :: Boolean -- D.C. / D.S. の後に、ここで終わる
  }

-- | 記号が何もない小節
noMarks :: Marks
noMarks = { forward: false, back: 0, ending: [], endingStop: false, daCapo: false, dalSegno: false, segno: false, coda: false, toCoda: false, fine: false }

-- | 2 つのパートの同じ小節の記号を合わせる (記号は一番上のパートだけに書かれていることが多い)
mergeMarks :: Marks -> Marks -> Marks
mergeMarks a b =
  { forward: a.forward || b.forward
  , back: max a.back b.back
  , ending: if A.null a.ending then b.ending else a.ending
  , endingStop: a.endingStop || b.endingStop
  , daCapo: a.daCapo || b.daCapo
  , dalSegno: a.dalSegno || b.dalSegno
  , segno: a.segno || b.segno
  , coda: a.coda || b.coda
  , toCoda: a.toCoda || b.toCoda
  , fine: a.fine || b.fine
  }

-- | 小節ごとに集めるもの (読む途中の Reading と、読み終えた Measure の両方が持つ)
type InMeasure r =
  ( dynamics :: Array { at :: Number, vel :: Number } -- 強弱の指定 (音に当てはめるのは、パートを読み終えてから)
  , wedges :: Array Wedge
  , tempos :: Array { at :: Number, bpm :: Number }
  , marks :: Marks
  , dropped :: { grace :: Int, drums :: Int } -- 省いた音の数
  | r
  )

-- | 読み取った小節 1 つ
type Measure = { len :: Number, notes :: Array MNote | InMeasure () }

-- | パート全体に 1 つずつある項目 (パートを読む間も、読み終えた後も使う)
type InPart r =
  ( meters :: Array { index :: Int, meter :: SM.Meter } -- 拍子の指定 (小節の番号つき)
  , key :: Maybe Int -- 最初の調号 (実音に直したもの)
  , clefs :: Map.Map Int String -- 五線の番号 → 最初の音部記号
  , shared :: Set.Set String -- 2 つの五線で同じ番号を使っている声部
  | r
  )

-- | 読み取ったパート 1 つ
type RPart = { insts :: Array Instrument, measures :: Array Measure | InPart () }

-- | 小節を読む途中の状態。上の段は小節をまたいで持ち続けるもの、下の段は小節ごとに作り直すもの
type Reading =
  { divisions :: Number -- duration の単位 (4 分音符 1 つの数)
  , transpose :: Int -- 書かれた音から実音への半音の数 (移調楽器)
  , fifths :: Int -- 今の調号 (書かれたまま。トリルの隣の音を決めるのに使う)
  , slurs :: Map.Map String String -- かかっているスラー (番号 → 声部)
  , index :: Int -- 小節の番号
  -- 小節ごと
  , cursor :: Number -- 今の時刻 (小節の頭からのティック)
  , end :: Number -- cursor が一番進んだところ (= 小節の長さ)
  , chordAt :: Number -- 直前の音の始まり (和音の 2 つ目からの音を、ここに置く)
  , voiceEnds :: Map.Map String Number -- 声部 → 最後の音か休符の終わり
  , notes :: List MNote -- 読んだ音 (新しい順。配列の末尾に足すと、長い小節で遅いため)
  , graces :: Array Grace -- まだ置いていない装飾音 (次の音を待っている)
  , stolen :: Number -- 今の音 (和音) の頭から、装飾音に使った長さ
  | InPart (InMeasure ())
  }

-- | 装飾音 1 つ (和音なら、同時に鳴る音をまとめて 1 つ)。at と len は置くときに決める
type Grace =
  { voice :: String
  , notes :: Array MNote
  , long :: Maybe Number -- 長い前打音 (斜線のないもの) に書かれた音符の長さ
  , early :: Boolean -- 前の音の終わりに入れる指定があるか (後打音)
  }

-- | MusicXML の木を楽譜モデルに変換する。title は曲名 (書かれていれば)
toScore :: Xml -> { maxParts :: Int } -> Either String { score :: SM.Score, title :: Maybe String, warnings :: Array String }
toScore root opts
  | not (A.elem (nameOf root) [ "score-partwise", "score-timewise" ]) = Left Txt.musicXml.notMusicXml
  | otherwise =
      let
        infos = maybe [] (kids "score-part") (kid "part-list" root)
        info id = A.find (\p -> attr "id" p == Just id) infos
      in
        buildScore opts (titleOf root) (map (\p -> readPart (instrumentsOf (info p.id)) p.measures) (partsOf root))

-- | 曲名 (作品名か楽章名)
titleOf :: Xml -> Maybe String
titleOf root = A.find (_ /= "") (A.mapMaybe identity [ textOf <$> path [ "work", "work-title" ] root, kidText "movement-title" root ])

-- | パートごとの小節の並び。小節ごとにパートを並べた形 (score-timewise) は、パートごとに直す
partsOf :: Xml -> Array { id :: String, measures :: Array Xml }
partsOf root
  | nameOf root == "score-partwise" = map (\p -> { id: idOf p, measures: kids "measure" p }) (kids "part" root)
  | otherwise =
      let
        measures = kids "measure" root
        ids = A.nub (A.concatMap (map idOf <<< kids "part") measures)
        empty = Xml { name: "part", attrs: [], text: "", kids: [] }
      in
        map (\id -> { id, measures: map (\m -> fromMaybe empty (A.find (\p -> idOf p == id) (kids "part" m))) measures }) ids

-- | 要素の id 属性 (なければ "")
idOf :: Xml -> String
idOf = fromMaybe "" <<< attr "id"

-- | パートの楽器。音色番号がなければ、楽器やパートの名前から推定する (分からなければピアノ)
instrumentsOf :: Maybe Xml -> Array Instrument
instrumentsOf Nothing = [ { id: "", program: 0, drumNote: Nothing, volume: 100.0, pan: centerPan, drumChannel: false } ]
instrumentsOf (Just part) = if A.null named then [ one "" "" ] else map (\s -> one (idOf s) (nameText s)) named
  where
  named = kids "score-instrument" part
  partName = fromMaybe "" (kidText "part-name" part)
  nameText s = fromMaybe "" (kidText "instrument-sound" s) <> " " <> fromMaybe "" (kidText "instrument-name" s)
  midis = kids "midi-instrument" part
  one id name =
    let
      midi = A.find (\m -> idOf m == id) midis
      get k = midi >>= kidNum k
      -- 楽器の名前で見つからなければ、パートの名前で探す
      byName table = case lookupName table (S.trim name) of
        Just n -> Just n
        Nothing -> lookupName table partName
    in
      { id
      , program: case get "midi-program" of
          -- MusicXML の番号は 1 から、MML と MIDI の番号は 0 から始まる
          Just n -> clampI 0 maxNote (truncI n - 1)
          Nothing -> fromMaybe 0 (byName instruments.programsByName)
      , drumNote: case get "midi-unpitched" of
          Just n -> Just (truncI n - 1)
          Nothing -> byName instruments.drumsByName
      , volume: fromMaybe 100.0 (get "volume")
      , pan: clampI 0 maxNote (centerPan + truncI (N.round (fromMaybe 0.0 (get "pan") * toN centerPan / 90.0))) -- 左 -90°〜右 90°
      , drumChannel: get "midi-channel" == Just 10.0
      }

-- ---------------------------------------------------------------- パートを読む
-- | パートの小節を順に読む
readPart :: Array Instrument -> Array Xml -> RPart
readPart insts xs =
  let
    r = foldl step { st: initial, out: Nil } xs
  in
    { insts, measures: applyDynamics (A.reverse (A.fromFoldable r.out)), meters: r.st.meters, key: r.st.key, clefs: r.st.clefs, shared: r.st.shared }
  where
  initial =
    { divisions: 1.0, transpose: 0, fifths: 0, slurs: Map.empty, meters: [], key: Nothing, clefs: Map.empty, shared: Set.empty, index: 0
    , cursor: 0.0, end: 0.0, chordAt: 0.0, voiceEnds: Map.empty, notes: Nil, dynamics: [], wedges: [], tempos: [], marks: noMarks, dropped: { grace: 0, drums: 0 }, graces: [], stolen: 0.0
    }
  step acc x =
    let
      -- 小節ごとの値だけを初めに戻す (分解能・移調・スラーなどは、前の小節から続く)
      st0 = acc.st { cursor = 0.0, end = 0.0, chordAt = 0.0, voiceEnds = Map.empty, notes = Nil, dynamics = [], wedges = [], tempos = [], marks = noMarks, dropped = { grace: 0, drums: 0 }, graces = [], stolen = 0.0 }
      read = foldl (readElement insts) st0 (allKids x)
      -- 小節の終わりに残った装飾音は、その声部の最後の音の終わりに入れる
      st = gracesBefore (\v -> Map.lookup v read.voiceEnds) read
    in
      { st: st { index = st.index + 1 }
      , out: { len: st.end, notes: A.reverse (A.fromFoldable st.notes), dynamics: st.dynamics, wedges: st.wedges, tempos: st.tempos, marks: st.marks, dropped: st.dropped } : acc.out
      }

-- | 小節の中の要素 1 つを読む。cursor が今の時刻で、音符と forward で進み、backup で戻る (2 つ目の声部を書くとき)
readElement :: Array Instrument -> Reading -> Xml -> Reading
readElement insts st x = case nameOf x of
  "note" -> readNote insts st x
  "attributes" -> readAttributes st x
  "backup" -> st { cursor = max 0.0 (st.cursor - duration st x) }
  "forward" -> advance (duration st x) st
  "direction" -> readDirection st x
  "sound" -> readSound st.cursor st x
  "barline" -> readBarline st x
  _ -> st

-- | duration をティックに直す
duration :: Reading -> Xml -> Number
duration st x = max 0.0 (fromMaybe 0.0 (kidNum "duration" x)) * tpq / st.divisions

-- | 読んでいる位置を len だけ進める (小節の終わりも、必要なら延ばす)
advance :: Number -> Reading -> Reading
advance len st = let c = st.cursor + len in st { cursor = c, end = max st.end c }

-- | 分解能・調号・拍子・音部記号・移調
readAttributes :: Reading -> Xml -> Reading
readAttributes st x =
  let
    transpose = maybe st.transpose (\t -> fromMaybe 0 (kidInt "chromatic" t) + 12 * fromMaybe 0 (kidInt "octave-change" t)) (kid "transpose" x)
    -- 調号も実音に直す (半音 1 つの移動は、♯ 7 つ分)
    concert k = if transpose `mod` 12 == 0 then k else let c = modP (k + 7 * transpose) 12 in if c > 6 then c - 12 else c
    meter = do
      t <- kid "time" x
      den <- kidInt "beat-type" t
      -- 拍子の分子は 3+2 のように足し算で書かれることがある
      num <- foldl (\a b -> (+) <$> a <*> Int.fromString (S.trim b)) (Just 0) <<< S.split (S.Pattern "+") =<< kidText "beats" t
      if A.elem den SM.meterDens && num >= 1 && num <= SM.maxMeterNum then Just { index: st.index, meter: { num, den } } else Nothing
    -- 音部記号は、五線ごとに最初のものだけを使う (曲の途中で変わっても、MML のパートには 1 つしか付けられない)
    clef m c =
      let staff = maybe 1 truncI (attrNum "number" c)
      in if Map.member staff m then m else Map.insert staff (fromMaybe "" (kidText "sign" c)) m
  in
    st
      { divisions = maybe st.divisions (\d -> if d > 0.0 then d else st.divisions) (kidNum "divisions" x)
      , transpose = transpose
      , fifths = fromMaybe st.fifths (kid "key" x >>= kidInt "fifths")
      -- 調号も、最初に出てきたものを使う
      , key = case st.key of
          Nothing -> clampI (-SM.maxKeyAccs) SM.maxKeyAccs <<< concert <$> (kid "key" x >>= kidInt "fifths")
          k -> k
      , meters = st.meters <> A.fromFoldable meter
      , clefs = foldl clef st.clefs (kids "clef" x)
      }

-- | 演奏記号 (強弱・速度・セーニョ・コーダ・D.C. など)。記号の時刻は offset だけずれることがある
readDirection :: Reading -> Xml -> Reading
readDirection st x =
  let
    when' = max 0.0 (st.cursor + maybe 0.0 (_ * (tpq / st.divisions)) (kidNum "offset" x))
    types = A.concatMap allKids (kids "direction-type" x)
    marked = foldl (readMark when') st types
    -- 演奏のための指定 (sound) があれば、記号から読んだ速度・強弱・行き先より優先する
    sounds = kids "sound" x
    hasAttr k = any (isJust <<< attr k) sounds
    base = marked
      { tempos = if hasAttr "tempo" then st.tempos else marked.tempos
      , dynamics = if hasAttr "dynamics" then st.dynamics else marked.dynamics
      }
  in
    foldl (readSound when') base sounds

-- | 記号 1 つ (direction-type の中の要素)
readMark :: Number -> Reading -> Xml -> Reading
readMark when' st x = case nameOf x of
  "dynamics" -> case A.head (A.mapMaybe (dynamicVelocity <<< nameOf) (allKids x)) of
    Just vel -> st { dynamics = A.snoc st.dynamics { at: when', vel } }
    Nothing -> st
  "metronome" -> maybe st (\bpm -> st { tempos = A.snoc st.tempos { at: when', bpm } }) (metronomeBpm x)
  -- くさび形の記号。number は、同時に 2 つ以上あるときに始まりと終わりを対応させる番号
  "wedge" -> case attr "type" x of
    Just "crescendo" -> wedge (fromMaybe "1" (attr "number" x)) (Just true) false
    Just "diminuendo" -> wedge (fromMaybe "1" (attr "number" x)) (Just false) false
    Just "stop" -> wedge (fromMaybe "1" (attr "number" x)) Nothing false
    _ -> st
  "segno" -> st { marks = st.marks { segno = true } }
  "coda" -> st { marks = st.marks { coda = true } }
  -- 文字で書かれた指示。書き方がいろいろあるので、よく使われる書き方を正規表現で調べる
  "words"
    | matches "^\\W*(d\\.?\\s?c\\.|d\\.?\\s?c$|da\\s?capo)" t -> st { marks = st.marks { daCapo = true } }
    | matches "^\\W*(d\\.?\\s?s\\.|d\\.?\\s?s$|dal\\s?segno)" t -> st { marks = st.marks { dalSegno = true } }
    | matches "^\\W*(to|al)\\s+coda\\W*$" t -> st { marks = st.marks { toCoda = true } }
    | matches "^\\W*fine\\W*$" t -> st { marks = st.marks { fine = true } }
    | matches "^\\W*(cresc|rinforz)" t -> wedge "" (Just true) true
    | matches "^\\W*(dim(\\b|in)|decresc)" t -> wedge "" (Just false) true
  _ -> st
  where
  t = textOf x
  wedge number up words = st { wedges = A.snoc st.wedges { at: when', number, up, words } }

-- | メトロノーム記号 (♩. = 60 など) → 1 分あたりの 4 分音符の数。「約 60」「60-66」のような書き方は、最初の数を使う
metronomeBpm :: Xml -> Maybe Number
metronomeBpm x = do
  unit <- kidText "beat-unit" x >>= noteTypeTicks
  text <- kidText "per-minute" x
  n <- join (NEA.head <$> Re.match (Re.unsafeRegex "\\d+(\\.\\d+)?" Re.noFlags) text) >>= parseNum
  let dots = A.length (kids "beat-unit-dot" x)
  if n > 0.0 then Just (n * unit * (2.0 - N.pow 0.5 (toN dots)) / tpq) else Nothing

-- | 音符の種類の名前と、長さ (ティック)
noteTypes :: Array (Tuple String Number)
noteTypes =
  [ Tuple "breve" (tpq * 8.0), Tuple "whole" (tpq * 4.0), Tuple "half" (tpq * 2.0), Tuple "quarter" tpq, Tuple "eighth" (tpq / 2.0)
  , Tuple "16th" (tpq / 4.0), Tuple "32nd" (tpq / 8.0), Tuple "64th" (tpq / 16.0)
  ]

-- | 音符の種類の名前 (quarter など) → 長さ (ティック)。知らない名前は Nothing
noteTypeTicks :: String -> Maybe Number
noteTypeTicks name = snd <$> A.find (\(Tuple n _) -> n == name) noteTypes

-- | dynamics 属性 (強さ) → ベロシティ。0 以下は、楽譜ソフトが「指定なし」の意味で書くことがあるので使わない
velocityAttr :: Xml -> Maybe Number
velocityAttr x = case attrNum "dynamics" x of
  Just d | d > 0.0 -> Just (d * baseVelocity / 100.0)
  _ -> Nothing

-- | 演奏のための指定 (sound): テンポ、強弱、繰り返しの行き先
readSound :: Number -> Reading -> Xml -> Reading
readSound when' st x =
  let
    -- D.C. などは、値が "no" でなければ指示があるとみなす (繰り返しの名前が値になっていることもある)
    on k = maybe false (_ /= "no") (attr k x)
    m = st.marks
  in
    st
      -- テンポと強弱は、時刻 (when') を付けて足していく。繰り返しの印 (marks) は、小節に 1 つでもあればオンのまま
      { tempos = case attrNum "tempo" x of
          Just bpm | bpm > 0.0 -> A.snoc st.tempos { at: when', bpm }
          _ -> st.tempos
      , dynamics = maybe st.dynamics (\vel -> A.snoc st.dynamics { at: when', vel }) (velocityAttr x)
      , marks = m
          { daCapo = m.daCapo || on "dacapo"
          , dalSegno = m.dalSegno || on "dalsegno"
          , segno = m.segno || on "segno"
          , coda = m.coda || on "coda"
          , toCoda = m.toCoda || on "tocoda"
          , fine = m.fine || on "fine"
          }
      }

-- | 小節線: 繰り返しと、1 番かっこ・2 番かっこ
readBarline :: Reading -> Xml -> Reading
readBarline st x = foldl one st (allKids x)
  where
  one s e =
    let m = s.marks
    in case nameOf e, attr (if nameOf e == "repeat" then "direction" else "type") e of
      "repeat", Just "forward" -> s { marks = m { forward = true } }
      "repeat", Just "backward" -> s { marks = m { back = max 2 (maybe 2 truncI (attrNum "times" e)) } }
      "ending", Just "start" ->
        let nums = A.mapMaybe (Int.fromString <<< S.trim) (Re.split (Re.unsafeRegex "[,.\\s]+" Re.noFlags) (fromMaybe "" (attr "number" e)))
        in s { marks = m { ending = if A.null nums then [ 1 ] else nums } }
      "ending", Just _ -> s { marks = m { endingStop = true } }
      "segno", _ -> s { marks = m { segno = true } }
      "coda", _ -> s { marks = m { coda = true } }
      _, _ -> s

-- | 音符か休符を 1 つ読む。装飾音は長さを持たないので、ふつうの音と分けて扱う
readNote :: Array Instrument -> Reading -> Xml -> Reading
readNote insts st x
  | not (has "grace" x) = readPlainNote insts st x
  | has "rest" x || has "cue" x = st
  | otherwise = readGrace insts st x

-- | ふつうの音符か休符を 1 つ読む。和音の 2 つ目からの音 (chord) は、直前の音と同じ時刻に置く。
-- |
-- | 状態は、書かれた順に少しずつ作り直していく:
-- |   st1 スラーの始まり・終わりを反映、st2 声部の終わりの時刻を記録、st3 時刻を進める、st4 前にためた装飾音を置く
readPlainNote :: Array Instrument -> Reading -> Xml -> Reading
readPlainNote insts st0 x =
  let
    chord = has "chord" x
    len = duration st0 x
    start = if chord then st0.chordAt else st0.cursor
    -- 和音の 2 つ目からの音は、装飾音に使った長さ (stolen) を最初の音とそろえる
    st1 = readSlurs voice (if chord then st0 else st0 { stolen = 0.0 }) x
    slurred = any (_ == voice) (Map.values st1.slurs)
    -- 声部が前の音の終わりより前に戻っていれば、別の五線と同じ番号を使っている
    overlaps = not chord && maybe false (\e -> start < e - 0.5) (Map.lookup voice st1.voiceEnds)
    st2 = st1
      { voiceEnds = Map.insertWith max voice (start + len) st1.voiceEnds
      , shared = if overlaps then Set.insert voice st1.shared else st1.shared
      , chordAt = start
      }
    st3 = if chord then st2 else advance len st2
    sounding = len > 0.0 && not (has "rest" x) && not (has "cue" x)
  in
    -- 装飾音の次が休符なら、前の音の終わりに入れる
    if not sounding then if chord then st3 else gracesBefore (at' start voice) st3
    else case pitchOf insts st3.transpose x of
      Nothing -> st3 { dropped = st3.dropped { drums = st3.dropped.drums + 1 } }
      Just p ->
        let
          -- 和音の連打の印は、最初の音にだけ書かれる
          ornament = case ornamentOf st3 p start x, st3.notes of
            Nothing, prev : _ | chord -> case prev.ornament of
              Just (Tremolo t) -> Just (Tremolo t)
              _ -> Nothing
            o, _ -> o
          n = (noteAt x p start len slurred) { ornament = ornament }
          st4 = if chord then st3 else placeGraces n st3
        in
          st4 { notes = n { at = start + st4.stolen, len = len - st4.stolen } : st4.notes }
  where
  voice = voiceNumber x

-- | 装飾音を 1 つ読む。どの音に付くかは次の音が決まるまで分からないので、graces にためておく (置くのは placeGraces)。
-- | 和音の装飾音は、直前にためたものに音を足す
readGrace :: Array Instrument -> Reading -> Xml -> Reading
readGrace insts st0 x =
  let
    st = readSlurs voice st0 x
    grace = kid "grace" x
    -- grace 要素の属性。slash 斜線の付いた短い前打音、steal-time-previous 前の音の時間を使う (= 後打音)
    mark k = grace >>= attr k
    -- 和音の装飾音は、直前の装飾音に音を足す
    add p =
      -- 時刻と長さは 0 にしておき、本体の音が決まってから割り振る。long は書かれた長さ、
      -- early は前の音の後ろに入れるか (斜線つきと後打音は、書かれた長さを使わず短く弾く)
      let n = noteAt x p 0.0 0.0 (any (_ == voice) (Map.values st.slurs))
      in case A.unsnoc st.graces of
        Just { init, last } | has "chord" x -> A.snoc init last { notes = A.snoc last.notes n }
        _ -> A.snoc st.graces
          { voice
          , notes: [ n ]
          , long: if mark "slash" == Just "yes" || isJust (mark "steal-time-previous") then Nothing else kidText "type" x >>= noteTypeTicks
          , early: isJust (mark "steal-time-previous")
          }
  in
    case pitchOf insts st.transpose x of
      Just p -> st { graces = add p }
      -- 対応する音のない打楽器は、省いた数に数える
      Nothing -> st { dropped = st.dropped { drums = st.dropped.drums + 1 } }
  where
  voice = voiceNumber x

-- | 音符の声部の番号 (書かれていなければ 1)
voiceNumber :: Xml -> String
voiceNumber x = fromMaybe "1" (kidText "voice" x)

-- | 音符の要素から、小節の中の音 1 つを作る。start は小節の頭からの時刻、slurred はスラーの中か。
-- | ゲート (q) は、短く切る記号・つなげる記号の順に調べ、どれもなければパートの既定 (-1)
noteAt :: Xml -> Pitch -> Number -> Number -> Boolean -> MNote
noteAt x p start len slurred =
  { at: start
  , len
  , note: p.note
  , drum: p.drum
  , voice: voiceNumber x
  , staff: fromMaybe 1 (kidInt "staff" x)
  , vel: fromMaybe (-1.0) (velocityAttr x)
  , velEnd: -1.0
  , step: p.step
  , alter: p.alter
  , ornament: Nothing
  -- 鳴らす長さの割合。記号がなければ -1 (パートの設定に従う)
  , q:
      if A.elem "staccatissimo" articulations || A.elem "spiccato" articulations then qStaccatissimo
      else if A.elem "staccato" articulations then qStaccato
      else if slurred || A.elem "tenuto" articulations || A.elem "detached-legato" articulations then qLegato
      else -1.0
  , inst: p.inst
  , tieStart: A.elem "start" ties
  , tieStop: A.elem "stop" ties
  }
  where
  -- 音の切り方の記号 (スタッカートなど) と、タイの始まり・終わり
  articulations = A.concatMap (map nameOf <<< A.concatMap allKids <<< kids "articulations") (kids "notations" x)
  ties = A.mapMaybe (attr "type") (kids "tie" x)

-- ---------------------------------------------------------------- 装飾音
-- | 短い装飾音 1 つの長さ (32 分音符)
graceTicks :: Number
graceTicks = tpq / 8.0

-- | 装飾音に使ってよいのは、その音を短くされる音の長さの半分まで
graceShare :: Number
graceShare = 0.5

-- | 長さ len の音から count 個の短い装飾音を取るときの、1 つの長さ (1 ティックより短くなるなら 0)
graceLen :: Number -> Int -> Number
graceLen len count = min graceTicks (N.floor (len * graceShare / toN count))

-- | 装飾音を、時刻 start から 1 つ len ティックずつ並べた音 (和音の装飾音は、同じ時刻に置く)
graceNotes :: Number -> Number -> Array Grace -> Array MNote
graceNotes start len = A.concat <<< A.mapWithIndex (\i g -> map (_ { at = start + toN i * len, len = len }) g.notes)

-- | 主な音 n の前に書かれた装飾音を置く。
-- |   - 普通は拍の頭に置いて、n をその分だけ遅らせる (遅らせる長さが stolen)
-- |   - 1 つだけで斜線がなければ長い前打音とみなし、書かれた長さで弾く (n の半分まで)
-- |   - 後打音の指定があるときや、n が前の音からタイで続いているときは、前の音の終わりに入れる
-- |   - ドラムは、主な音の拍がずれないように、直前に入れる
-- |
-- | 例 (4 分音符 = 48 ティックの音に、短い装飾音が 1 つ):
-- |   装飾音 0〜6、主な音 6〜48。次の音の時刻は変わらない
-- | 主な音そのものは、呼び出した readNote が stolen の分だけ遅らせて短くする (和音なら、どの音も同じだけ)
placeGraces :: MNote -> Reading -> Reading
placeGraces n st =
  if A.null mine then st
  else if n.drum >= 0 then put (n.at - total graceTicks) graceTicks st
  else if (n.tieStop && not tied) || each < 1.0 then before
  else if (A.any _.early mine || endsTrill) && before.dropped.grace == st.dropped.grace then before
  else put n.at each st { stolen = total each }
  where
  -- この音と同じ声部の装飾音。別の声部の装飾音は、graces に残しておく
  mine = A.filter (\g -> g.voice == n.voice) st.graces
  -- 前の音の終わりに入れた結果。入れられずに省いたかどうかは、dropped が増えたかで分かる
  -- (後打音の指定があっても前の音がなければ、普通の装飾音として拍の頭に置く)
  before = gracesBefore (at' n.at n.voice) st
  total len = len * toN (A.length mine)
  -- トリルの後の 2 つ以上の装飾音は、トリルの結びの音なので、トリルの終わりに入れる
  endsTrill = A.length mine > 1 && any (\m -> m.voice == n.voice && N.abs (m.at + m.len - n.at) < 0.5 && isTrill m) st.notes
  isTrill m = case m.ornament of
    Just (Trill _) -> true
    _ -> false
  -- 装飾音から n へタイでつながっているか
  tied = A.any (A.any _.tieStart <<< _.notes) mine
  -- 装飾音 1 つの長さ
  each = case mine of
    [ { long: Just len } ] -> min len (N.floor (n.len * graceShare))
    _ -> graceLen n.len (A.length mine)
  -- 時刻 start から 1 つ len ティックで置き、graces から取り除く (notes は新しい順なので、前に足す)
  put start len s = s
    { notes = foldl (flip Cons) s.notes (graceNotes start len mine)
    , graces = A.filter (\g -> g.voice /= n.voice) s.graces
    }

-- | gracesBefore に渡す時刻: 声部 voice だけを時刻 t に置く
at' :: Number -> String -> String -> Maybe Number
at' t voice v = if v == voice then Just t else Nothing

-- | 残っている装飾音を、時刻 timeOf (声部ごと。Nothing の声部はそのまま残す) で終わる前の音の終わりに入れる
-- | (前の音がその分短くなる)。前の音がないか、短くできなければ省く
gracesBefore :: (String -> Maybe Number) -> Reading -> Reading
gracesBefore timeOf st = foldl one st { graces = A.filter (not <<< isJust <<< timeOf <<< _.voice) st.graces } (A.nub (map _.voice picked))
  where
  picked = A.filter (isJust <<< timeOf <<< _.voice) st.graces
  one s voice =
    let
      mine = A.filter (\g -> g.voice == voice) picked
      end = fromMaybe 0.0 (timeOf voice)
      -- ちょうど end で終わる、同じ声部の音 (和音なら全部)。
      -- タイで次へ続く音は、短くするとタイが切れるので使わない
      isPrev m = m.voice == voice && m.drum < 0 && not m.tieStart && N.abs (m.at + m.len - end) < 0.5
      -- 和音の中で一番短い音に合わせる
      each = foldl (\e m -> if isPrev m then min e (graceLen m.len (A.length mine)) else e) graceTicks s.notes
      total = each * toN (A.length mine)
    in
      if each < 1.0 || not (any isPrev s.notes) then s { dropped = s.dropped { grace = s.dropped.grace + foldl (\c g -> c + A.length g.notes) 0 mine } }
      else s { notes = foldl (flip Cons) (map (\m -> if isPrev m then m { len = m.len - total } else m) s.notes) (graceNotes (end - total) each mine) }

-- ---------------------------------------------------------------- 強弱
-- | 行き先の強さが書かれていないクレッシェンド・ディミヌエンドで変える量 (ベロシティ。強弱記号 1 段くらい)
wedgeStep :: Number
wedgeStep = 16.0

-- | 強弱記号のない所で終わるとき、この長さ (4 分音符) まで後の強弱記号を行き先とみなす
wedgeReach :: Number
wedgeReach = tpq

-- | cresc. などの文字が効く長さの上限 (4 分音符 16 個) と、行き先のないときの長さ (同 8 個)
wordsReach :: Number
wordsReach = tpq * 16.0

-- | 行き先の強弱記号が wordsReach の中にないとき、cresc. などの変化にかける長さ
wordsLen :: Number
wordsLen = tpq * 8.0

-- | 強さが変わる区間。t0 から t1 へ、v0 から v1 まで少しずつ変わり、その後は v1 が続く (強弱記号は t0 = t1)
type Ramp = { t0 :: Number, t1 :: Number, v0 :: Number, v1 :: Number }

-- | 強弱記号とクレッシェンド・ディミヌエンドを、パートの全部の音に当てはめる。
-- | 小節をまたぐことが多いので、パートを読み終えてから、書かれた順の通しの時刻で計算する
-- | (繰り返しを展開する前なので、繰り返した所も同じ強弱になる)。
-- |   - 行き先は、終わりのすぐ近くにある強弱記号 (p < f なら f)。ないか、向きが逆なら wedgeStep だけ変える
-- |   - 音に直接書かれた強さ (dynamics 属性) は、そのまま使う
applyDynamics :: Array Measure -> Array Measure
applyDynamics ms = A.zipWith (\t m -> m { notes = map (withVel t) m.notes }) starts ms
  where
  -- 小節の始まりの、書かれた順の通しの時刻
  starts = A.cons 0.0 (A.scanl (\t m -> t + m.len) 0.0 ms)
  -- 強弱記号を通しの時刻に直して、早い順に並べる。記号は小節の中の時刻で書かれているので、小節の始まりを足す
  dyns = sortWithImpl (\a b -> a.at - b.at) (A.concat (A.zipWith (\t m -> map (\d -> d { at = t + d.at }) m.dynamics) starts ms))
  -- くさび形の記号も同じように直し、範囲 → 強さの区間の順に変える (1 回だけ計算し、全部の音で使う)
  ramps = rampsOf dyns (wedgeSpans dyns (A.concat (A.zipWith (\t m -> map (\w -> w { at = t + w.at }) m.wedges) starts ms)))
  -- 音の始まりと終わりの強さを決める (t は小節の始まり)。終わりの強さは、トレモロなどを細かい音に分けるときに、だんだん変えるのに使う
  withVel t n
    -- 音に直接書かれた強さは、記号より優先する
    | n.vel >= 0.0 = n { velEnd = n.vel }
    -- 終わりの強さは、次の音と同時に始まる強弱記号を拾わないように、終わりの直前で見る
    | otherwise = n { vel = levelAt ramps (max t (t + n.at)), velEnd = levelAt ramps (max t (t + n.at + n.len - 1.0)) }

-- | クレッシェンド・ディミヌエンド 1 つの範囲 (up はクレッシェンドか)
type Span = { t0 :: Number, t1 :: Number, up :: Boolean }

-- | くさび形の記号の始まりと終わりを組にする (同じ番号のうち、先に始まったものから閉じる)。閉じられていないものは wordsLen の長さとみなす。
-- | 文字 (cresc. など) の終わりは、次の強弱記号か、次の別の記号の始まり。それが遠ければ、やはり wordsLen にする
wedgeSpans :: Array { at :: Number, vel :: Number } -> Array Wedge -> Array Span
wedgeSpans dyns marks = r.done <> map (\w -> span w (w.at + wordsLen)) r.open
  where
  -- 同じ時刻なら、前の記号の終わりを先に見る
  wedges = sortWithImpl (\a b -> if a.at /= b.at then a.at - b.at else order a - order b) marks
  order w = if isJust w.up then 1.0 else 0.0
  -- 記号 w の範囲を、終わりを t1 として作る
  span w t1 = { t0: w.at, t1, up: w.up == Just true }
  -- open は始まったままの記号 (早い順)、done は組にできた範囲
  r = foldl step { open: [], done: [] } (A.mapWithIndex Tuple wedges)
  step acc (Tuple i w)
    -- 文字の記号には終わりの印がないので、その場で終わりを決める
    | w.words = acc { done = A.snoc acc.done (span w (wordsEnd i w)) }
    -- くさび形の始まり: 終わりの印が来るまで置いておく
    | isJust w.up = acc { open = A.snoc acc.open w }
    -- くさび形の終わり: 同じ番号の始まりと組にする。始まりのない終わりは無視する
    | otherwise = case A.findIndex (\o -> o.number == w.number) acc.open of
        Just k -> acc
          { open = fromMaybe acc.open (A.deleteAt k acc.open)
          , done = acc.done <> maybe [] (\o -> [ span o w.at ]) (A.index acc.open k)
          }
        Nothing -> acc
  -- i は並べた中での番号。自分より後ろの記号だけを見る。強弱記号も次の記号もなければ next は無限大になり、wordsLen を使う
  wordsEnd i w =
    let
      next = foldl min N.infinity $ A.catMaybes
        [ _.at <$> A.find (\d -> d.at > w.at) dyns
        , _.at <$> A.find (\o -> isJust o.up && o.at > w.at) (A.drop (i + 1) wedges)
        ]
    in if next - w.at <= wordsReach then next else w.at + wordsLen

-- | 強弱記号と、クレッシェンドなどの範囲を、強さの変わる区間にして、新しい順に並べる。
-- | 同じ時刻なら、強弱記号を先に入れる (p と < が同時なら、p から始まる)
-- | 区間の始まりの強さは「それまでの区間から決まる強さ」なので、早い順に 1 つずつ、前の結果 (rs) を見ながら足していく。
-- | 新しい順に持つのは、levelAt が、最後に始まった区間から探せるようにするため
rampsOf :: Array { at :: Number, vel :: Number } -> Array Span -> List Ramp
rampsOf dyns spans = foldl add Nil (sortWithImpl (\a b -> a.t0 - b.t0) (map (\d -> { t0: d.at, t1: d.at, to: Just d.vel, up: true }) dyns <> map (\w -> { t0: w.t0, t1: w.t1, to: Nothing, up: w.up }) spans))
  where
  add rs x = case x.to of
    -- 強弱記号: 長さのない区間にする (そこから先は、ずっと v)
    Just v -> { t0: x.t0, t1: x.t0, v0: v, v1: v } : rs
    -- クレッシェンドなど: いまの強さ v0 から、行き先の強さ v1 まで変える
    Nothing ->
      let
        v0 = levelAt rs x.t0
        -- 行き先の候補: 範囲の中か、終わりのすぐ後 (wedgeReach まで) の最初の強弱記号
        goal = A.find (\d -> d.at > x.t0 && d.at <= x.t1 + wedgeReach) dyns
        -- 行き先がないときの強さ (1 段だけ変える。ベロシティの範囲は超えない)
        step = clampN 1.0 (toN maxNote) (if x.up then v0 + wedgeStep else v0 - wedgeStep)
        -- 候補の向きが記号と合うときだけ使う (< の先に、より弱い記号があれば、1 段だけ強くしてからその記号に従う)
        v1 = case goal of
          Just d | (d.vel > v0) == x.up && d.vel /= v0 -> d.vel
          _ -> step
      in
        -- 行き先の記号が範囲の途中にあれば、そこで終わる
        { t0: x.t0, t1: max x.t0 (min x.t1 (maybe x.t1 _.at goal)), v0, v1 } : rs

-- | 時刻 t の強さ (最後に始まった区間の値。何も書かれていない間は baseVelocity)
levelAt :: List Ramp -> Number -> Number
levelAt rs t = case rs of
  Nil -> baseVelocity
  r : rest
    -- まだ始まっていない区間は飛ばす
    | r.t0 > t -> levelAt rest t
    -- 終わった後は、終わりの強さが続く
    | t >= r.t1 -> r.v1
    -- 途中なら、時間の割合で v0 と v1 の間を取る
    | otherwise -> r.v0 + (r.v1 - r.v0) * (t - r.t0) / (r.t1 - r.t0)

-- ---------------------------------------------------------------- 装飾記号
-- | 音符に付いた装飾記号を読む。隣の音は調号どおりの音 (同じ小節に臨時記号の付いた音があれば、その高さ)。
-- | 記号に添えられた臨時記号 (accidental-mark) があれば、それを使う。ドラムのトリルは連打にする
ornamentOf :: Reading -> Pitch -> Number -> Xml -> Maybe Ornament
ornamentOf st p start x = A.head (A.mapMaybe one marks)
  where
  -- 1 つの音に記号がいくつか付いていても、使うのは最初の 1 つ
  marks = A.concatMap allKids (A.concatMap (kids "ornaments") (kids "notations" x))
  accidentals = A.filter (\m -> nameOf m == "accidental-mark") marks
  one m = case nameOf m of
    "trill-mark"
      | p.drum >= 0 -> Just (Tremolo { unit: tpq / 8.0, fast: true, side: 0 })
      | otherwise -> Just (Trill { upper: near 1, fromUpper: attr "start-note" m == Just "upper" })
    -- モルデントは 主な音 → 隣 → 主な音 (mordent が下、inverted が上)。ターンは隣の 2 つの音を回る (first が先)。
    -- late は、音を伸ばしてから後ろで回るもの。ドラムには高さがないので、どれも使わない
    "mordent" | p.drum < 0 -> Just (Mordent (near (-1)))
    "inverted-mordent" | p.drum < 0 -> Just (Mordent (near 1))
    "turn" | p.drum < 0 -> Just (Turn { first: near 1, second: near (-1), late: false })
    "delayed-turn" | p.drum < 0 -> Just (Turn { first: near 1, second: near (-1), late: true })
    "inverted-turn" | p.drum < 0 -> Just (Turn { first: near (-1), second: near 1, late: false })
    "delayed-inverted-turn" | p.drum < 0 -> Just (Turn { first: near (-1), second: near 1, late: true })
    "tremolo" ->
      let
        -- 斜線の数 (lines) と、2 つの音を交互に弾くトレモロの、どちら側か (side。1 始め、2 終わり、0 は 1 つの音の連打)
        written = fromMaybe 3 (Int.fromString (textOf m))
        lines = if written < 1 then 3 else min 5 written -- 0 本は「拍に合わせない、速い連打」
        side = case attr "type" m of
          Just "start" -> 1
          Just "stop" -> 2
          _ -> 0
      in Just (Tremolo { unit: max 1.0 (N.floor (tpq / N.pow 2.0 (toN (lines + flags)))), fast: lines >= 3, side })
    _ -> Nothing
  -- 音符の旗の数 (8 分音符 = 1)。連打の細かさは、旗と斜線を合わせた数で決まる
  flags = case kidText "type" x of
    Just "eighth" -> 1
    Just "16th" -> 2
    Just "32nd" -> 3
    _ -> 0
  -- 上 (1) か下 (-1) の隣の音までの半音の数
  near = neighbour st p start accidentals

-- | 音 p から、全音階で 1 つ上 (dir = 1) か下 (-1) の音までの、半音の数。start は音の始まりの時刻、
-- | accidentals は装飾記号に添えられた臨時記号。隣の音の変化は、次の順で最初に見つかったものを使う:
-- |   1. 添えられた臨時記号 (上か下かの指定が dir と合うもの。1 つだけで指定がなければ、それ)
-- |   2. 同じ小節の、それより前にある、同じ高さの音の変化
-- |   3. 調号
neighbour :: Reading -> Pitch -> Number -> Array Xml -> Int -> Int
neighbour st p start accidentals dir =
  -- 隣の音は 1〜3 半音の範囲に収める (臨時記号の組み合わせで、同じ高さや逆の向きになるのを防ぐ)
  dir * clampI 1 3 (dir * (natural d + alter - natural p.step - p.alter))
  where
  -- step は、オクターブ × 7 + 音名の番号 (C = 0)。1 を足せば、オクターブの境目でも隣の音名になる
  d = p.step + dir
  -- 臨時記号のない高さ (半音)
  natural k = 12 * divF k 7 + at 0 (modP k 7) SM.naturalPC
  alter = fromMaybe (maybe inKey _.alter earlier) (accOf <<< textOf =<< mark)
  -- 調号で付く ♯ (1) か ♭ (-1)
  inKey = at 0 (modP d 7) (SM.keyAccs (clampI (-SM.maxKeyAccs) SM.maxKeyAccs st.fifths))
  mark = case accidentals of
    [ a ] | isNothing (attr "placement" a) -> Just a
    _ -> A.find (\a -> attr "placement" a == Just (if dir > 0 then "above" else "below")) accidentals
  -- notes は新しい順だが、別の声部は時刻が前後するので、時刻の一番遅いものを選ぶ
  earlier = foldl (\m n -> if n.step == d && n.at <= start && maybe true (\o -> n.at > o.at) m then Just n else m) Nothing st.notes
  accOf t = case t of
    "sharp" -> Just 1
    "flat" -> Just (-1)
    "natural" -> Just 0
    "double-sharp" -> Just 2
    "flat-flat" -> Just (-2)
    _ -> Nothing

-- | 装飾記号の細かい音 1 つに使う長さの候補 (64 分・32 分・16 分 3 連・16 分・8 分音符) と、その時間の下限 (秒)。
-- | 下限以上で一番短いものを使うので、速い曲でも遅い曲でも、およそ 1 秒に 6〜12 個になる
ornamentUnits :: Array Number
ornamentUnits = [ 3.0, 6.0, 8.0, 12.0, 24.0 ]

-- | 細かい音 1 つの長さの下限 (秒)
ornamentMinSec :: Number
ornamentMinSec = 0.08

-- | 装飾記号の付いた音を、実際に弾く音に展開する (記号がないか、短すぎて入らなければ、そのまま)。
-- | タイをつないだ後に使うので、小節をまたぐトリルも最後まで続く。bpmAt は時刻 → テンポ。
-- | 強さは、始まりの強さから終わりの強さまで少しずつ変える (トレモロのクレッシェンド)
expandOrnament :: (Number -> Number) -> PNote -> Array PNote
expandOrnament bpmAt n = case n.m.ornament of
  Nothing -> [ n ]
  Just o -> case o of
    Trill t ->
      let
        -- unit 1 音の長さ、fromUpper なら上の音から始める
        unit = fit 3.0
        -- 最後は主な音で終わる。余りは最後の音に足す
        total = truncI (n.len / unit)
        count = if (modP total 2 == 1) /= t.fromUpper then total else total - 1
        isUpper i = (modP i 2 == 1) /= t.fromUpper
      in
        if unit < 1.0 || count < 2 then [ n ] else sequence unit (map (\i -> if isUpper i then t.upper else 0) (A.range 0 (count - 1)))
    -- 3 音の短い動き。最後の主な音が、残りを伸ばす
    Mordent d -> let unit = fit 4.0 in if unit < 1.0 then [ n ] else sequence unit [ 0, d, 0 ]
    Turn t ->
      let
        unit = fit (if t.late then 8.0 else 4.0)
        -- hold 回り始めるまで主な音を伸ばす長さ (late のとき)、turn 4 つの音の、主な音からの高さの差
        hold = n.len - unit * 4.0
        turn = [ t.first, 0, t.second, 0 ]
      in
        if unit < 1.0 then [ n ]
        else if t.late then A.cons (piece 0.0 hold 0) (A.mapWithIndex (\i d -> piece (hold + unit * toN i) unit d) turn)
        else sequence unit turn
    Tremolo t
      | t.side == 0 ->
          let
            unit = if t.fast then max t.unit quick else t.unit
            -- 同じ音の連打。割り切れないときは、最後の 1 つを短くする
            count = truncI (N.ceil (n.len / unit))
          in if count < 2 then [ n ] else map (\i -> let off = unit * toN i in piece off (min unit (n.len - off)) 0) (A.range 0 (count - 1))
      | otherwise ->
          -- 2 つの音は、それぞれ全体の半分の長さで続けて書かれている。1 つ目の始まりから 2 つ目の終わりまで、交互に弾く
          let
            unit = if t.fast then max t.unit quick else t.unit
            count = truncI (n.len / unit) -- 1 つの音を弾く回数
            -- 1 つ目の音は 0・2・4… 番目、2 つ目の音は 1・3・5… 番目に弾く。
            -- 2 つ目の音は、書かれた時刻が後ろの半分なので、長さの分だけ前へ戻して始める
            from = if t.side == 1 then 0.0 else unit - n.len
          in if count < 1 then [ n ] else map (\i -> piece (from + unit * 2.0 * toN i) unit 0) (A.range 0 (count - 1))
  where
  -- 「速く」弾くときの 1 音の長さ。細かい順に調べて、そのテンポで短くなりすぎない最初のもの
  quick = fromMaybe 24.0 (A.find (\u -> u * 60.0 / (bpmAt n.tick * tpq) >= ornamentMinSec) ornamentUnits)
  -- 音を count 個以上に分けられる長さ
  fit count = min quick (N.floor (n.len / count))
  -- unit ごとに高さを変えて並べ、最後の音は終わりまで伸ばす
  sequence unit ds = A.mapWithIndex (\i d -> let off = unit * toN i in piece off (if i == A.length ds - 1 then n.len - off else unit) d) ds
  piece off len d =
    -- 元の音の始まりから off 後に、長さ len・高さの差 d の音を作る。強さは、位置に応じて始めと終わりの間を取る
    let v = n.m.vel + (n.m.velEnd - n.m.vel) * clampN 0.0 1.0 (off / n.len)
    in { tick: n.tick + off, len, m: n.m { note = if n.m.drum >= 0 then n.m.note else clampI SM.noteMin SM.noteMax (n.m.note + d), vel = v, ornament = Nothing } }

-- | 音符に付いたスラーの始まりと終わりを、かかっているスラーに反映する (終わりの音には、もうかかっていない)
readSlurs :: String -> Reading -> Xml -> Reading
readSlurs voice st x = st { slurs = foldl one st.slurs (A.concatMap (kids "slur") (kids "notations" x)) }
  where
  one m s =
    -- 番号は、重なったスラーを見分けるためのもの (省略時は 1)
    let n = fromMaybe "1" (attr "number" s)
    in case attr "type" s of
      Just "start" -> Map.insert n voice m
      Just "stop" -> Map.delete n m
      _ -> m

-- | 読み取った音の高さ。step と alter は書かれたままの高さ (MNote と同じ)
type Pitch = { note :: Int, drum :: Int, inst :: Int, step :: Int, alter :: Int }

-- | 音の高さ (実音のノート番号) か、ドラムの番号。対応のない打楽器は Nothing
pitchOf :: Array Instrument -> Int -> Xml -> Maybe Pitch
pitchOf insts transpose x = case kid "pitch" x, kid "unpitched" x of
  Just p, _ ->
    let
      step = fromMaybe 0 (SCU.indexOf (S.Pattern (fromMaybe "C" (kidText "step" p))) stepNames)
      -- 四分音などの細かい変化は、近い半音に丸める
      alter = truncI (N.round (fromMaybe 0.0 (kidNum "alter" p)))
      note = 12 * (fromMaybe 4 (kidInt "octave" p) + 1) + at 0 step SM.naturalPC + alter + transpose
    in
      -- 打楽器のチャンネルのパートでは、五線に書かれた音も、GM のドラム番号として読む
      if maybe false _.drumChannel instrument then drum (Just (note - transpose))
      else Just { note: clampI SM.noteMin SM.noteMax note, drum: -1, inst, step: 7 * fromMaybe 4 (kidInt "octave" p) + step, alter }
  _, Just u ->
    let
      pos = fromMaybe "" (kidText "display-step" u) <> fromMaybe "" (kidText "display-octave" u)
      -- 位置が同じでも、符頭が × ならシンバルなど別の打楽器を表す
      cross = maybe false (_ /= "normal") (kidText "notehead" x)
    in
      drum (case instrument >>= _.drumNote of
        Just n -> Just n
        Nothing -> drumByPosition cross pos)
  _, _ -> Nothing
  where
  inst = fromMaybe 0 (kid "instrument" x >>= \i -> A.findIndex (\q -> q.id == idOf i) insts)
  instrument = A.index insts inst
  drum n = n >>= gmToDrum <#> \c -> { note: -1, drum: Mml.drumIndex c, inst, step: -1, alter: 0 }

-- | 音名 (この中の位置が、音名の番号 0〜6)
stepNames :: String
stepNames = "CDEFGAB"

-- ---------------------------------------------------------------- 弾く順
-- | 繰り返しを展開した小節の並び (小節の番号の列)。
-- |   - 繰り返しは、書かれた回数だけ弾く。番号つきのかっこは、その番号の回だけ弾く
-- |   - D.C. / D.S. は 1 回だけ飛び、その後は繰り返さずに、Fine で終わるか、To Coda からコーダへ進む
-- |
-- | 例: C |: D | 1番 E :| 2番 F | → C D E D F
-- |
-- | go の状態: i は次に見る小節、start は繰り返しで戻る先、pass は今の区間の何回目か、
-- | jumped は D.C. / D.S. で飛んだ後か、count は見た小節の数 (無限に続くのを止めるため)
playOrder :: Array Marks -> Array Int
playOrder marks = A.reverse (A.fromFoldable (go { i: 0, start: 0, pass: 1, jumped: false, count: 0 } Nil))
  where
  total = A.length marks
  -- 記号の書き方が矛盾していて終わらないときのための上限
  limit = total * 12 + 100
  get i = fromMaybe noMarks (A.index marks i)
  find f = A.findIndex f marks
  -- かっこの終わりの小節 (次のかっこの始まりの直前か、終わりの印のある小節)
  bracketEnd i = case A.find (\j -> (get j).endingStop || not (A.null (get (j + 1)).ending)) (A.range i (total - 1)) of
    Just j -> j
    Nothing -> total - 1
  -- 小節 i を含むかっこの番号と終わり (かっこの中でなければ Nothing)
  bracketAt i = case A.find (\j -> not (A.null (get j).ending)) (A.reverse (A.range 0 i)) of
    Just j | bracketEnd j >= i -> Just { nums: (get j).ending, end: bracketEnd j }
    _ -> Nothing
  -- 今の回では弾かないかっこか (D.C. などで飛んだ後は、繰り返しに戻るかっこを弾かない)
  skipped s =
    let nums = (get s.i).ending
    in not (A.null nums) && (if s.jumped then any (\j -> (get j).back > 0) (A.range s.i (bracketEnd s.i)) else not (A.elem s.pass nums))
  go s out
    | s.i >= total || s.count > limit = out
    | skipped s =
        let
          i = bracketEnd s.i + 1
          s' = s { i = i, count = s.count + 1 }
        in
          -- 次のかっこがなければ (2 番かっこを書かない楽譜)、その先は新しい区間として数え直す
          go (if A.null (get i).ending then s' { start = i, pass = 1 } else s') out
    | otherwise =
        let
          m = get s.i
          -- 繰り返しの始まりに初めて来たら 1 回目から数える (戻ってきたときは start が同じなので、回数を保つ)
          start = if m.forward then s.i else s.start
          pass = if m.forward && start /= s.start then 1 else s.pass
          out' = s.i : out
          s' = s { i = s.i + 1, start = start, pass = pass, count = s.count + 1 }
          bracket = bracketAt s.i
          -- かっこの中の繰り返しは、次の回があれば戻る (1 番かっこからは必ず戻る)。かっこがなければ書かれた回数まで
          times = if not (isJust bracket) then m.back
            else if pass == 1 || any (\x -> A.elem (pass + 1) x.ending) marks then pass + 1
            else pass
          -- 最後のかっこを弾き終えたら、次の繰り返しは最初から数え直す
          leaving = maybe false (\b -> b.end == s.i) bracket && m.back == 0
        in
          -- 上から順に、最初に当てはまったものに従う。
          -- Fine とコーダへの移動は、飛んだ後だけ。繰り返しと D.C. が同じ小節にあれば、繰り返しが先
          if s.jumped && m.fine then out'
          else if s.jumped && m.toCoda then case A.find (\j -> (get j).coda) (A.drop (s.i + 1) (A.range 0 (total - 1))) of
            Just j -> go s' { i = j } out'
            Nothing -> go s' out'
          else if not s.jumped && m.back > 0 && pass < times then go s' { i = start, pass = pass + 1 } out'
          else if not s.jumped && m.daCapo then go s' { i = 0, start = 0, pass = 1, jumped = true } out'
          else if not s.jumped && m.dalSegno then go s' { i = fromMaybe 0 (find _.segno), pass = 1, jumped = true } out'
          else if m.back > 0 || leaving then go s' { start = s.i + 1, pass = 1 } out'
          else go s' out'

-- ---------------------------------------------------------------- 演奏順の音
-- | 演奏する小節 1 つ: 小節の番号と、曲の頭からの時刻
type Played = { index :: Int, start :: Number }

-- | 演奏順の音 1 つ (時刻は曲の頭からのティック)
type PNote = { tick :: Number, len :: Number, m :: MNote }

-- | パートの音を弾く順に並べ、タイでつながった音を 1 つにする。
-- | open はタイが続いている音 (高さ → 音の番号)
performPart :: Array Played -> RPart -> Array PNote
performPart played p = A.fromFoldable (Map.values r.notes)
  where
  -- 音は番号 → 音の Map で持つ (タイで前の音を伸ばすときに、配列だと全体の写しができて遅いため)
  r = foldl measure { notes: Map.empty, count: 0, open: Map.empty } played
  measure acc pl = case A.index p.measures pl.index of
    Nothing -> acc
    Just m -> foldl (note pl.start) acc (sortWithImpl (\a b -> a.at - b.at) m.notes)
  note start acc n =
    let
      tick = max 0.0 (N.round (start + n.at)) -- ドラムの装飾音は、曲の頭より前になることがある
      -- 長さではなく終わりの時刻を丸める (5 連符などで、丸めの誤差が次々に積もらないように)
      end = max (tick + 1.0) (N.round (start + n.at + n.len))
      -- タイの相手: 同じ高さで「タイが続く」印があり、この音の始まりで終わっている音。
      -- 丸めの分の 1 ティックのずれは許す。繰り返しで 2 番かっこへ飛んだときなど、相手がいなければ新しい音として弾く
      before = if n.tieStop then A.find (\i -> maybe false (\b -> N.abs (b.tick + b.len - tick) <= 1.0) (Map.lookup i acc.notes)) (fromMaybe [] (Map.lookup n.note acc.open)) else Nothing
      idx = fromMaybe acc.count before
      -- この音がまだ続くなら open に入れ、終わるなら外す
      others = A.filter (_ /= idx) (fromMaybe [] (Map.lookup n.note acc.open))
    in
      acc
        { notes = case before of
            Just i -> Map.update (\b -> Just b { len = end - b.tick, m = b.m { velEnd = n.velEnd } }) i acc.notes
            Nothing -> Map.insert idx { tick, len: end - tick, m: n } acc.notes
        , count = if isJust before then acc.count else acc.count + 1
        , open = Map.insert n.note (if n.tieStart then A.snoc others idx else others) acc.open
        }

-- | MML のパート 1 つ分にまとめる途中の音の列。home は声部、notes は新しい順
type Lane = { home :: String, staff :: Int, notes :: List PNote, tick :: Number, len :: Number, size :: Int, pitch :: Int, end :: Number }

-- | 声部ごとに音の列を分ける。同じ時刻に始まり同じ長さの音は和音にする。
-- | 声部の中で重なる音 (和音の一部だけタイで伸びるときなど) は、空いている別の列へ移す
lanesOf :: Set.Set String -> Array PNote -> Array { staff :: Int, notes :: Array PNote }
lanesOf shared notes =
  map (\l -> { staff: l.staff, notes: A.reverse (A.fromFoldable l.notes) })
    (sortWithImpl (\a b -> toN (a.staff - b.staff)) (foldl place [] (sortWithImpl (\a b -> a.tick - b.tick) notes)))
  where
  -- 列を決める名前。2 つの五線で同じ声部の番号を使っているパートだけ、五線の番号も付けて分ける
  -- (声部が五線をまたいで動くだけのパートは、分けずに 1 つの列にする)
  homeOf n = if Set.member n.m.voice shared then n.m.voice <> "/" <> show n.m.staff else n.m.voice
  place lanes n =
    let
      home = homeOf n
      -- 列 l の最後の和音に加われるか / 列 l に置けるか (前の音が終わっているか、和音に加われる)
      joins l = l.tick == n.tick && l.len == n.len && l.size < maxMidiChord
      fits l = l.end <= n.tick || joins l
      own = A.findIndex (\l -> l.home == home && fits l) lanes
      isNew = not (A.any (\l -> l.home == home) lanes)
      -- あふれた音の列 (home が空) のうち、直前の音の高さが一番近いもの
      spare = _.i <$> A.head (A.sortWith _.d (A.catMaybes (A.mapWithIndex (\i l ->
        if l.home == "" && l.staff == n.m.staff && fits l then Just { i, d: Int.toNumber (l.pitch - n.m.note) # N.abs } else Nothing) lanes)))
      -- 列に音を足す。size は最後の和音の音の数
      put l = l
        { notes = n : l.notes
        , size = if l.tick == n.tick then l.size + 1 else 1
        , tick = n.tick
        , len = n.len
        , pitch = n.m.note
        , end = n.tick + n.len
        }
      fresh h = A.snoc lanes (put { home: h, staff: n.m.staff, notes: Nil, tick: -1.0, len: 0.0, size: 0, pitch: 0, end: 0.0 })
    in
      -- 置く先は、自分の声部の列 → (初めての声部なら) 新しい列 → 空いているあふれ用の列 → 新しいあふれ用の列、の順に決める
      case own of
        Just i -> fromMaybe lanes (A.modifyAt i put lanes)
        Nothing
          | isNew -> fresh home
          | otherwise -> case spare of
              Just i -> fromMaybe lanes (A.modifyAt i put lanes)
              Nothing -> fresh ""

-- ---------------------------------------------------------------- 楽譜にまとめる
-- | 読み取ったパートを 1 つの楽譜にする。
-- |   1. 小節ごとに全パートの記号を合わせて弾く順を決め、小節の始まりの時刻を計算する (timeline)
-- |   2. パートごとに演奏順の音を並べ、メロディは列に分けて、ドラムは全パート分を 1 つに集める
-- |   3. パートの上限を超えたら音の少ない列から省き、A, B, C … の名前を付ける
-- |   4. テンポを演奏順に並べる
-- | 省いたものがあれば warnings で知らせる
buildScore :: { maxParts :: Int } -> Maybe String -> Array RPart -> Either String { score :: SM.Score, title :: Maybe String, warnings :: Array String }
buildScore opts title parts =
  let
    count = fromMaybe 0 (maximum (map (A.length <<< _.measures) parts))
    -- 小節ごとに、全パートの同じ番号の小節を集めたもの (小節の数が足りないパートは飛ばす)
    column i = A.mapMaybe (\p -> A.index p.measures i) parts
    columns = if count == 0 then [] else map column (A.range 0 (count - 1))
    meters = maybe [] _.meters (A.find (not <<< A.null <<< _.meters) parts)
    meter = maybe SM.defaultMeter _.meter (A.head meters)
    bar = SM.barTicksOf meter
    -- 小節の長さは、一番長いパートに合わせる (何も書かれていない小節は、拍子どおり)
    lens = map (\c -> let l = fromMaybe 0.0 (maximum (map _.len c)) in if l > 0.0 then l else bar) columns
    order = playOrder (map (foldl mergeMarks noMarks <<< map _.marks) columns)
    -- 弱起: 最初の小節が短ければ、足りない分の休符を前に入れて、小節線の位置を合わせる
    pickup = case A.head lens of
      Just l | l < bar -> N.round (bar - l)
      _ -> 0.0
    timeline = foldl (\acc index -> { t: acc.t + at bar index lens, out: { index, start: acc.t } : acc.out }) { t: pickup, out: Nil } order
    played = A.reverse (A.fromFoldable timeline.out)
    endTick = max bar (N.ceil (N.round timeline.t / bar) * bar)
    -- パートごとの音量の設定は、一番大きいパートを基準にした割合で使う
    loudest = foldl (\m p -> foldl (\v i -> max v i.volume) m p.insts) 1.0 parts
    -- performed 繰り返しと装飾記号を実際の音に展開し、音階の音とドラムに分けたもの (パートごと)。
    -- lanes 重なる音を分けた、1 本ずつの旋律。kept アプリのパート数に収めたもの。allParts ドラムは全パートの分を 1 本 (R) にまとめる
    performed = map (\p -> let all = A.concatMap (expandOrnament bpmAt) (performPart played p) in { p, melodic: A.filter (\n -> n.m.drum < 0) all, drums: A.filter (\n -> n.m.drum >= 0) all }) parts
    lanes = A.concatMap (\x -> map (\l -> map (toQNote loudest x.p l.staff) l.notes) (lanesOf x.p.shared x.melodic)) performed
    kept = limitLanes opts.maxParts lanes
    melParts = A.zipWith melodyPart (partNames (A.length kept.lanes)) kept.lanes
    hits = A.concatMap (\x -> map (toQNote loudest x.p 1) x.drums) performed
    allParts = melParts <> (if A.null hits then [] else [ rhythmPart hits ])
    -- 演奏の順のテンポを、範囲と小数 2 桁に収めてから、曲の終わりより後ろのものと、値の変わらないものを除く
    clean = squash (shiftTempos 0.0 endTick (map (\t -> t { bpm = Mml.clampBpm (N.round (t.bpm * 100.0) / 100.0) }) (playedTempos columns played pickup)))
    -- bpmAt 時刻 t で効いているテンポ、sumOf 省いたものの数を全パート・全小節で合計する、warn 1 つ以上あれば知らせる文
    bpmAt t = foldl (\b x -> if x.tick <= t then x.bpm else b) Mml.defaultBpm clean
    sumOf f = foldl (\m p -> foldl (\n x -> n + f x.dropped) m p.measures) 0 parts
    warn n message = if n > 0 then [ message { count: show n } ] else []
    warnings =
      (if A.any (\m -> m.meter /= meter) meters then [ Txt.midi.meterChangeIgnored ] else [])
        <> warn (sumOf _.grace) Txt.musicXml.graceDropped
        <> (if kept.dropped > 0 then [ Txt.midi.partsDropped { max: show opts.maxParts, count: show kept.dropped } ] else [])
        <> warn (sumOf _.drums) Txt.midi.drumsDropped
  in
    if A.null allParts then Left Txt.midi.noNotes
    else Right
      { score: SM.renumber { meter, key: A.head (A.mapMaybe _.key parts), tempos: clean, endTick, parts: allParts, sections: [] }
      , title
      , warnings
      }

-- | 演奏の順に並べたテンポ。columns は小節ごとの全パートの小節 (テンポは、どのパートに書かれていてもよい)、
-- | played は弾く小節の番号と始まりの時刻。繰り返しで戻ったときは、書かれた順でその小節に入るときのテンポに戻す。
-- | 弱起で前に入れた休符 (pickup) の間も、曲の最初のテンポにする
playedTempos :: Array (Array Measure) -> Array Played -> Number -> Array Mml.Tempo
playedTempos columns played pickup = map (\t -> if t.tick <= pickup then t { tick = 0.0 } else t) (A.concatMap one played)
  where
  -- 小節ごとに、書かれているテンポ (全パート分。時刻は小節の始まりから)
  written = map (A.concatMap _.tempos) columns
  -- 小節を書かれた順に見たときの、各小節の終わりのテンポ
  after = A.scanl (\b ts -> maybe b _.bpm (A.last (sortWithImpl (\x y -> x.at - y.at) ts))) Mml.defaultBpm written
  -- 弾く小節 1 つ分: 頭に「入るときのテンポ」(前の小節の終わりのテンポ) を置き、その後に小節の中のテンポを続ける。
  -- 頭のテンポは直前と同じことが多いが、値の変わらないものは後で squash が除く
  one p = A.cons { tick: N.round p.start, bpm: if p.index == 0 then Mml.defaultBpm else at Mml.defaultBpm (p.index - 1) after }
    (map (\t -> { tick: N.round (p.start + t.at), bpm: t.bpm }) (at [] p.index written))

-- | 直前と同じテンポの指定を除く
squash :: Array Mml.Tempo -> Array Mml.Tempo
squash ts = A.catMaybes (A.zipWith (\t prev -> if map _.bpm prev == Just t.bpm then Nothing else Just t) ts (A.cons Nothing (map Just ts)))

-- | 楽譜モデルにする直前の音 1 つ (音色・音量などを決めたもの)
type QNote = { tick :: Number, len :: Number, note :: Int, drum :: Int, vol :: Int, patch :: Int, pan :: Int, q :: Number, clef :: String }

-- | 演奏順の音に、楽器と音部記号の設定を当てはめる。
-- | 音量は、音の強さ (ベロシティ) とパートの音量 (loudest に対する割合) から決める。clef は五線 staff の最初の音部記号
toQNote :: Number -> RPart -> Int -> PNote -> QNote
toQNote loudest p staff n =
  let
    inst = A.index p.insts n.m.inst
    -- パートの音量は、いちばん大きいパートを基準 (最大) にして、大きさの比だけを使う
    channel = truncI (N.round (toN maxNote * maybe 1.0 (\i -> i.volume / loudest) inst))
  in
    { tick: n.tick
    , len: n.len
    , note: n.m.note
    , drum: n.m.drum
    , vol: volOf (clampI 1 maxNote (truncI (N.round n.m.vel))) channel maxNote
    , patch: maybe 0 _.program inst
    , pan: maybe centerPan _.pan inst
    , q: if n.m.q < 0.0 then Mml.defaultQ else n.m.q
    , clef: case Map.lookup staff p.clefs of
        Just "G" -> "treble"
        Just "F" -> "bass"
        _ -> "auto"
    }

-- | 音の列 → メロディのパート。一番多い音量・音色・定位・ゲートをパートの設定にして、違う音だけ個別に持つ
melodyPart :: String -> Array QNote -> SM.Part
melodyPart name ns =
  let
    -- パートの設定は、いちばん多い値にする (違う音にだけ個別に付けるので、MML が短くなる)
    vol = mostCommon (map _.vol ns) Mml.defaultVol
    patch = mostCommon (map _.patch ns) 0
    pan = mostCommon (map _.pan ns) centerPan
    q = toN (mostCommon (map (truncI <<< _.q) ns) (truncI Mml.defaultQ))
  in
    (SM.newPart name false patch)
      { vol = vol
      , pan = pan
      , q = q
      , clef = maybe "auto" _.clef (A.head ns)
      , notes = A.nubByEq (\a b -> a.tick == b.tick && a.note == b.note) `onChords` map (\n ->
          (SM.mkNote n.tick n.len n.note (-1))
            { vol = SM.override vol n.vol, patch = SM.override patch n.patch, pan = SM.override pan n.pan, q = if n.q /= q then n.q else -1.0 }) ns
      }

-- | 同じ時刻の音 (和音) ごとに f を使う (全体に使うと、長い曲で遅いため)
onChords :: (Array SM.SNote -> Array SM.SNote) -> Array SM.SNote -> Array SM.SNote
onChords f ns = A.concatMap (f <<< NEA.toArray) (A.groupBy (\a b -> a.tick == b.tick) ns)

-- | 打楽器の音 (全パート分) → リズムパート R。長さは 4 分音符まで
rhythmPart :: Array QNote -> SM.Part
rhythmPart hits =
  let
    vol = mostCommon (map _.vol hits) Mml.defaultVol
    sorted = sortWithImpl (\a b -> a.tick - b.tick) hits
  in
    (SM.newPart "R" true 0)
      { vol = vol
      , notes = A.nubByEq (\a b -> a.drum == b.drum) `onChords`
          map (\h -> (SM.mkNote h.tick (min h.len tpq) (-1) h.drum) { vol = SM.override vol h.vol }) sorted
      }

-- ================================================================== 書き出し
-- 流れ: MML → 楽譜モデル → パートごとに piecesOf で断片に分ける → partBody が小節にまとめ、pieceXml が 1 つずつ書く

-- | 書き出す音か休符の断片。1 つの音符の形で書ける長さで、小節線をまたがない。notes が空なら休符
type Piece = { tick :: Number, len :: Number, notes :: Array SM.SNote, first :: Boolean, last :: Boolean, shape :: Maybe NoteShape }

-- | 音符の形: 種類の名前、付点の数、3 連符か
type NoteShape = { ticks :: Number, typ :: String, dots :: Int, triplet :: Boolean }

-- | 使う音符の形 (全音符〜64 分音符と、その付点・3 連符) を長い順に並べたもの
noteShapes :: Array NoteShape
noteShapes = sortWithImpl (\a b -> b.ticks - a.ticks) (A.concatMap shapesOf (A.drop 1 noteTypes))
  where
  shapesOf (Tuple typ t) =
    [ { ticks: t, typ, dots: 0, triplet: false } ]
      <> (if t >= tpq / 8.0 then [ { ticks: t * 1.5, typ, dots: 1, triplet: false } ] else [])
      <> (if t < tpq * 4.0 then [ { ticks: t * 2.0 / 3.0, typ, dots: 0, triplet: true } ] else [])

-- | 長さを、音符の形で書ける長さに分ける (タイでつなぐ)。
-- | 3 で割り切れない長さは、3 連符の形を 1 つ使って、残りを割り切れるようにする。書けない端数は形なし (Nothing) にする。
-- | 例: 10 ティック → 4 (32 分の 3 連符) + 6 (32 分音符)
splitLen :: Array NoteShape -> Number -> Array { len :: Number, shape :: Maybe NoteShape }
splitLen shapes len = case A.find (\s -> s.ticks == len) shapes of
  Just s -> [ piece s ]
  Nothing -> case A.find (\s -> s.ticks < len && (if modP l 3 == 0 then not s.triplet else s.triplet && modP (truncI s.ticks) 3 == modP l 3)) shapes of
    Just s -> A.cons (piece s) (splitLen shapes (len - s.ticks))
    Nothing -> [ { len, shape: Nothing } ]
  where
  l = truncI len
  piece s = { len: s.ticks, shape: Just s }

-- | パートの音を、曲の頭から終わりまで隙間のない断片の列にする (間には休符を入れ、小節線で区切る)
piecesOf :: SM.Score -> Number -> SM.Part -> Array Piece
piecesOf score endTick p = A.concat (A.mapWithIndex one groups) <> rests (maybe 0.0 (\g -> endOf (A.length groups - 1) g) (A.last groups)) endTick
  where
  -- MML では長さが整数にならないことがあるので、始まりと終わりを整数に丸める
  rounded = map (\n -> let t = N.round n.tick in n { tick = t, len = max 1.0 (N.round (n.tick + n.len) - t) }) p.notes
  groups = A.filter (\g -> (NEA.head g).tick < endTick) (A.groupBy (\a b -> a.tick == b.tick) (sortWithImpl (\a b -> a.tick - b.tick) rounded))
  -- 和音の終わり。次の音にかかるときは、次の音の始まりで切る
  endOf i g =
    let h = NEA.head g
    in min (h.tick + foldl (\m n -> max m n.len) 1.0 g) (maybe endTick (_.tick <<< NEA.head) (A.index groups (i + 1)))
  one i g =
    let start = (NEA.head g).tick
    in rests (maybe 0.0 (endOf (i - 1)) (A.index groups (i - 1))) start <> pieces (NEA.toArray g) start (endOf i g)
  rests = pieces []
  -- 全休符は「小節まるごとの休み」と読まれるので、小節の一部の休みには使わない
  restShapes = A.filter (\s -> s.ticks < tpq * 4.0) noteShapes
  -- 時刻 a〜b を、小節線と音符の形で区切る
  pieces notes a b
    | b <= a = []
    | otherwise =
        let
          -- a より後の小節線を、b を含む小節の終わりまで並べ、その間ごとに区切る
          bars = map (SM.barStart score) (A.range (SM.barAt score a + 1) (SM.barAt score (b - 1.0) + 1))
          spans = A.zipWith (\s e -> { s, e: min e b }) (A.cons a bars) bars
          usable = if A.null notes then restShapes else noteShapes
          shapes sp
            -- 1 小節まるごとの休み
            | A.null notes && SM.isBarHead score sp.s && SM.isBarHead score sp.e = [ { tick: sp.s, len: sp.e - sp.s, shape: Nothing } ]
            | otherwise = (foldl (\acc x -> { t: acc.t + x.len, out: A.snoc acc.out { tick: acc.t, len: x.len, shape: x.shape } }) { t: sp.s, out: [] } (splitLen usable (sp.e - sp.s))).out
          all = A.concatMap shapes spans
        in
          A.mapWithIndex (\i x -> { tick: x.tick, len: x.len, shape: x.shape, notes, first: i == 0, last: i == A.length all - 1 }) all

-- | 要素を文字列にする: 名前 (属性があれば続けて書く)・中身。閉じる方には、最初の空白までの名前だけを書く
tag :: String -> String -> String
tag name body = "<" <> name <> ">" <> body <> "</" <> S.takeWhile (_ /= S.codePointFromChar ' ') name <> ">"

-- | XML に書けない文字を直す
escape :: String -> String
escape = rep "&" "&amp;" >>> rep "<" "&lt;" >>> rep ">" "&gt;" >>> rep "\"" "&quot;" >>> Re.replace (Re.unsafeRegex "[\\x00-\\x1f]+" Re.global) " "
  where
  rep a b = S.replaceAll (S.Pattern a) (S.Replacement b)

-- | 書き出すパート。使う音色と定位の組ごとに楽器を 1 つ作り、音符から番号で指す (リズムは打楽器ごと)
type OutPart = { id :: String, part :: SM.Part, channel :: Int, voices :: Array { patch :: Int, pan :: Int }, drums :: Array Int }

-- | MML のテキストから MusicXML を作る。gmOf は音色番号 → GM の音色番号、patchName は音色の名前。
-- | errors は MML のエラー (読めた部分は書き出す)
fromMML :: String -> { title :: String, gmOf :: Int -> Int, patchName :: Int -> String } -> { text :: String, errors :: Array String }
fromMML text opts =
  let
    { score, errors } = SM.importMML text
    endTick = max (SM.barStart score 1) (SM.barCeil score score.endTick)
    -- MIDI のチャンネル。10 は打楽器用なので、メロディには使わない
    channels = A.delete 10 (A.range 1 16)
    outPart i part =
      { id: "P" <> show (i + 1)
      , part
      , channel: if part.rhythm then 10 else at 1 (i `mod` A.length channels) channels
      , voices: if part.rhythm then [] else A.nub (A.cons { patch: part.patch, pan: part.pan } (map (voiceOf part) part.notes))
      , drums: if part.rhythm then A.sort (A.nub (map _.drum part.notes)) else []
      }
    parts = A.mapWithIndex outPart score.parts
    -- テンポは先頭のパートにだけ書く
    body = tag "work" (tag "work-title" (escape opts.title))
      <> tag "identification" (tag "encoding" (tag "software" "compfms"))
      <> "\n" <> tag "part-list" ("\n" <> S.joinWith "\n" (map (partHeader opts) parts) <> "\n")
      <> "\n" <> S.joinWith "\n" (A.mapWithIndex (\i -> partBody score endTick (if i == 0 then squash (sortWithImpl (\a b -> a.tick - b.tick) score.tempos) else [])) parts)
  in
    { text: "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"no\"?>\n"
        <> "<!DOCTYPE score-partwise PUBLIC \"-//Recordare//DTD MusicXML 4.0 Partwise//EN\" \"http://www.musicxml.org/dtds/partwise.dtd\">\n"
        <> tag "score-partwise version=\"4.0\"" ("\n" <> body <> "\n")
        <> "\n"
    , errors
    }

-- | 音符の音色と定位 (指定がなければパートの設定)
voiceOf :: SM.Part -> SM.SNote -> { patch :: Int, pan :: Int }
voiceOf p n = { patch: if n.patch >= 0 then n.patch else p.patch, pan: if n.pan >= 0 then n.pan else p.pan }

-- | part-list に書く、パートの名前と楽器の設定
partHeader :: forall r. { gmOf :: Int -> Int, patchName :: Int -> String | r } -> OutPart -> String
partHeader opts o = tag ("score-part id=\"" <> o.id <> "\"") (tag "part-name" (escape name) <> S.joinWith "" (map _.score insts <> map _.midi insts))
  where
  name = if o.part.rhythm then Txt.score.drumPartLabel else opts.patchName o.part.patch
  insts
    | o.part.rhythm = A.mapWithIndex (\i d -> inst i (Mml.drumChar d) (tag "midi-unpitched" (show (drumToGM (drumLetter d) + 1)) <> tag "volume" "100")) o.drums
    | otherwise = A.mapWithIndex (\i v -> inst i (opts.patchName v.patch)
        (tag "midi-program" (show (opts.gmOf v.patch + 1)) <> tag "volume" "100" <> tag "pan" (fmtNum (toN (v.pan - centerPan) * 90.0 / toN centerPan)))) o.voices
  inst i label midi =
    let ref = "id=\"" <> instId o i <> "\""
    in { score: tag ("score-instrument " <> ref) (tag "instrument-name" (escape label)), midi: tag ("midi-instrument " <> ref) (tag "midi-channel" (show o.channel) <> midi) }

-- | パートの i 番目の楽器の id
instId :: OutPart -> Int -> String
instId o i = o.id <> "-I" <> show (i + 1)

-- | ドラムの番号 → 文字
drumLetter :: Int -> Char
drumLetter d = fromMaybe 'S' (SCU.charAt 0 (Mml.drumChar d))

-- | パートの全部の小節
partBody :: SM.Score -> Number -> Array Mml.Tempo -> OutPart -> String
partBody score endTick tempos o =
  tag ("part id=\"" <> o.id <> "\"") ("\n" <> S.joinWith "\n" (A.mapWithIndex measure bars) <> "\n")
  where
  -- 区切りの小節に書く、調号と拍子 (名前は小節の上に書く)
  changes here start = tag "attributes" (keyTime here)
    <> S.joinWith "" (map (\x -> tag "direction placement=\"above\"" (tag "direction-type" (tag "rehearsal" (escape x.name)))) (A.filter (\x -> x.tick == start) score.sections))
  keyTime s = tag "key" (tag "fifths" (show (if o.part.rhythm then 0 else fromMaybe 0 s.key)))
    <> tag "time" (tag "beats" (show s.meter.num) <> tag "beat-type" (show s.meter.den))
  -- 断片は小節線をまたがないので、始まりの時刻だけで小節に分けられる
  bars = A.groupBy (\a b -> SM.barAt score a.tick == SM.barAt score b.tick) (piecesOf score endTick o.part)
  lastBar = A.length bars - 1
  measure i pieces =
    let
      -- 臨時記号の記録 (accs) は、小節ごとに空から始める
      start = (NEA.head pieces).tick
      here = SM.localAt start score
      key = fromMaybe 0 here.key
      written = foldl (\acc p -> let r = pieceXml o key (SM.barTicksOf here.meter) acc.accs p in { accs: r.accs, out: A.snoc acc.out (tempoXml p <> r.text) }) { accs: Map.empty, out: [] } pieces
    in
      tag ("measure number=\"" <> show (i + 1) <> "\"")
        ( (if i == 0 then attributes else if A.any (\x -> x.tick == start) score.sections then changes here start else "")
            <> S.joinWith "\n" written.out
            <> (if i == lastBar then tag "barline location=\"right\"" (tag "bar-style" "light-heavy") else "")
        )
  -- 先頭の小節に書く、分解能・調号・拍子・音部記号
  attributes = tag "attributes"
    ( tag "divisions" (show Mml.tpq)
        <> keyTime score
        <> tag "clef" (case clefOf o.part of
            "perc" -> tag "sign" "percussion"
            "bass" -> tag "sign" "F" <> tag "line" "4"
            _ -> tag "sign" "G" <> tag "line" "2")
    )
  -- この断片の間に変わるテンポ。断片の途中なら offset で位置を示す
  tempoXml p = S.joinWith "" (map (one p) (A.filter (\t -> t.tick >= p.tick && t.tick < p.tick + p.len) tempos))
  one p t =
    let bpm = fmtNum t.bpm
    in tag "direction placement=\"above\""
        ( tag "direction-type" (tag "metronome" (tag "beat-unit" "quarter" <> tag "per-minute" bpm))
            <> (if t.tick > p.tick then tag "offset sound=\"yes\"" (fmtNum (t.tick - p.tick)) else "")
            <> "<sound tempo=\"" <> bpm <> "\"/>"
        )

-- | 断片 1 つ (音符・和音・休符) を書く。accs は小節の中で書いた臨時記号 (全音階番号 → 変化)
pieceXml :: OutPart -> Int -> Number -> Map.Map Int Int -> Piece -> { accs :: Map.Map Int Int, text :: String }
pieceXml o key bar accs0 p
  | A.null p.notes = { accs: accs0, text: tag "note" (rest <> lengthXml p "") }
      where
      rest = if p.len == bar && p.shape == Nothing then "<rest measure=\"yes\"/>" else "<rest/>"
  | otherwise = foldl one { accs: accs0, text: "" } (A.mapWithIndex Tuple (if o.part.rhythm then p.notes else sortWithImpl (\a b -> toN (a.note - b.note)) p.notes))
      where
      one acc (Tuple i n) =
        let
          sp = SM.spell (clampI SM.noteMin SM.noteMax n.note) key
          -- この高さに今効いている変化 (同じ小節で書いた臨時記号、なければ調号)
          current = fromMaybe (at 0 (modP sp.d 7) (SM.keyAccs key)) (Map.lookup sp.d acc.accs)
          -- 前の音からタイで続く音には、臨時記号を書かない
          showAcc = not o.part.rhythm && p.first && sp.acc /= current
          inst = if o.part.rhythm then A.elemIndex n.drum o.drums else A.elemIndex (voiceOf o.part n) o.voices
          -- 楽器が 1 つだけのパートでは、音符に楽器の番号を書かなくてよい
          many = A.length (if o.part.rhythm then o.drums else map _.patch o.voices) > 1
          -- ドラムにはタイやスタッカートを付けない
          tie = not o.part.rhythm
          q = if n.q >= 0.0 then n.q else o.part.q
          velocity = velOf (if n.vol >= 0 then n.vol else o.part.vol)
          -- タイは、演奏のための tie と、見た目のための tied の両方に書く決まり。
          -- スタッカートは、最後の断片にだけ付ける
          notations =
            (if tie && not p.first then "<tied type=\"stop\"/>" else "")
              <> (if tie && not p.last then "<tied type=\"start\"/>" else "")
              <> (if tie && p.last && q <= qStaccato && not n.slur then tag "articulations" "<staccato/>" else "")
          -- 子の要素の順番は、MusicXML の規則で決まっている (入れ替えると、規則に合わないファイルになる)
          body =
            (if i > 0 then "<chord/>" else "")
              <> (if o.part.rhythm then drumXml n.drum else pitchXml sp)
              <> tag "duration" (fmtNum p.len)
              <> (if tie && not p.first then "<tie type=\"stop\"/>" else "")
              <> (if tie && not p.last then "<tie type=\"start\"/>" else "")
              <> (if many then maybe "" (\k -> "<instrument id=\"" <> instId o k <> "\"/>") inst else "")
              <> shapeXml p (if showAcc then tag "accidental" (accName sp.acc) else "")
              <> (if o.part.rhythm && drumCross n.drum then tag "notehead" "x" else "")
              <> (if notations == "" then "" else tag "notations" notations)
        in
          -- ドラムはタイでつなげないので、2 つ目からの断片は休符にする
          if o.part.rhythm && not p.first then (if i > 0 then acc else acc { text = tag "note" ("<rest/>" <> lengthXml p "") })
          else
            { accs: if showAcc then Map.insert sp.d sp.acc acc.accs else acc.accs
            , text: acc.text <> tag ("note dynamics=\"" <> fmtNum (toN velocity * 100.0 / baseVelocity) <> "\"") body
            }

-- | 長さ (ティック数) と、音符の形
lengthXml :: Piece -> String -> String
lengthXml p acc = tag "duration" (fmtNum p.len) <> shapeXml p acc

-- | 声部・音符の形・付点・臨時記号・3 連符 (この順に書く決まり)
shapeXml :: Piece -> String -> String
shapeXml p acc = tag "voice" "1" <> case p.shape of
  Nothing -> acc
  Just s ->
    tag "type" s.typ
      <> S.joinWith "" (A.replicate s.dots "<dot/>")
      <> acc
      <> (if s.triplet then tag "time-modification" (tag "actual-notes" "3" <> tag "normal-notes" "2") else "")

-- | 音の高さを、音名・変化・オクターブで書く (d は全音階番号なので、7 で割った余りが音名、商がオクターブ)
pitchXml :: SM.Spelled -> String
pitchXml sp = tag "pitch"
  ( tag "step" (SCU.slice (modP sp.d 7) (modP sp.d 7 + 1) stepNames)
      <> (if sp.acc /= 0 then tag "alter" (show sp.acc) else "")
      <> tag "octave" (show (divF sp.d 7))
  )

-- | 臨時記号の名前
accName :: Int -> String
accName acc = if acc > 0 then "sharp" else if acc < 0 then "flat" else "natural"

-- | 打楽器の五線上の位置 (第 1 線の E4 から数えた位置を、音名とオクターブで書く)
drumXml :: Int -> String
drumXml drum =
  -- 30 は E4 の全音階番号 (7 × 4 + 2)
  let d = drumPosOf (Mml.drumChar drum) + 30
  in tag "unpitched" (tag "display-step" (SCU.slice (modP d 7) (modP d 7 + 1) stepNames) <> tag "display-octave" (show (divF d 7)))

-- | 符頭を × にする打楽器か
drumCross :: Int -> Boolean
drumCross drum = S.take 1 (drumHeadOf (Mml.drumChar drum)) == "x"
