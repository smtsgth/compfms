-- | タブ付きの曲選択画面。#songSelect (選択の本体) はそのままで、
-- | 「収録曲…」ボタンから開く一覧画面で選ぶと select の値を変えて change を送る。
-- | 上段のタブは作曲者、下段のタブはその作曲者のグループ (全曲版・名曲の主題など)。
-- | 先頭の「曲リスト」タブはプレイリスト (曲を足す・並べ替える・順に連続再生する)。
-- |
-- | このモジュールの中身
-- |   前半: 曲の一覧 (songs/index.json) と、曲リストの保存 (localStorage)・JSON・並べ替え・前後の曲
-- |   中ほど: 再生パネルの曲リスト一覧 (renderLists)
-- |   後半: ダイアログの組み立てと描画 (newPicker → render → renderSongs か renderPlaylist)
-- | 描画は、操作のたびに中身を作り直す方式 (render)。行やボタンの処理は、描いた時点の値を使う
module App.SongPicker (Entry, LibSong, Saved, Picker, exportFormats, fileSafe, parseLibrary, parseNames, newPicker, addEntry, clearEntries, renameKey, advance, renderLists, setupListFolding, takePending) where

import Prelude

import Data.Array as A
import Data.Argonaut.Core as J
import Data.Argonaut.Parser (jsonParser)
import Foreign.Object as O
import Data.Either (hush)
import Data.Enum (fromEnum, toEnum)
import Data.Map as Map
import Data.Nullable (toMaybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Util (fmtLength, jsonStringify, jsonStringifyPretty, storageKeys)
import Data.Foldable (for_, lookup, sum)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.String as S
import Data.String.CodeUnits as SCU
import Data.String.Pattern (Pattern(..), Replacement(..))
import Effect (Effect, foreachE)
import Effect.Ref as Ref
import Songs (renamedSongs)
import Web.Dom as D
import UiText as Txt

-- | 一覧の 1 曲。value は選択欄 (#songSelect) の値 (曲の番号)、reading は読み (ひらがな)、
-- | seconds は長さ (秒。分からなければ 0)
type Entry = { composer :: String, group :: String, name :: String, value :: String, reading :: String, seconds :: Int }

-- | 曲の選択の状態 (App が持つ)
type Picker =
  { entries :: Ref.Ref (Array Entry) -- 一覧の全曲 (addEntry で足す。選択欄と同じ並び)
  , keys :: Ref.Ref (Array String) -- 曲リスト (曲の識別子の並び)
  , saved :: Ref.Ref (Array Saved) -- 名前を付けて保存した曲リスト
  , active :: Ref.Ref String -- 順に再生する曲リスト (保存した曲リストの名前。空ならいまの曲リスト)
  , openLists :: Ref.Ref (Array String) -- 再生パネルで曲の一覧を開いている曲リスト (名前。空はいまの曲リスト)
  , pending :: Ref.Ref Boolean -- 曲を読み込んだら再生する
  , sel :: D.Element -- 選択欄 (#songSelect)
  , onExport :: Ref.Ref (String -> String -> Array Entry -> Effect Unit) -- 一括出力 (リストの名前 → 形式 → 曲)。App が登録する
  }

-- | 書き出しの形式: ファイルの拡張子と、選択肢に出す名前
exportFormats :: Array (Tuple String String)
exportFormats =
  [ Tuple "mml" "MML", Tuple "mid" "MIDI", Tuple "musicxml" "MusicXML", Tuple "pdf" "PDF", Tuple "tex" "TeX", Tuple "wav" "WAV" ]

-- | songs/index.json の 1 曲: グループ名、曲名、ファイル名 (songs/ の中)、読み、作曲者、長さ (秒)
type LibSong = { group :: String, name :: String, file :: String, reading :: String, composer :: String, seconds :: Int }

-- | songs/index.json (曲の一覧) を読む。形が違う要素は飛ばし、無い項目は既定値 (読み = 空、作曲者 = その他、長さ = 0)
parseLibrary :: String -> Array LibSong
parseLibrary s = A.mapMaybe one (fromMaybe [] (hush (jsonParser s) >>= J.toArray))
  where
  one j = do
    o <- J.toObject j
    let str k = O.lookup k o >>= J.toString
    group <- str "group"
    name <- str "name"
    file <- str "file"
    pure
      { group
      , name
      , file
      , reading: fromMaybe "" (str "reading")
      , composer: fromMaybe Txt.songPicker.otherComposer (str "composer")
      -- 長さは npm run test:update が書く。まだ書かれていない曲も一覧には出し、長さだけを空にする
      , seconds: fromMaybe 0 (O.lookup "seconds" o >>= J.toNumber >>= Int.fromNumber)
      }

-- | 曲名・作曲者名の、原題 (原名) と英語
type Names = Map.Map String { orig :: String, en :: String }

-- | songs/titles.json (日本語の名前 → [原題, 英語] の表) を読む。形が違う要素は飛ばす
parseNames :: String -> { composers :: Names, songs :: Names }
parseNames s = { composers: table "composers", songs: table "songs" }
  where
  root = hush (jsonParser s) >>= J.toObject
  table k = Map.fromFoldable (A.mapMaybe one (maybe [] O.toUnfoldable (root >>= O.lookup k >>= J.toObject)))
  one (Tuple name j) = do
    pair <- A.mapMaybe J.toString <$> J.toArray j
    orig <- A.index pair 0
    en <- A.index pair 1
    pure (Tuple name { orig, en })

-- | 曲の選択ダイアログの、自分で作る曲リストのタブ名
listTab :: String
listTab = Txt.songPicker.playlistTab

-- | 曲を特定するキー (グループ名とタブ区切りの曲名。曲リストの保存に使う)
keyOf :: Entry -> String
keyOf e = e.group <> "\t" <> e.name

-- | 曲の識別子から曲を引く表。曲リストの曲を、一覧の曲と結び付けるのに使う。
-- | 同じ識別子の曲が 2 つあれば、一覧で先にあるほう (後から入れたものが残るので、逆順に入れる)
type Songs = Map.Map String Entry

-- |
-- | 全曲を 1 回たどって作る。曲リストの曲ごとに全曲を探すより速いので、何曲も引くときは、先にこの表を作る
songsByKey :: Array Entry -> Songs
songsByKey es = Map.fromFoldable (map (\e -> Tuple (keyOf e) e) (A.reverse es))

-- | 曲リストの曲のうち、このアプリにあるもの (並びはリストのまま)
-- | (曲名の変更や、ほかの環境で作った JSON の読み込みで、このアプリにない曲が混じることがある)
known :: Songs -> Array String -> Array Entry
known songs = A.mapMaybe (\k -> Map.lookup k songs)

-- | 保存されていた曲のキー (組、タブ、曲名) を、今の曲名のキーにする。曲名を直した曲の表は src/Songs/renamed.json
-- | (起動のたびに曲の数だけ呼ぶので、キーを分けるのは 1 回だけにして、表は文字列の比較だけでたどる)
currentKey :: String -> String
currentKey key = case S.split (Pattern "\t") key of
  [ group, name ] -> group <> "\t" <> A.foldl rename name renamedSongs
  _ -> key
  where
  -- 曲名の全部が一致するものを読み替える。空白で終わる old は、前の部分だけが一致すればよい
  rename name song
    | name == song.old = song.new
    | Just _ <- S.stripSuffix (Pattern " ") song.old
    , Just rest <- S.stripPrefix (Pattern song.old) name = song.new <> rest
    | otherwise = name

-- | 曲リスト 1 つに入れられる曲の数の上限。曲リストは起動のたびに読み直し、開けば全曲の行を作るので、
-- | 多すぎるものを保存すると、ページを開くたびに固まる
maxListSongs :: Int
maxListSongs = 5000

-- | 読み込む曲リストの JSON の大きさの上限 (バイト)。上限の曲数を書き出したファイルが、十分に収まる大きさ
maxImportBytes :: Number
maxImportBytes = 4.0 * 1024.0 * 1024.0

-- | 文字列の配列を localStorage から読む (壊れていれば空)
loadStrings :: String -> Effect (Array String)
loadStrings key = do
  v <- D.lsGet key
  pure (fromMaybe [] (toMaybe v >>= \s -> hush (jsonParser s) >>= J.toArray >>= traverse J.toString))

-- | 作業中の曲リストを保存する
saveKeys :: Array String -> Effect Unit
saveKeys ks = void (D.lsSet storageKeys.playlist (jsonStringify ks))

-- | 名前を付けて保存した曲リスト
type Saved = { name :: String, keys :: Array String }

-- | 名前付きの曲リストを読む (壊れた要素は飛ばす)
loadSaved :: Effect (Array Saved)
loadSaved = do
  v <- D.lsGet storageKeys.playlists
  pure (fromMaybe [] (toMaybe v >>= \s -> hush (jsonParser s) >>= J.toArray >>= traverse one))
  where
  one j = do
    o <- J.toObject j
    name <- O.lookup "name" o >>= J.toString
    keys <- O.lookup "keys" o >>= J.toArray >>= traverse J.toString
    pure { name, keys: map currentKey (A.take maxListSongs keys) }

-- | 名前付きの曲リストを保存する
storeSaved :: Array Saved -> Effect Unit
storeSaved xs = void (D.lsSet storageKeys.playlists (jsonStringify xs))

-- | ファイル名に使えない文字を除く
fileSafe :: String -> String
fileSafe s0 = S.trim (A.foldl (\s c -> S.replaceAll (Pattern c) (Replacement "_") s) s0 [ "/", "\\", ":", "*", "?", "\"", "<", ">", "|" ])

-- | 曲リストを JSON のテキストにする (曲はグループ名・曲名・作曲者で書く)
playlistJson :: String -> Songs -> Array String -> String
playlistJson name byKey ks = jsonStringifyPretty
  { app: "compfms"
  , type: "playlist"
  , version: 1
  , name
  , count: A.length ks
  , songs: ks <#> \k -> case Map.lookup k byKey of
      Just e -> { composer: e.composer, group: e.group, name: e.name }
      Nothing -> case S.split (Pattern "\t") k of
        [ g, n ] -> { composer: "", group: g, name: n }
        _ -> { composer: "", group: "", name: k }
  }

-- | 書き出した曲リストの JSON から曲 (グループ名と曲名) の並びを取り出す
parsePlaylist :: String -> Maybe (Array { group :: String, name :: String })
parsePlaylist s = do
  j <- hush (jsonParser s)
  o <- J.toObject j
  arr <- O.lookup "songs" o >>= J.toArray
  traverse one arr
  where
  one j = do
    o <- J.toObject j
    name <- O.lookup "name" o >>= J.toString
    pure { group: fromMaybe "" (O.lookup "group" o >>= J.toString), name }

-- | i 番目の曲を t 番目の位置へ移す
moveItem :: forall a. Int -> Int -> Array a -> Array a
moveItem i t arr = case A.index arr i of
  Just x -> fromMaybe arr (A.deleteAt i arr >>= A.insertAt t x)
  Nothing -> arr

-- | 並びをランダムに入れ替える (Fisher-Yates)
shuffle :: forall a. Array a -> Effect (Array a)
shuffle arr0 = go (A.length arr0 - 1) arr0
  where
  go i arr
    | i <= 0 = pure arr
    | otherwise = do
        r <- D.random
        let j = Int.floor (r * Int.toNumber (i + 1))
        go (i - 1) (swapAt i j arr)

-- | 配列の i 番目と j 番目を入れ替える (範囲外なら変えない。シャッフルと並べ替えに使う)
swapAt :: forall a. Int -> Int -> Array a -> Array a
swapAt i j arr = case A.index arr i, A.index arr j of
  Just a, Just b -> fromMaybe arr (A.updateAt i b arr >>= A.updateAt j a)
  _, _ -> arr

-- | その曲を読み込む (再生するなら読み込み後に再生)
goTo :: Picker -> Boolean -> String -> Effect Unit
goTo pk playAfter value = do
  Ref.write playAfter pk.pending
  D.setValue pk.sel value
  D.dispatch pk.sel "change"
  v <- D.getValue pk.sel
  -- 編集中の曲を破棄しないことにした場合などは、選ばれていない
  when (v /= value) (Ref.write false pk.pending)

-- | 曲を読み込んだあとに呼ぶ: 再生する予定だったら true (予定は消える)
takePending :: Picker -> Effect Boolean
takePending pk = do
  p <- Ref.read pk.pending
  Ref.write false pk.pending
  pure p

-- | 順に再生する曲リスト。保存した曲リストが削除されていれば、いまの曲リスト (名前は空) に戻す
activeList :: Picker -> Effect Saved
activeList pk = do
  name <- Ref.read pk.active
  sv <- Ref.read pk.saved
  ks <- Ref.read pk.keys
  pure (fromMaybe { name: "", keys: ks } (A.find (\s -> s.name == name) sv))

-- | 曲リスト (name。空はいまの曲リスト) の曲を再生し、続きもそのリストの順に進むようにする。
-- | 編集中の曲を破棄しないことにしたときは、何も変えない
playFrom :: Picker -> String -> String -> Effect Unit
playFrom pk name value = do
  before <- Ref.read pk.active
  Ref.write name pk.active
  goTo pk true value
  v <- D.getValue pk.sel
  when (v /= value) (Ref.write before pk.active)
  renderLists pk

-- | 曲リストの前後の曲へ進む。自動 (曲の終わり) のときは「リスト再生」が入っているときだけ、
-- | 最後まで来たら「ループ」が入っていれば先頭に戻り、なければ止まる
advance :: Picker -> Boolean -> Boolean -> Int -> Effect Unit
advance pk auto playAfter delta = do
  es <- Ref.read pk.entries
  ks <- _.keys <$> activeList pk
  li <- D.getChecked =<< D.qs "#chkList"
  lp <- D.getChecked =<< D.qs "#chkLoop"
  cur <- D.getValue pk.sel
  let
    -- リストの曲のうち、このアプリにあるもの
    items = known (songsByKey es) ks
    n = A.length items
    -- 次 (delta = 1) か前 (-1) の番号。リストにない曲を再生していたら、端から始める
    raw = case A.findIndex (\e -> e.value == cur) items of
      Just i -> i + delta
      Nothing -> if delta >= 0 then 0 else n - 1
    idx
      -- 最後の曲の次は先頭に戻る。ただし自動で進んだときは、ループが切なら止まる
      | raw >= n = if auto && not lp then (-1) else 0
      | raw < 0 = n - 1
      | otherwise = raw
  when (n > 0 && (not auto || li) && idx >= 0) $
    for_ (A.index items idx) \e -> goTo pk playAfter e.value

-- ---------------------------------------------------------------- 再生パネルの曲リスト一覧

-- | 曲リスト一覧の全体を、見出しを押して折り畳めるようにする (初めは開いておく)。
-- | 一括出力の進み具合と中止のボタンは、折り畳んでも見えるように、外に置いてある
-- |
-- | 隠すのは中身 (#playLists) だけなので、折り畳んでいる間も renderLists はそのまま描き直してよい。
-- | リストごとの開閉 (openLists) とは別に覚えるので、開き直すと、前に開いていたリストが開いたまま出る
setupListFolding :: Effect Unit
setupListFolding = do
  toggle <- D.qs "#playListsToggle"
  host <- D.qs "#playLists"
  D.foldable toggle storageKeys.listsShown true (D.setHidden host <<< not)

-- | 曲リスト一覧を描き直す: いまの曲リストと、名前を付けて保存した曲リスト。開いている一覧とスクロール位置は保つ。
-- | 曲や曲リストが変わったとき、曲を読み込んだときに呼ぶ
renderLists :: Picker -> Effect Unit
renderLists pk = do
  host <- D.qs "#playLists"
  -- 作り直すとスクロール位置が消えるので、先に覚えておき、最後に戻す
  scrolls <- D.qsa "#playLists .plsongs" >>= traverse \el -> Tuple <$> D.getData el "list" <*> D.scrollTop el
  -- es 全部の曲、ks 今の曲リストの曲、sv 名前を付けて保存したリスト、act 順に再生する対象のリストの名前、cur 選んでいる曲
  es <- Ref.read pk.entries
  ks <- Ref.read pk.keys
  sv <- Ref.read pk.saved
  act <- _.name <$> activeList pk
  cur <- D.getValue pk.sel
  let
    byKey = songsByKey es
    count xs = show (A.length xs)
    block name title keys = do
      box <- listBlock pk { byKey, act, cur } name title keys
      D.appendChild host box
  -- 今の曲リスト (名前は "") を先頭に、保存したリストを続けて並べる
  D.setHTML host ""
  if A.null ks && A.null sv then emptyNote host Txt.songPicker.listsEmpty
  else do
    block "" (Txt.songPicker.currentList { count: count ks }) ks
    for_ sv \s -> block s.name (Txt.songPicker.savedListOption { name: s.name, count: count s.keys }) s.keys
  -- 作り直した一覧を、覚えておいた位置までスクロールし直す (名前で対応させる)
  D.qsa "#playLists .plsongs" >>= \els -> for_ els \el -> do
    name <- D.getData el "list"
    for_ (lookup name scrolls) (D.setScrollTop el)

-- | 曲リスト 1 つ分: 見出し (押すと曲の一覧を開閉)、再生ボタン、曲の一覧。
-- | 曲の一覧は開いたときに作る (曲の多いリストでも、閉じていれば軽い)
listBlock :: Picker -> { byKey :: Songs, act :: String, cur :: String } -> String -> String -> Array String -> Effect D.Element
listBlock pk { byKey, act, cur } name title keys = do
  box <- D.element "div" "plist"
  D.setClass box "on" (name == act)
  head <- D.element "div" "plhead"
  toggle <- D.textElement "button" "pltoggle" title
  D.setTitle toggle Txt.songPicker.listToggleTip
  songs <- D.element "div" "plsongs"
  D.setData songs "list" name -- 描き直しても、リストごとのスクロール位置を戻せるようにする印
  let
    -- 再生・一括出力・合計の長さは、このアプリにある曲だけを対象にする (曲の一覧には、ない曲も出す)
    entries = known byKey keys
    show' opened = do
      D.setAttr toggle "aria-expanded" (if opened then "true" else "false")
      D.setHidden songs (not opened)
      D.setHTML songs ""
      when opened $ foreachE (A.mapWithIndex Tuple keys) \(Tuple i k) -> D.appendChild songs =<< songButton pk name cur i k (Map.lookup k byKey)
  opened0 <- A.elem name <$> Ref.read pk.openLists
  show' opened0
  D.on toggle "click" \_ -> do
    opened <- not <<< A.elem name <$> Ref.read pk.openLists
    Ref.modify_ (\xs -> if opened then A.snoc xs name else A.filter (_ /= name) xs) pk.openLists
    -- どのリストを開いているかは、次にページを開いたときのために覚えておく
    void <<< D.lsSet storageKeys.openLists <<< jsonStringify =<< Ref.read pk.openLists
    show' opened
  D.appendChild head toggle
  -- リスト全体の長さ (このアプリにある曲の合計)
  appendLength head (sum (map _.seconds entries))
  when (name == act) do
    mark <- D.textElement "span" "pltarget" Txt.songPicker.listTarget
    D.setTitle mark Txt.songPicker.listTargetTip
    D.appendChild head mark
  -- リストの再生: 自動で次の曲へ進む設定 (#chkList) も入れて、最初の (このアプリにある) 曲から始める
  playAll <- miniButton Txt.songPicker.listPlay Txt.songPicker.listPlayTip $ for_ (A.head entries) \e -> do
    chk <- D.qs "#chkList"
    D.setChecked chk true
    playFrom pk name e.value
  D.setDisabled playAll (A.null entries)
  D.appendChild head playAll
  D.appendChild head =<< exportSelect pk (if name == "" then title else name) entries
  D.appendChild box head
  D.appendChild box songs
  pure box

-- | 曲リストの中の 1 曲のボタン: 番号と曲名、長さ、作曲者 (押すとそのリストをここから再生する)。
-- | i は何曲目か (0 から)、k は曲の識別子、entry は曲 (このアプリに無ければ Nothing で、押せないボタンにする)
songButton :: Picker -> String -> String -> Int -> String -> Maybe Entry -> Effect D.Element
songButton pk list cur i k entry = do
  b <- D.element "button" "plsong"
  let number = show (i + 1) <> ". "
  case entry of
    Just e -> do
      -- 足す順番が、そのまま CSS の格子の並びになる: 1 行目に曲名と長さ、2 行目に作曲者
      D.appendChild b =<< D.textElement "span" "name" (number <> e.name)
      appendLength b e.seconds
      D.appendChild b =<< D.textElement "span" "by" e.composer
      D.setClass b "cur" (e.value == cur)
      D.on b "click" \_ -> playFrom pk list e.value
    Nothing -> do
      D.setText b (number <> unavailable k)
      D.setDisabled b true
  pure b

-- | 曲リストの一括出力の選択欄。形式を選ぶとすぐに始める
-- | (選択欄は見出しに戻しておき、同じ形式も続けて選べるようにする)
exportSelect :: Picker -> String -> Array Entry -> Effect D.Element
exportSelect pk listName entries = do
  out <- D.element "select" "mini"
  D.setTitle out Txt.songPicker.listExportTip
  D.setAttr out "aria-label" Txt.songPicker.listExportTip
  D.addOption out Txt.songPicker.listExport ""
  for_ exportFormats \(Tuple ext label) -> D.addOption out label ext
  D.setDisabled out (A.null entries)
  D.on out "change" \_ -> do
    format <- D.getValue out
    D.setValue out ""
    run <- Ref.read pk.onExport
    run listName format entries
  pure out

-- | このアプリに無い曲の表示 (曲の識別子から曲名を取り出す)
unavailable :: String -> String
unavailable k = Txt.songPicker.unavailableSong { name: fromMaybe k (A.last (S.split (Pattern "\t") k)) }

-- ---------------------------------------------------------------- 曲の選択ダイアログ

-- | 作曲者のタブを並べる (並びは UiText.json の composerOrder。ここにない作曲者は最後に出てきた順)
orderComposers :: Array String -> Array String
orderComposers cs =
  A.filter (\c -> A.elem c cs) Txt.songPicker.composerOrder <> A.filter (\c -> not (A.elem c Txt.songPicker.composerOrder)) cs

-- | 下段のタブに出すグループ名 (作曲者名と重なる部分は省く)
subLabel :: String -> String -> String
subLabel composer g
  | Just _ <- S.stripPrefix (Pattern Txt.songPicker.masterpieceGroupPrefix) g = Txt.songPicker.masterpieceTab
  | Just _ <- S.stripPrefix (Pattern Txt.songPicker.folkGroupPrefix) g = Txt.songPicker.folkTab
  | g == composer = Txt.songPicker.allWorksTab
  | otherwise = case S.stripPrefix (Pattern (composer <> " ")) g of
      Just r -> r
      Nothing -> g

-- | 一覧を空にする (作り直すとき)
clearEntries :: Picker -> Effect Unit
clearEntries pk = Ref.write [] pk.entries

-- | 曲名などを変えた曲を、曲リストでも新しい鍵にする
renameKey :: Picker -> String -> String -> Effect Unit
renameKey pk old new = do
  let swap = map \k -> if k == old then new else k
  ks <- swap <$> Ref.read pk.keys
  Ref.write ks pk.keys
  saveKeys ks
  sv <- map (\s -> s { keys = swap s.keys }) <$> Ref.read pk.saved
  Ref.write sv pk.saved
  storeSaved sv

-- | 曲を一覧に足す
addEntry :: Picker -> Entry -> Effect Unit
addEntry pk entry = Ref.modify_ (_ `A.snoc` entry) pk.entries

-- | 半角の英数字・記号 (文字コードが halfWidthEnd より前) の幅 (em)。それ以外 (全角) は 1
halfWidthEm :: Number
halfWidthEm = 0.58

-- | これより前の文字コードを半角とみなす (英数字・記号と、アクセント付きのラテン文字)
halfWidthEnd :: Int
halfWidthEnd = 0x250

-- | 文字列のおおよその幅 (em)
emWidth :: String -> Number
emWidth s = A.foldl (\w c -> w + (if fromEnum c < halfWidthEnd then halfWidthEm else 1.0)) 0.0 (SCU.toCharArray s)

-- | 曲の一覧の列の幅 (em): 最小・最大と、曲名のほかに要る幅
minColEm :: Number
minColEm = 11.0

-- | 列の幅の上限 (em)。長い曲名が 1 つあっても、列が広がりすぎないようにする
maxColEm :: Number
maxColEm = 41.0

-- | 曲名のほかに要る幅 (em)。長さの表示、＋ ボタン、左右の余白の分
colPadEm :: Number
colPadEm = 7.6

-- | カタカナ (ァ〜ヶ) の文字コードの範囲と、対応するひらがなとの差
kataFirst :: Int
kataFirst = 0x30A1

-- | カタカナの範囲の終わり (ヶ)
kataLast :: Int
kataLast = 0x30F6

-- | カタカナの文字コードからこれを引くと、対応するひらがなになる
kanaOffset :: Int
kanaOffset = 0x60

-- | カタカナをひらがなにして小文字にそろえる (読みでの絞り込み用)
normalize :: String -> String
normalize = S.toLower >>> SCU.toCharArray >>> map kana >>> SCU.fromCharArray
  where
  kana c =
    let n = fromEnum c
    in if n >= kataFirst && n <= kataLast then fromMaybe c (toEnum (n - kanaOffset)) else c

-- | 曲の選択ダイアログの状態と要素。描画やボタンの関数はこれを受け取る (newPicker で 1 度だけ作る)
type Dialog =
  { picker :: Picker
  , selSaved :: Ref.Ref String -- 選んでいる保存済みの曲リストの名前
  , composer :: Ref.Ref String -- 上段のタブ (作曲者名か listTab)
  , group :: Ref.Ref String -- 下段のタブ (グループ名)
  , filter :: Ref.Ref String -- 絞り込みの文字 (空でなければ全曲から探す)
  , dlg :: D.Element -- ダイアログ全体 (背景をクリックすると閉じる)
  , cats :: D.Element -- 上段のタブを入れる場所
  , tabs :: D.Element -- 下段のタブを入れる場所
  , list :: D.Element -- 曲の一覧を入れる場所
  , filterBox :: D.Element -- 絞り込みの入力欄
  }

-- | 描き直すときに読んだ値 (行やボタンの処理は、描いた時点の値を使う)。
-- | es 全曲、byKey 曲の識別子から曲を引く表、ks 曲リスト、cur 選んでいる曲の値、q 絞り込みの文字 (normalize 済み)
type View = { es :: Array Entry, byKey :: Songs, ks :: Array String, cur :: String, q :: String }

-- | 曲の選択を作る。曲の一覧・曲リスト・名前付きの曲リストを読み込み、選択欄 (sel) と連動させる。
-- | 返すのは App が使う Picker だけで、ダイアログの状態 (Dialog) はこのモジュールの中に閉じる
newPicker :: D.Element -> Effect Picker
newPicker sel = do
  -- 曲と曲リスト (App からも使う)
  entries <- Ref.new ([] :: Array Entry)
  keys <- loadStrings storageKeys.playlist >>= Ref.new <<< map currentKey <<< A.take maxListSongs
  saved <- loadSaved >>= Ref.new
  active <- Ref.new ""
  openLists <- loadStrings storageKeys.openLists >>= Ref.new
  pending <- Ref.new false
  onExport <- Ref.new \_ _ _ -> pure unit
  let picker = { entries, keys, saved, active, openLists, pending, sel, onExport }
  -- ダイアログの状態と要素
  selSaved <- Ref.new ""
  composer <- Ref.new ""
  group <- Ref.new ""
  filter <- Ref.new ""
  dlg <- D.qs "#songDlg"
  cats <- D.qs "#songCats"
  tabs <- D.qs "#songTabs"
  list <- D.qs "#songList"
  filterBox <- D.qs "#songFilter"
  let ui = { picker, selSaved, composer, group, filter, dlg, cats, tabs, list, filterBox }
  -- ダイアログの操作: 開く・閉じる (×・背景・Esc)・絞り込み
  setupReadingToggle dlg
  D.on' "#btnPickSong" "click" (open ui)
  D.dismissible dlg "#songDlgClose"
  D.on filterBox "input" \_ -> do
    v <- D.getValue filterBox
    Ref.write v filter
    render ui
  D.on sel "edited" \_ -> renderLists picker
  pure picker

-- | 読み (ひらがな) の表示の切り替え (ブラウザに保存。最初は表示)。隠すときはクラス noyomi を付ける (CSS)
setupReadingToggle :: D.Element -> Effect Unit
setupReadingToggle dlg = do
  yomi <- D.qs "#songYomi"
  D.rememberedCheck yomi storageKeys.reading true \on -> D.setClass dlg "noyomi" (not on)

-- | 開く: 絞り込みを空にして、選んでいる曲のタブを出す。選んでいる曲が一覧に無ければ (編集中の曲など)、
-- | 前に見ていたタブ (初めてなら先頭の作曲者)
open :: Dialog -> Effect Unit
open ui = do
  es <- Ref.read ui.picker.entries
  cur <- D.getValue ui.picker.sel
  ac <- Ref.read ui.composer
  -- いま選んでいる曲のタブを開く。曲がなければ、前に開いていたタブか、最初の作曲者
  case A.find (\e -> e.value == cur) es of
    Just e -> do
      Ref.write e.composer ui.composer
      Ref.write e.group ui.group
    Nothing -> when (ac == "") $ for_ (A.head (orderComposers (A.nub (map _.composer es)))) \c -> do
      Ref.write c ui.composer
      for_ (A.find (\e -> e.composer == c) es) \e -> Ref.write e.group ui.group
  Ref.write "" ui.filter
  D.setValue ui.filterBox ""
  render ui
  D.setHidden ui.dlg false
  D.focus ui.filterBox

-- | 曲リストを f で変え、保存して描き直す。曲リストを変える操作はすべてここを通る
-- | (上限の曲数を超える分は、知らせて入れない)
changeKeys :: Dialog -> (Array String -> Array String) -> Effect Unit
changeKeys ui f = do
  ks <- f <$> Ref.read ui.picker.keys
  when (A.length ks > maxListSongs) $ D.alert (Txt.songPicker.listFull { max: show maxListSongs })
  Ref.write (A.take maxListSongs ks) ui.picker.keys
  saveKeys =<< Ref.read ui.picker.keys
  renderLists ui.picker
  renderKeep ui

-- | スクロール位置を保ったまま描き直す (曲リストの変更のとき)
renderKeep :: Dialog -> Effect Unit
renderKeep ui = do
  st <- D.scrollTop ui.list
  render ui
  D.setScrollTop ui.list st

-- | 描き直す: タブと、曲リストのタブなら曲リスト、それ以外は曲の一覧 (絞り込み中は全曲の検索結果)。
-- | 中身を一度空にしてから作り直す。曲リストはクラス pl を付けて 1 列にする
render :: Dialog -> Effect Unit
render ui = do
  es <- Ref.read ui.picker.entries
  cur <- D.getValue ui.picker.sel
  ac <- Ref.read ui.composer
  ag <- Ref.read ui.group
  ks <- Ref.read ui.picker.keys
  q <- normalize <$> Ref.read ui.filter
  D.setHTML ui.cats ""
  D.setHTML ui.tabs ""
  D.setHTML ui.list ""
  -- 絞り込みの言葉があれば全曲から探し、なければ選んでいるタブの曲か曲リストを出す
  let playlist = q == "" && ac == listTab
  D.setClass ui.list "pl" playlist
  D.setStyle ui.list "grid-template-columns" ""
  renderTabs ui es { ac, ag, q, listLength: A.length ks }
  let view = { es, byKey: songsByKey es, ks, cur, q }
  if playlist then renderPlaylist ui view
  else renderSongs ui view (if q == "" then A.filter (\e -> e.composer == ac && e.group == ag) es else search q es)

-- | 上段 (★ 曲リストと作曲者。曲数を添える) と下段 (選んだ作曲者のグループ) のタブ。
-- | 下段はグループが 2 つ以上あるときだけ出す。絞り込み中は、どのタブも選んでいない表示にする
renderTabs :: Dialog -> Array Entry -> { ac :: String, ag :: String, q :: String, listLength :: Int } -> Effect Unit
renderTabs ui es { ac, ag, q, listLength } = do
  let
    count f = A.length (A.filter f es)
    groupsOf c = A.nub (map _.group (A.filter (\e -> e.composer == c) es))
    sub = if ac == listTab then [] else groupsOf ac
    -- 上段のタブ。押すと絞り込みを空にする
    catButton label on act = do
      b <- D.textElement "button" "cat" label
      D.setClass b "on" on
      D.on b "click" \_ -> do
        act
        Ref.write "" ui.filter
        D.setValue ui.filterBox ""
        render ui
      D.appendChild ui.cats b
  -- 曲リストのタブ、続いて作曲者のタブ (曲数付き)。作曲者を選ぶと、その最初のグループを開く
  catButton (listTab <> " (" <> show listLength <> ")") (q == "" && ac == listTab) do
    Ref.write listTab ui.composer
    Ref.write "" ui.group
  foreachE (orderComposers (A.nub (map _.composer es))) \c ->
    catButton (c <> " (" <> show (count (\e -> e.composer == c)) <> ")") (q == "" && c == ac) do
      Ref.write c ui.composer
      for_ (A.head (groupsOf c)) \g -> Ref.write g ui.group
  -- 下段のタブ (選んだ作曲者のグループ)。グループが 1 つだけのときと、絞り込み中は出さない
  when (q == "" && A.length sub > 1) $ foreachE sub \g -> do
    b <- D.textElement "button" "tab" (subLabel ac g <> " (" <> show (count (\e -> e.composer == ac && e.group == g)) <> ")")
    D.setClass b "on" (g == ag)
    D.on b "click" \_ -> do
      Ref.write g ui.group
      render ui
    D.appendChild ui.tabs b
  D.setHidden ui.tabs (q /= "" || A.length sub <= 1)

-- | 絞り込み: 空白で区切った語がすべて、曲名・作曲者・グループ・読みのどこかに含まれる曲
search :: String -> Array Entry -> Array Entry
search q = A.filter hit
  where
  words = A.filter (_ /= "") (S.split (Pattern " ") (S.replaceAll (Pattern "\x3000") (Replacement " ") q))
  hit e =
    let hay = normalize e.name <> " " <> normalize e.composer <> " " <> normalize e.group <> " " <> e.reading
    in A.all (\w -> S.contains (Pattern w) hay) words

-- ---------------------------------------------------------------- 曲の一覧

-- | 曲の一覧 (タブの曲か検索結果)。先頭に「全て曲リストに追加」、続けて 1 曲ずつの行
renderSongs :: Dialog -> View -> Array Entry -> Effect Unit
renderSongs ui { ks, cur, q } shown = do
  -- いま見えている曲 (タブの曲、または検索結果) を、まだ入っていないものだけ一括で曲リストに加える
  let fresh = A.filter (\e -> not (A.elem (keyOf e) ks)) shown
  unless (A.null shown) do
    tools <- D.element "div" "pltools"
    addAll <- miniButton
      (if A.null fresh then Txt.songPicker.allInPlaylist else Txt.songPicker.addAll { target: if q == "" then Txt.songPicker.addAllTargetTab else Txt.songPicker.addAllTargetSearch, count: show (A.length fresh) })
      Txt.songPicker.addAllTip
      (changeKeys ui (\arr -> arr <> map keyOf fresh))
    D.setDisabled addAll (A.null fresh)
    D.appendChild tools addAll
    D.appendChild ui.list tools
  let
    labelOf e = if q == "" then e.name else e.composer <> " / " <> e.name
    -- 曲名の一番長いものが折り返さない幅にそろえる
    colEm = min maxColEm (max minColEm (A.foldl (\m e -> max m (emWidth (labelOf e))) 0.0 shown + colPadEm))
  D.setStyle ui.list "grid-template-columns" ("repeat(auto-fill, minmax(min(100%, " <> show colEm <> "em), 1fr))")
  foreachE shown \e -> songRow ui ks cur e (labelOf e)
  when (A.null shown) $ emptyNote ui.list Txt.songPicker.noMatch

-- | 曲の一覧の 1 行: 曲名 (押すと読み込んで閉じる。再生はしない) と ＋ / ✓ (曲リストに加える / 外す)
songRow :: Dialog -> Array String -> String -> Entry -> String -> Effect Unit
songRow ui ks cur e label = do
  row <- D.element "div" "songrow"
  -- 曲名の釦。選択欄の値を変えて change を起こすと、選択欄から選んだときと同じ処理で読み込まれる
  b <- D.element "button" "song"
  D.setClass b "cur" (e.value == cur)
  songLabel b e label false
  D.on b "click" \_ -> do
    D.setValue ui.picker.sel e.value
    D.dispatch ui.picker.sel "change"
    D.setHidden ui.dlg true
  D.appendChild row b
  -- 曲リストに入れる・外す釦。押すたびに、今の曲リスト (arr) から作り直す
  let inList = A.elem (keyOf e) ks
  ab <- miniButton (if inList then "✓" else "＋") (if inList then Txt.songPicker.removeFromPlaylist else Txt.songPicker.addToPlaylist)
    (changeKeys ui (\arr -> if inList then A.filter (_ /= keyOf e) arr else A.snoc arr (keyOf e)))
  D.setClass ab "in" inList
  D.appendChild row ab
  D.appendChild ui.list row

-- ---------------------------------------------------------------- 曲リスト (「★ 曲リスト」タブ)

-- | 「★ 曲リスト」タブ: 保存・書き出しの操作、シャッフル・空にする、曲の並び (空なら使い方の説明)
renderPlaylist :: Dialog -> View -> Effect Unit
renderPlaylist ui view@{ ks } = do
  playlistTools ui view
  if A.null ks then emptyNote ui.list Txt.songPicker.playlistEmpty
  else do
    tools <- D.element "div" "pltools"
    -- 並べ替え (シャッフル) と、空にする釦。その下に曲を並べる
    shuf <- miniButton Txt.songPicker.shuffle Txt.songPicker.shuffleTip do
      ks' <- Ref.read ui.picker.keys
      sh <- shuffle ks'
      changeKeys ui (const sh)
    clr <- miniButton Txt.songPicker.clear Txt.songPicker.clearTip do
      ok <- D.confirm Txt.songPicker.clearConfirm
      when ok (changeKeys ui (const []))
    D.setDisabled shuf (A.length ks < 2)
    D.appendChild tools shuf
    D.appendChild tools clr
    D.appendChild ui.list tools
    foreachE (A.mapWithIndex Tuple ks) \(Tuple i k) -> playlistRow ui view i k

-- | 名前を付けて保存した曲リストの読み込み・削除・保存と、JSON の書き出し・読み込み
playlistTools :: Dialog -> View -> Effect Unit
playlistTools ui { byKey, ks } = do
  sv <- Ref.read ui.picker.saved
  selN0 <- Ref.read ui.selSaved
  -- 選んでいた保存済みの曲リストが削除されていたら、選んでいない状態にする
  let
    selN = if A.any (\s -> s.name == selN0) sv then selN0 else ""
    chosen = A.find (\s -> s.name == selN) sv
  bar <- D.element "div" "pltools"
  -- 保存済みの曲リストの選択欄
  pick <- D.createElement "select"
  D.setTitle pick Txt.songPicker.savedListsTip
  D.addOption pick Txt.songPicker.savedListsNone ""
  for_ sv \s -> D.addOption pick (Txt.songPicker.savedListOption { name: s.name, count: show (A.length s.keys) }) s.name
  D.setValue pick selN
  D.on pick "change" \_ -> do
    v <- D.getValue pick
    Ref.write v ui.selSaved
    renderKeep ui
  -- 読み込む: いまのリストと置き換える (中身が消えるときは確かめる)
  load <- miniButton Txt.songPicker.load Txt.songPicker.loadTip do
    for_ chosen \s -> do
      ok <- if A.null ks || ks == s.keys then pure true
            else D.confirm (Txt.songPicker.loadConfirm { name: s.name })
      when ok do
        Ref.write "" ui.picker.active -- 読み込んだ曲リストを、順に再生する対象にする
        changeKeys ui (const s.keys)
  D.setDisabled load (selN == "")
  -- 追加で読み込む: いまのリストにない曲だけを後ろに足す
  loadAdd <- miniButton Txt.songPicker.loadAppend Txt.songPicker.loadAppendTip do
    for_ chosen \s ->
      changeKeys ui (\arr -> arr <> A.filter (\k -> not (A.elem k arr)) s.keys)
  D.setDisabled loadAdd (selN == "")
  delete <- miniButton Txt.songPicker.delete Txt.songPicker.deleteTip do
    ok <- D.confirm (Txt.songPicker.deleteConfirm { name: selN })
    when ok do
      storeLists ui (A.filter (\s -> s.name /= selN) sv) ""
  D.setDisabled delete (selN == "")
  save <- miniButton Txt.songPicker.save Txt.songPicker.saveTip (saveAs ui sv selN)
  D.setDisabled save (A.null ks)
  -- JSON ファイルへの書き出しと読み込み
  export <- miniButton Txt.songPicker.exportJson Txt.songPicker.exportJsonTip do
    cur <- Ref.read ui.picker.keys
    let
      -- 保存した曲リストから変えていなければ、その名前をファイル名にする
      name = maybe "" _.name (A.find (\s -> s.name == selN && s.keys == cur) sv)
      file = (if name == "" then Txt.songPicker.exportFileName else fileSafe name) <> ".json"
    D.downloadText file (playlistJson name byKey cur) "application/json"
  D.setDisabled export (A.null ks)
  imp <- importButton ui Txt.songPicker.importJson Txt.songPicker.importJsonTip false
  impAdd <- importButton ui Txt.songPicker.importAppendJson Txt.songPicker.importAppendJsonTip true
  for_ [ pick, load, loadAdd, delete, save, export, imp, impAdd ] (D.appendChild bar)
  D.appendChild ui.list bar

-- | 名前付きの曲リストを保存し直し、selected を選んで描き直す
storeLists :: Dialog -> Array Saved -> String -> Effect Unit
storeLists ui lists selected = do
  Ref.write lists ui.picker.saved
  storeSaved lists
  renderLists ui.picker
  Ref.write selected ui.selSaved
  renderKeep ui

-- | 名前を聞いて、いまの曲リストを保存する (同じ名前があれば確認して上書き)
saveAs :: Dialog -> Array Saved -> String -> Effect Unit
saveAs ui sv selN = do
  r <- toMaybe <$> D.prompt Txt.songPicker.savePrompt selN
  for_ r \raw -> do
    let name = S.trim raw
    when (name /= "") do
      cur <- Ref.read ui.picker.keys
      ok <- if A.any (\s -> s.name == name) sv then D.confirm (Txt.songPicker.overwriteConfirm { name }) else pure true
      when ok $ storeLists ui (A.filter (\s -> s.name /= name) sv `A.snoc` { name, keys: cur }) name

-- | JSON を読み込むボタン (append なら追加、そうでなければ置き換え)。
-- | label の中に隠した file 入力を置くので、label を押すとファイル選択が開く。
-- | 同じファイルをもう一度読み込めるように、値は毎回空にする
importButton :: Dialog -> String -> String -> Boolean -> Effect D.Element
importButton ui label title append = do
  -- ファイルの選択欄は見た目を変えられないので、隠して、ボタンの形の label の中に入れる
  button <- D.textElement "label" "filebtn mini" label
  D.setTitle button title
  input <- D.createElement "input"
  D.setAttr input "type" "file"
  D.setAttr input "accept" ".json,application/json"
  D.setHidden input true
  D.appendChild button input
  let tooLarge = D.alert (Txt.songPicker.importTooLarge { max: show maxListSongs })
  D.onPickFile input \f ->
    -- 大きすぎるファイルは読まずに断る
    if D.fileSize f > maxImportBytes then tooLarge
    else D.readFileBytes f \bytes ->
      case parsePlaylist (D.decodeUtf8 bytes) of
        Nothing -> D.alert Txt.songPicker.importInvalid
        -- 曲の読み替え (importSongs) は曲の数だけ掛かるので、多すぎるものはその前に断る
        Just songs
          | A.length songs > maxListSongs -> tooLarge
          | otherwise -> importSongs ui append songs
  pure button

-- | 読み込んだ曲を曲リストに入れる (append なら、入っていない曲を後ろに足す)。
-- | このアプリに無い曲もそのまま入れて (一覧では「読み込めません」と出る)、その数を知らせる
importSongs :: Dialog -> Boolean -> Array { group :: String, name :: String } -> Effect Unit
importSongs ui append songs = do
  es <- Ref.read ui.picker.entries
  cur <- Ref.read ui.picker.keys
  let
    -- 曲名を直す前に書き出したファイルは、古い曲名を今の名前にしてから探す
    resolve x0 = let x = x0 { name = S.drop 1 (currentKey ("\t" <> x0.name)) } in case A.find (\en -> en.group == x.group && en.name == x.name) es of
      Just en -> keyOf en
      -- グループ名が変わっていても、同じ曲名の曲が 1 つだけならそれを使う
      Nothing -> case A.filter (\en -> en.name == x.name) es of
        [ en ] -> keyOf en
        _ -> x.group <> "\t" <> x.name
    fileKeys = A.nub (map resolve songs)
    -- 追加のときは、すでに入っている曲を除いて後ろに足す
    added = A.filter (\k -> not (A.elem k cur)) fileKeys
    newKeys = if append then cur <> added else fileKeys
    -- 新しく入る曲と、そのうちこのアプリにない曲の数
    adding = if append then added else fileKeys
    missing = A.length adding - A.length (known (songsByKey es) adding)
  ok <- if append || A.null cur || cur == newKeys then pure true
        else D.confirm (Txt.songPicker.importConfirm { count: show (A.length newKeys) })
  when ok do
    unless append (Ref.write "" ui.picker.active)
    changeKeys ui (const newKeys)
    when (missing > 0) $ D.alert (Txt.songPicker.importMissing { count: show missing })

-- | 曲リストの 1 行: 番号、並べ替えのつまみ、曲名 (長さと作曲者も)、▲▼✕
playlistRow :: Dialog -> View -> Int -> String -> Effect Unit
playlistRow ui { byKey, ks, cur } i k = do
  row <- D.element "div" "songrow"
  D.setClass row "plrow" true
  -- 何曲目か
  D.appendChild row =<< D.textElement "span" "num" (show (i + 1))
  grip <- dragGrip ui row i
  D.appendChild row grip
  -- 曲名の釦。こちらは「すべての曲」と違い、押すと、その曲から順に再生を始める
  b <- D.element "button" "song"
  case Map.lookup k byKey of
    Just e -> do
      D.setClass b "cur" (e.value == cur)
      songLabel b e e.name true
      D.on b "click" \_ -> do
        playFrom ui.picker "" e.value
        D.setHidden ui.dlg true
    -- このアプリにない曲は、名前だけを出して押せなくする (リストからは消さない)
    Nothing -> do
      D.setText b (unavailable k)
      D.setDisabled b true
  D.appendChild row b
  -- 並べ替えと削除のボタン (端の行では、その先へ動かすボタンを押せなくする)
  up <- miniButton "▲" Txt.songPicker.moveUp (changeKeys ui (swapAt i (i - 1)))
  D.setDisabled up (i == 0)
  down <- miniButton "▼" Txt.songPicker.moveDown (changeKeys ui (swapAt i (i + 1)))
  D.setDisabled down (i == A.length ks - 1)
  rm <- miniButton "✕" Txt.songPicker.removeFromPlaylist (changeKeys ui (\arr -> fromMaybe arr (A.deleteAt i arr)))
  for_ [ up, down, rm ] (D.appendChild row)
  D.appendChild ui.list row

-- | つかんで上下にドラッグすると行を並べ替えるつまみ (マウス・タッチ両方)
dragGrip :: Dialog -> D.Element -> Int -> Effect D.Element
dragGrip ui row i = do
  grip <- D.textElement "span" "grip" "⠿"
  D.setTitle grip Txt.songPicker.dragTip
  dragTo <- Ref.new i
  let
    clearMarks = do
      rows <- D.qsa "#songList .plrow"
      foreachE rows \r -> do
        D.setClass r "over" false
        D.setClass r "drag" false
  -- 押している間はポインタをつかんだままにして (指が行の外へ出ても届く)、指の下の行を移動先にする
  D.on grip "pointerdown" \e -> do
    D.preventDefault e
    D.setPointerCapture grip (D.evPointerId e)
    Ref.write i dragTo
    D.setClass row "drag" true
  D.on grip "pointermove" \e -> do
    held <- D.hasPointerCapture grip (D.evPointerId e)
    when held do
      rows <- D.qsa "#songList .plrow"
      -- 行の下端が指より下にある最初の行が、指のある行。どの行よりも下なら最後の行
      rs <- traverse D.rect rows
      let
        y = D.evY e
        idx = fromMaybe (A.length rs - 1) (A.findIndex (\r -> y < r.top + r.height) rs)
      Ref.write idx dragTo
      foreachE (A.mapWithIndex Tuple rows) \(Tuple j r) -> D.setClass r "over" (j == idx && j /= i)
  D.on grip "pointerup" \e -> do
    held <- D.hasPointerCapture grip (D.evPointerId e)
    when held do
      D.releasePointerCapture grip (D.evPointerId e)
      t <- Ref.read dragTo
      clearMarks
      when (t /= i) (changeKeys ui (moveItem i t))
  D.on grip "pointercancel" \_ -> clearMarks
  pure grip

-- ---------------------------------------------------------------- 要素を作る小さな関数

-- | 小さなボタン (title は説明)
miniButton :: String -> String -> Effect Unit -> Effect D.Element
miniButton text title act = do
  b <- D.textElement "button" "mini" text
  D.setTitle b title
  D.on b "click" \_ -> act
  pure b

-- | 曲の長さの表示を parent に足す (長さが分からなければ足さない)
-- | parent は曲のボタンか、曲リストの見出し
appendLength :: D.Element -> Int -> Effect Unit
appendLength parent seconds = when (seconds > 0) do
  D.appendChild parent =<< D.textElement "span" "len" (fmtLength seconds)

-- | 曲名のボタンの中身 (曲名、長さ、作曲者 (withComposer のとき)、読み)。並べ方は CSS の .song (長さは右端)
-- | 作曲者は、いろいろな作曲者の曲が混じる「★ 曲リスト」だけに付ける。曲の一覧では、上のタブか、
-- | 検索結果の「作曲者 / 曲名」で分かるので付けない
songLabel :: D.Element -> Entry -> String -> Boolean -> Effect Unit
songLabel b e label withComposer = do
  D.appendChild b =<< D.textElement "span" "name" label
  appendLength b e.seconds
  when withComposer $ D.appendChild b =<< D.textElement "span" "by" e.composer
  when (e.reading /= "") do
    D.appendChild b =<< D.textElement "span" "yomi" e.reading

-- | 何も無いときの説明
emptyNote :: D.Element -> String -> Effect Unit
emptyNote parent text = D.appendChild parent =<< D.textElement "p" "empty" text
