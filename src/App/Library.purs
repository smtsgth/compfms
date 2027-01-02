-- | 曲の一覧と、内蔵曲の追加・削除・曲情報の変更 (収録曲管理)。
-- |   サーバーのない静的なサイトなので、変更はこのブラウザに保存し、一覧を作るときに内蔵曲に重ねる。
-- |   書き出した JSON を読み込めば、ほかの端末にも同じ変更を反映できる。
-- |
-- | このモジュールの中身
-- |   前半: 保存する内容の型と、保存の操作 (実体は Library.js)
-- |   中ほど: 一覧の組み立て (items と setupSongList)
-- |   後半: 「収録曲管理」の操作 (setupLibrary)
module App.Library
  ( Catalog, Source(..), Item, itemText, setupSongList, setupLibrary
  ) where

import Prelude

import App.Env (Env, editingValue)
import App.SongPicker (LibSong)
import App.SongPicker as SP
import Data.Array as A
import Data.Foldable (for_, traverse_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Data.String as S
import Data.Tuple (Tuple(..))
import Effect (Effect, foreachE)
import Effect.Ref as Ref
import Mml as Mml
import Songs (SongEntry, sampleSongs)
import UiText as Txt
import Web.Dom as D

-- ---------------------------------------------------------------- 保存する内容

-- | 画面で変えられる曲の情報
type Info = { name :: String, composer :: String, group :: String, reading :: String }

-- | 曲情報を直した内蔵曲。key はもとの曲の鍵 (「グループ、タブ、曲名」)
type Override = { key :: String, name :: String, composer :: String, group :: String, reading :: String }

-- | 追加した曲 (MML は id を鍵にして IndexedDB に置く)。seconds は一覧に出す長さ (秒)
type Added = { id :: String, name :: String, composer :: String, group :: String, reading :: String, seconds :: Int }

-- | 保存する変更。hidden は消した内蔵曲の鍵
type Lib = { hidden :: Array String, info :: Array Override, added :: Array Added }

-- | 保存した変更を読む (なければ、何も変えていない状態)
foreign import loadLibrary :: Effect Lib
-- | 変更を保存する。書けたら true
foreign import storeLibrary :: Lib -> Effect Boolean
-- | 追加する曲に付ける、重ならない id
foreign import newId :: Effect String
-- | 追加した曲の MML を読む (id、読めたとき、だめなとき)
foreign import getText :: String -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
-- | 追加した曲の MML を保存する (id、本文、できたとき、だめなとき)
foreign import putText :: String -> String -> Effect Unit -> (String -> Effect Unit) -> Effect Unit
-- | 追加した曲の MML を消す
foreign import deleteText :: String -> Effect Unit
-- | 変更と、追加した曲の MML を 1 つの JSON にする
foreign import exportJson :: Lib -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
-- | 書き出した JSON を今の変更に重ねる (追加した曲の MML は、ここで保存する)
foreign import importJson :: String -> Lib -> (Lib -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

-- | 読み込む変更の JSON の大きさの上限 (バイト)。追加した曲の MML も入るので、曲リストより大きい (件数の上限は Library.js)
maxImportBytes :: Number
maxImportBytes = 64.0 * 1024.0 * 1024.0

-- | 曲名の欄に打った言葉の読みを、読みの欄に入れ続ける (曲名の欄、読みの欄)。
-- | 返すのは、入力欄を開いて値を入れたあとに呼ぶ操作 (前に覚えた読みを捨てる)
foreign import followReading :: D.Element -> D.Element -> Effect (Effect Unit)

-- ---------------------------------------------------------------- 曲の一覧

-- | 曲の MML のありか: app.js の中の曲 (番号)、songs/ のファイル、追加した曲 (id)
data Source = Sample Int | File String | User String

-- | 一覧の 1 曲。key は内蔵曲ではもとの曲の鍵 (変更を覚えるのに使う。名前を変えても変わらない)
type Item =
  { key :: String, group :: String, name :: String, composer :: String, reading :: String, seconds :: Int, source :: Source }

-- | 曲の一覧。items は変更を重ねた、いま出している曲 (添字が曲の番号)、
-- | rebuild は一覧を作り直す (曲を追加・変更・削除したあとに呼ぶ)
type Catalog = { items :: Ref.Ref (Array Item), rebuild :: Effect Unit }

-- | 曲の鍵 (グループ名と曲名をタブで区切ったもの)。曲リストも同じ形で曲を覚えている
keyOf :: forall r. { group :: String, name :: String | r } -> String
keyOf x = x.group <> "\t" <> x.name

-- | 一覧に出す曲。並びは app.js の中の曲、追加した曲、songs/ の曲
-- | (songs/ の一覧は後から届くので、最後にすると、先の曲の番号が変わらない)
items :: Lib -> Array SongEntry -> Array LibSong -> Array Item
items lib samples files =
  A.catMaybes (A.mapWithIndex (\i s -> builtin (Sample i) s) samples)
    <> map added lib.added
    <> A.mapMaybe (\s -> builtin (File s.file) s) files
  where
  added a = { key: "user:" <> a.id, group: a.group, name: a.name, composer: a.composer, reading: a.reading, seconds: a.seconds, source: User a.id }
  -- 消した曲は出さず、曲情報を直した曲は直した内容にする
  builtin :: forall r. Source -> { group :: String, name :: String, composer :: String, reading :: String, seconds :: Int | r } -> Maybe Item
  builtin source s@{ seconds } =
    let
      key = keyOf s
      info = maybe { group: s.group, name: s.name, composer: s.composer, reading: s.reading }
        (\o -> { group: o.group, name: o.name, composer: o.composer, reading: o.reading })
        (A.find (\e -> e.key == key) lib.info)
    in
      if A.elem key lib.hidden then Nothing
      else Just { key, group: info.group, name: info.name, composer: info.composer, reading: info.reading, seconds, source }

-- | 曲の MML を取り出す (内蔵の曲、songs/ のファイル、追加した曲)
itemText :: Item -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
itemText item onText onError = case item.source of
  Sample i -> maybe (onError "") (onText <<< _.mml) (A.index sampleSongs i)
  File f -> D.fetchText ("songs/" <> f) onText onError
  User id -> getText id onText onError

-- | 選択欄と曲選択画面に曲の一覧を入れる。内蔵の曲と追加した曲に続けて、songs/index.json の曲 (全曲版) を足す。
-- | 曲の番号 (選択欄の値) は、この並びの 0 からの番号
setupSongList :: Env -> D.Element -> SP.Picker -> Effect Catalog
setupSongList env songSel pk = do
  files <- Ref.new ([] :: Array LibSong)
  current <- Ref.new ([] :: Array Item)
  let
    -- 一覧を作り直す。選んでいた曲は、番号が変わっても選んだままにする
    rebuild = do
      before <- D.getInt (-1) songSel
      old <- Ref.read current
      lib <- loadLibrary
      list <- items lib sampleSongs <$> Ref.read files
      Ref.write list current
      fillList songSel pk list
      let now = A.index old before >>= \o -> A.findIndex (\x -> x.key == o.key) list
      D.setValue songSel (maybe editingValue show now)
      Ref.write (maybe editingValue show now) env.lastSel
      SP.renderLists pk
  rebuild
  SP.setupListFolding
  -- songs/ の曲の一覧は、後から届く。届くまでは空のままで、届いたら一覧を作り直す
  D.fetchText "songs/index.json"
    (\text -> do
      Ref.write (SP.parseLibrary text) files
      rebuild)
    -- 読めないとき (index.html を直接開いたときなど) は、app.js の中の曲だけで使う
    (\_ -> pure unit)
  pure { items: current, rebuild }

-- | 選択欄と曲選択画面の中身を入れ直す。<optgroup> はグループ名ごとに 1 つ作る
fillList :: D.Element -> SP.Picker -> Array Item -> Effect Unit
fillList songSel pk list = do
  D.setHTML songSel ""
  D.addOption songSel Txt.app.editingSong editingValue
  SP.clearEntries pk
  groups <- Ref.new (Map.empty :: Map.Map String D.Element)
  -- 曲の数だけ回るので、foreachE を使う (for_ の類は、曲が多いとスタックがあふれる)
  foreachE (A.mapWithIndex Tuple list) \(Tuple number { composer, group, name, reading, seconds }) -> do
    g <- Map.lookup group <$> Ref.read groups >>= case _ of
      Just g -> pure g
      Nothing -> do
        g <- D.addOptGroup songSel group
        Ref.modify_ (Map.insert group g) groups
        pure g
    let value = show number
    D.addOption g name value
    SP.addEntry pk { composer, group, name, reading, seconds, value }

-- ---------------------------------------------------------------- 収録曲管理

-- | 収録曲管理の操作が使うもの。target は入力欄で変えている曲 (Nothing は追加)、
-- | resetReading は入力欄を開いたあとに呼ぶ (読みの自動入力を始めからにする)、
-- | onAdded は追加した曲を選んだあとに呼ぶ (MML 欄の内容の自動保存)
type Manager =
  { env :: Env
  , catalog :: Catalog
  , songSel :: D.Element
  , picker :: SP.Picker
  , dialog :: D.Element
  , target :: Ref.Ref (Maybe Item)
  , resetReading :: Effect Unit
  , onAdded :: Effect Unit
  }

-- | 「収録曲管理」のボタンと入力欄に操作を付ける
setupLibrary :: Env -> Catalog -> D.Element -> SP.Picker -> Effect Unit -> Effect Unit
setupLibrary env catalog songSel picker onAdded = do
  dialog <- D.qs "#songEditDlg"
  D.dismissible dialog "#songEditClose"
  target <- Ref.new (Nothing :: Maybe Item)
  nameEl <- D.qs "#songEditName"
  readingEl <- D.qs "#songEditReading"
  resetReading <- followReading nameEl readingEl
  let m = { env, catalog, songSel, picker, dialog, target, resetReading, onAdded }
  -- 作曲者を変えたら、グループの候補を、その作曲者のグループが先に出る並びに作り直す
  onPick "#songEditComposerPick" "#songEditComposer" (fillGroups m)
  onPick "#songEditGroupPick" "#songEditGroup" (pure unit)
  D.on' "#songEditComposer" "change" (fillGroups m)
  D.on' "#btnSongAdd" "click" do
    text <- field "#mml"
    if S.trim text == "" then D.alert Txt.library.emptySong
    else openForm m Nothing Txt.library.addTitle { name: "", composer: Txt.library.ownSongs, group: Txt.library.ownSongs, reading: "" }
  D.on' "#btnSongEdit" "click" do
    selected m >>= traverse_ \item ->
      openForm m (Just item) Txt.library.editTitle { name: item.name, composer: item.composer, group: item.group, reading: item.reading }
  D.on' "#songEditSave" "click" (saveForm m)
  D.on' "#btnSongDelete" "click" (selected m >>= traverse_ (deleteSong m))
  D.on' "#btnSongReset" "click" (resetSongs m)
  D.on' "#btnSongExport" "click" do
    lib <- loadLibrary
    exportJson lib (\json -> D.downloadText "compfms-songs.json" json "application/json") (\_ -> D.alert Txt.library.saveFailed)
  input <- D.qs "#fileSongs"
  D.onPickFile input \file ->
    -- 大きすぎるファイルは読まずに断る
    if D.fileSize file > maxImportBytes then D.alert Txt.library.importFailed
    else D.readFileBytes file \bytes -> do
      lib <- loadLibrary
      importJson (D.decodeUtf8 bytes) lib
        (\next -> store next >>= \ok -> when ok catalog.rebuild)
        (\_ -> D.alert Txt.library.importFailed)

-- | 入力欄の値
field :: String -> Effect String
field id = D.qs id >>= D.getValue

-- | 選んでいる曲。曲を選んでいなければ、知らせて Nothing
selected :: Manager -> Effect (Maybe Item)
selected m = do
  i <- D.getInt (-1) m.songSel
  list <- Ref.read m.catalog.items
  case A.index list i of
    Just item -> pure (Just item)
    Nothing -> D.alert Txt.library.chooseFirst $> Nothing

-- | 変更を保存する。書けなければ知らせる
store :: Lib -> Effect Boolean
store lib = do
  ok <- storeLibrary lib
  unless ok $ D.alert Txt.library.saveFailed
  pure ok

-- | 曲情報の入力欄を開く (target が Nothing なら追加)
openForm :: Manager -> Maybe Item -> String -> Info -> Effect Unit
openForm m target title info = do
  Ref.write target m.target
  D.qs "#songEditTitle" >>= \el -> D.setText el title
  for_
    [ { id: "#songEditName", value: info.name }, { id: "#songEditComposer", value: info.composer }
    , { id: "#songEditGroup", value: info.group }, { id: "#songEditReading", value: info.reading }
    ]
    \f -> D.qs f.id >>= \el -> D.setValue el f.value
  m.resetReading
  list <- Ref.read m.catalog.items
  fillPick "#songEditComposerPick" [ { label: "", names: A.nub (map _.composer list) } ]
  fillGroups m
  D.setHidden m.dialog false

-- | グループの選択欄に、登録済みのグループを入れる。入力欄の作曲者のグループを先に、ほかのグループを後に出す
fillGroups :: Manager -> Effect Unit
fillGroups m = do
  composer <- S.trim <$> field "#songEditComposer"
  list <- Ref.read m.catalog.items
  let
    own = A.nub (map _.group (A.filter (\x -> x.composer == composer) list))
    others = A.filter (\g -> not (A.elem g own)) (A.nub (map _.group list))
  fillPick "#songEditGroupPick" [ { label: Txt.library.groupsOfComposer, names: own }, { label: Txt.library.otherGroups, names: others } ]

-- | 登録済みの名前の選択欄の中身を入れ直す。label は見出し (空なら見出しなし)。先頭の「登録済み…」の値は空
fillPick :: String -> Array { label :: String, names :: Array String } -> Effect Unit
fillPick id parts = do
  sel <- D.qs id
  D.setHTML sel ""
  D.addOption sel Txt.library.pickRegistered ""
  for_ (A.filter (\p -> not (A.null p.names)) parts) \p -> do
    parent <- if p.label == "" then pure sel else D.addOptGroup sel p.label
    for_ p.names \name -> D.addOption parent name name

-- | 選択欄 (from) で選んだ名前を入力欄 (to) に入れて、選択欄を「登録済み…」に戻す
onPick :: String -> String -> Effect Unit -> Effect Unit
onPick from to after = D.on' from "change" do
  name <- field from
  when (name /= "") do
    D.qs to >>= \el -> D.setValue el name
    D.qs from >>= \el -> D.setValue el ""
    after

-- | 一覧を作り直して、入力欄を閉じる
finish :: Manager -> Effect Unit
finish m = do
  m.catalog.rebuild
  D.setHidden m.dialog true

-- | 入力欄の「保存」。作曲者を空にすると「自分の曲」、グループを空にすると作曲者名にする。
-- | 曲名がないときと、同じグループに同じ名前の曲があるときは、保存しない
saveForm :: Manager -> Effect Unit
saveForm m = do
  target <- Ref.read m.target
  name <- S.trim <$> field "#songEditName"
  composer <- S.trim <$> field "#songEditComposer"
  group <- S.trim <$> field "#songEditGroup"
  reading <- S.trim <$> field "#songEditReading"
  list <- Ref.read m.catalog.items
  let
    info =
      { name
      , composer: if composer == "" then Txt.library.ownSongs else composer
      , group: if group == "" then (if composer == "" then Txt.library.ownSongs else composer) else group
      , reading
      }
    taken = A.any (\x -> keyOf x == keyOf info && Just x.key /= map _.key target) list
  if name == "" then D.alert Txt.library.needName
  else if taken then D.alert Txt.library.duplicate
  else maybe (addSong m info) (changeInfo m info) target

-- | MML 欄の内容を、新しい曲として加える。MML を保存できてから一覧に載せ、加えた曲を選んだ状態にする
addSong :: Manager -> Info -> Effect Unit
addSong m info = do
  text <- field "#mml"
  id <- newId
  lib <- loadLibrary
  let
    seconds = Int.round (Mml.compile text).duration
    added = { id, name: info.name, composer: info.composer, group: info.group, reading: info.reading, seconds }
    select = do
      list <- Ref.read m.catalog.items
      for_ (A.findIndex (\x -> x.key == "user:" <> id) list) \i -> do
        D.setValue m.songSel (show i)
        Ref.write (show i) m.env.lastSel
        Ref.write false m.env.songDirty
        m.onAdded
        SP.renderLists m.picker
  putText id text
    ( do
        ok <- store lib { added = A.snoc lib.added added }
        when ok do
          finish m
          select
    )
    (\_ -> D.alert Txt.library.saveFailed)

-- | 曲情報を変える。追加した曲はその記録を書き換え、内蔵曲は直した内容を重ねる形で覚える
changeInfo :: Manager -> Info -> Item -> Effect Unit
changeInfo m info item = do
  lib <- loadLibrary
  ok <- store case item.source of
    User id -> lib { added = map (\a -> if a.id == id then a { name = info.name, composer = info.composer, group = info.group, reading = info.reading } else a) lib.added }
    _ -> lib { info = A.snoc (A.filter (\e -> e.key /= item.key) lib.info) { key: item.key, name: info.name, composer: info.composer, group: info.group, reading: info.reading } }
  when ok do
    -- 曲リストは曲名で曲を覚えているので、新しい名前に付け替える
    SP.renameKey m.picker (keyOf item) (keyOf info)
    finish m

-- | 曲を削除する。追加した曲は MML ごと消し、内蔵曲は一覧に出さないようにする
deleteSong :: Manager -> Item -> Effect Unit
deleteSong m item = do
  ok <- D.confirm (Txt.library.deleteConfirm { name: item.name })
  when ok do
    lib <- loadLibrary
    case item.source of
      User id -> do
        stored <- store lib { added = A.filter (\a -> a.id /= id) lib.added }
        when stored $ deleteText id
      _ -> void $ store lib { hidden = A.snoc lib.hidden item.key }
    m.catalog.rebuild

-- | 削除した内蔵曲と、直した曲情報を元に戻す (追加した曲はそのまま)
resetSongs :: Manager -> Effect Unit
resetSongs m = do
  ok <- D.confirm Txt.library.resetConfirm
  when ok do
    lib <- loadLibrary
    stored <- store lib { hidden = [], info = [] }
    when stored do
      foreachE lib.info \e -> SP.renameKey m.picker (keyOf e) e.key
      m.catalog.rebuild
