-- | アプリ本体の組み立て: 曲の一覧・読み込み・自動保存・ファイル・再生の結び付けと、楽譜エディタ向けの窓口。
-- | 音色エディタの操作は App.PatchEditor、鍵盤まわりは App.Keyboard、再生の中身は App.Player にある
module App (init) where

import Prelude

import App.Bank (preset)
import App.Env (Env, HeldKey(..), getPatch, newEnv, showErrors)
import App.Library as Lib
import App.Keyboard (setupKeyboard, updateKeyboardUI, voiceOff, voiceOn)
import App.PatchEditor (initPatchPicker, setupPatchEditor)
import App.Player (ensureAudio, exportWav, fmtTime, masterGain, play, renderSong, safeName, songTime, stop, updateAudioBadge, updatePlayerUI)
import App.Visuals (drawScope, newScope)
import App.SongPicker as SP
import Audio as Au
import Data.Array as A
import Data.Either (Either(..))
import Data.Foldable (for_, lookup, traverse_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Int as Int
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe)
import Data.String as S
import Data.String.Regex (replace, test) as Re
import Data.String.Regex.Flags (global, ignoreCase, noFlags) as Re
import Data.String.Regex.Unsafe (unsafeRegex) as Re
import Effect (Effect, foreachE)
import Effect.Ref as Ref
import Midi as Midi
import MusicXml as MX
import Icons as Icons
import Mml as Mml
import Presets (Patch, drumFirst, extFirst, maxNote, presetBank)
import Score.Model as SM
import SoundFont as SF
import Score.Print as Print
import Songs (sampleSongs)
import UiText as Txt
import Synth.Types (melodicVoices)
import Util (AppApi, fromCharCodes, jsonStringify, readSavedSong, storageKeys)
import Web.Dom as D

-- | 曲の選択欄で「編集中の曲」を表す値 (曲の番号は 0 から)
editingValue :: String
editingValue = "-1"

-- | 編集中の曲を自動保存するまでの、入力が止まってからの時間 (ミリ秒)
autoSaveDelayMs :: Int
autoSaveDelayMs = 400

-- | 何も動いていないときに、画面の変化を確かめる間隔 (ミリ秒)
idleFrameMs :: Int
idleFrameMs = 100

-- | 画面の更新ループを始める。再生状態・鍵盤・オシロスコープと、楽譜の再生位置 (env.onFrame) を更新する。
-- |
-- | 動いている間 (isActive) は毎フレーム (requestAnimationFrame)、何も動いていなければ idleFrameMs ごとに休みながら回す。
-- | 休んでいる間に再生や鍵盤が始まったら、env.wake ですぐに毎フレームの更新に戻る。
-- | wake を呼び忘れても、遅れるのは最大 idleFrameMs だけで、更新が止まることはない
startFrames :: Env -> Effect Unit
startFrames env = do
  sc <- newScope
  -- 休んでいるときのタイマー (0 は、毎フレームの更新の途中)
  resting <- Ref.new 0
  let
    -- 次のフレームで画面を更新し、動いているものがあれば、また次のフレームを頼む。
    -- 再生 (moving)・波形 (sounding)・鍵盤など (active) のどれかが動いていれば、休まない
    next = D.requestAnimationFrame \_ -> do
      now <- Au.currentTime
      moving <- updatePlayerUI env now
      updateKeyboardUI env
      join (Ref.read env.onFrame)
      sounding <- drawScope sc
      active <- isActive env
      if moving || sounding || active then next
      else do
        -- 休む。タイマーが来たら番号を 0 に戻し (= 休みは終わり)、もう 1 回だけ更新して様子を見る
        t <- D.setTimeout idleFrameMs (Ref.write 0 resting *> next)
        Ref.write t resting
    -- 休んでいるときだけ、タイマーを取り消してすぐに更新を始める。動いている間は、次のフレームをもう頼んである
    -- (ここで next を呼ぶと、更新が二重に回ってしまう)
    wake = do
      t <- Ref.read resting
      when (t /= 0) do
        D.clearTimeout t
        Ref.write 0 resting
        next
  Ref.write wake env.wake
  next

-- | 再生中か、鍵盤・パッド・試聴の音を押さえているか
isActive :: Env -> Effect Boolean
isActive env = do
  playing <- Ref.read env.playing
  held <- Ref.read env.held
  pure (playing || not (Map.isEmpty held))

-- | 編集中の曲 (MML テキスト) は localStorage に自動保存する。
-- | 入力中に何度も書かないように、autoSaveDelayMs のあいだ次の呼び出しがなければ書く
saveSongSoon :: Env -> Effect Unit
saveSongSoon env = do
  D.clearTimeout =<< Ref.read env.saveSongTimer
  t <- D.setTimeout autoSaveDelayMs do
    text <- D.getValue =<< D.qs "#mml"
    dirty <- Ref.read env.songDirty
    void $ D.lsSet storageKeys.song (jsonStringify { text, dirty })
  Ref.write t env.saveSongTimer

-- | 曲が編集されたと記録する (編集中の印を付け、曲の選択を「編集中」に戻して、自動保存を予約する)
markEdited :: Env -> Effect Unit
markEdited env = do
  Ref.write true env.songDirty
  sel <- D.qs "#songSelect"
  before <- D.getValue sel
  D.setValue sel editingValue
  when (before /= editingValue) (D.dispatch sel "edited") -- 曲リスト一覧の「選んでいる曲」の印を消す
  saveSongSoon env
  refreshSections

-- | 曲の区切りの一覧 (冒頭を含む)。秒は、その区切りが始まる時刻。区切りのない曲では空
sectionTimes :: Effect (Array { name :: String, time :: Number })
sectionTimes = do
  song <- Mml.compile <$> (D.getValue =<< D.qs "#mml")
  pure if A.null song.sections then []
    else A.cons { name: Txt.app.sectionStart, time: 0.0 } (map (\x -> { name: x.name, time: SM.tickToSec song.tempos x.tick }) song.sections)

-- | 区切りの移動の欄を、今の曲に合わせる
refreshSections :: Effect Unit
refreshSections = do
  xs <- sectionTimes
  nav <- D.qs "#sectionNav"
  D.setHidden nav (A.null xs)
  sel <- D.qs "#sectionSelect"
  D.setHTML sel ""
  forWithIndex_ xs \i x -> D.addOption sel x.name (show i)

-- | 区切りの移動のボタンと選択欄。選んだ区切りの頭から再生する
setupSections :: Env -> Effect Unit
setupSections env = do
  sel <- D.qs "#sectionSelect"
  let
    go i = do
      xs <- sectionTimes
      for_ (A.index xs i) \x -> do
        D.setValue sel (show i)
        play env x.time
    -- 今の位置 (止まっていれば、選択欄で選んでいる区切り) から、前後の区切りを選ぶ
    step d = do
      xs <- sectionTimes
      now <- songTime env
      chosen <- D.getInt 0 sel
      let
        at = maybe chosen (\t -> A.length (A.takeWhile (\x -> x.time <= t + 0.05) xs) - 1) now
        -- 「前」は、区切りの頭から 2 秒より後なら、まず今の区切りの頭へ戻る
        back = case now, A.index xs at of
          Just t, Just x | t - x.time > 2.0 -> at
          _, _ -> at - 1
      go (max 0 (min (A.length xs - 1) (if d < 0 then back else at + 1)))
  D.on sel "change" \_ -> D.getInt 0 sel >>= go
  D.on' "#btnSecPrev" "click" (step (-1))
  D.on' "#btnSecNext" "click" (step 1)
  D.on' "#mml" "input" refreshSections
  refreshSections

-- | MML を差し替えて楽譜エディタなどへ知らせる。
-- | 再生を止め、エラー表示を消し、曲の長さの表示を更新してから、songLoaded に登録された処理
-- | (曲リストの続き再生、楽譜エディタの読み込み直し) を呼ぶ
setSongText :: Env -> String -> Effect Unit
setSongText env text = do
  stop env
  mml <- D.qs "#mml"
  D.setValue mml text
  showErrors []
  let song = Mml.compile text
  Ref.write Nothing env.song
  pos <- D.qs "#position"
  D.setText pos (fmtTime 0.0 <> " / " <> fmtTime song.duration)
  refreshSections
  ls <- Ref.read env.songLoaded
  foreachE ls identity

-- | 曲の一覧。files は songs/ の一覧 (読み込めるまで空)、items は変更を重ねた、いま出している曲 (添字が曲の番号)、
-- | rebuild は一覧を作り直す (曲を追加・変更・削除したあとに呼ぶ)
type Catalog = { files :: Ref.Ref (Array SP.LibSong), items :: Ref.Ref (Array Lib.Item), rebuild :: Effect Unit }

-- | 曲の MML を取り出す (内蔵の曲、songs/ のファイル、追加した曲)
itemText :: Lib.Item -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
itemText item onText onError = case item.source of
  Lib.Sample i -> maybe (onError "") (onText <<< _.mml) (A.index sampleSongs i)
  Lib.File f -> D.fetchText ("songs/" <> f) onText onError
  Lib.User id -> Lib.getText id onText onError

-- | 曲を読み込む (i は曲の番号)。読み込んだ曲は「編集していない」状態になる
loadSong :: Env -> Catalog -> Int -> Effect Unit
loadSong env cat i = do
  Ref.write false env.songDirty
  list <- Ref.read cat.items
  for_ (A.index list i) \item -> itemText item
    (\text -> do
      -- 取得している間に別の曲に変えていたら読み込まない
      sel <- D.getValue =<< D.qs "#songSelect"
      when (sel == show i) do
        setSongText env text
        saveSongSoon env)
    (\err -> showErrors [ Txt.app.libraryLoadFailed { file: item.name, error: err } ])

-- | MIDI に書き出すときの GM の楽器番号 (拡張音色は近い GM 楽器、ドラム音色は 0)
gmOf :: Array Patch -> Int -> Int
gmOf bank patch
  | patch < extFirst = patch
  | otherwise = case A.index bank patch of
      Just p | p.gm >= 0 -> p.gm
      _ -> case A.index presetBank patch of
        Just p | p.gm >= 0 -> p.gm
        _ -> 0

-- | アプリを組み立てる入口。
-- | 状態を作り、各部品 (曲の一覧・再生・音色エディタ・鍵盤・曲選択) に操作を結び付け、保存された曲を復元して、
-- | 画面の更新ループを始める。楽譜エディタから呼ぶ操作を AppApi として返す
init :: Effect AppApi
init = do
  Icons.fillUiIcons
  env <- newEnv -- 状態 (保存した音色バンクもここで読み込む)
  songSel <- D.qs "#songSelect"
  mml <- D.qs "#mml"
  -- 音色の選択欄 (楽譜エディタと音色エディタ) を、押すとダイアログが開くようにする
  initPatchPicker "#scPatch"
  initPatchPicker "#patchSelect"
  -- 曲: 一覧・曲選択画面・曲リスト → 保存した曲の復元 → 選び直し・ファイル・再生
  pk <- SP.newPicker songSel
  cat <- setupSongList env songSel pk
  setupLibrary env cat songSel pk
  setupPlaylist env pk
  setupListExport env cat pk
  restoreSong env cat songSel
  setupSongSelect env cat songSel mml
  setupSongFiles env pk songSel mml
  setupPlayback env mml
  -- 音色エディタと鍵盤
  setupPatchEditor env
  setupKeyboard env
  setupCredits
  -- 画面の更新ループ
  updateAudioBadge
  startFrames env
  pure (appApi env mml)

-- | 「曲の出典」のダイアログ (中身は index.html に書いてある)
setupCredits :: Effect Unit
setupCredits = do
  dlg <- D.qs "#creditsDlg"
  D.on' "#btnCredits" "click" (D.setHidden dlg false)
  D.dismissible dlg "#creditsClose"

-- | 選択欄と曲選択画面に曲の一覧を入れる。内蔵の曲と追加した曲に続けて、songs/index.json の曲 (全曲版) を足す。
-- | 曲の番号 (選択欄の値) は、この並びの 0 からの番号
setupSongList :: Env -> D.Element -> SP.Picker -> Effect Catalog
setupSongList env songSel pk = do
  files <- Ref.new ([] :: Array SP.LibSong)
  items <- Ref.new ([] :: Array Lib.Item)
  let
    -- 一覧を作り直す。選んでいた曲は、番号が変わっても選んだままにする
    rebuild = do
      before <- D.getInt (-1) songSel
      old <- Ref.read items
      lib <- Lib.loadLibrary
      list <- Lib.items lib sampleSongs <$> Ref.read files
      Ref.write list items
      D.setHTML songSel ""
      D.addOption songSel Txt.app.editingSong editingValue
      SP.clearEntries pk
      -- 1 曲を選択欄と曲選択画面の両方に足す。<optgroup> はグループ名ごとに 1 つ作る
      groups <- Ref.new (Map.empty :: Map.Map String D.Element)
      forWithIndex_ list \number { composer, group, name, reading, seconds } -> do
        g <- Map.lookup group <$> Ref.read groups >>= case _ of
          Just g -> pure g
          Nothing -> do
            g <- D.addOptGroup songSel group
            Ref.modify_ (Map.insert group g) groups
            pure g
        let value = show number
        D.addOption g name value
        SP.addEntry pk { composer, group, name, reading, seconds, value }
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
  pure { files, items, rebuild }

-- | 曲の管理: 追加 (MML 欄の内容)・曲情報の変更・削除・元に戻す・変更の書き出しと読み込み
setupLibrary :: Env -> Catalog -> D.Element -> SP.Picker -> Effect Unit
setupLibrary env cat songSel pk = do
  dlg <- D.qs "#songEditDlg"
  D.dismissible dlg "#songEditClose"
  -- 入力欄で変えている曲 (Nothing は追加)
  target <- Ref.new (Nothing :: Maybe Lib.Item)
  let
    selected = do
      i <- D.getInt (-1) songSel
      list <- Ref.read cat.items
      case A.index list i of
        Just item -> pure (Just item)
        Nothing -> D.alert Txt.library.chooseFirst $> Nothing
    field id = D.qs id >>= D.getValue
    fill id v = D.qs id >>= \el -> D.setValue el v
    open t title info = do
      Ref.write t target
      D.qs "#songEditTitle" >>= \el -> D.setText el title
      fill "#songEditName" info.name
      fill "#songEditComposer" info.composer
      fill "#songEditGroup" info.group
      fill "#songEditReading" info.reading
      D.setHidden dlg false
    store lib = do
      ok <- Lib.storeLibrary lib
      unless ok $ D.alert Txt.library.saveFailed
      pure ok
    done = do
      cat.rebuild
      D.setHidden dlg true
    keyOf :: forall r. { group :: String, name :: String | r } -> String
    keyOf x = x.group <> "\t" <> x.name
    save = do
      t <- Ref.read target
      name <- S.trim <$> field "#songEditName"
      composer <- S.trim <$> field "#songEditComposer"
      group <- S.trim <$> field "#songEditGroup"
      reading <- S.trim <$> field "#songEditReading"
      list <- Ref.read cat.items
      let
        info =
          { name
          , composer: if composer == "" then Txt.library.ownSongs else composer
          , group: if group == "" then (if composer == "" then Txt.library.ownSongs else composer) else group
          , reading
          }
        taken = A.any (\x -> keyOf x == keyOf info && Just x.key /= map _.key t) list
      if name == "" then D.alert Txt.library.needName
      else if taken then D.alert Txt.library.duplicate
      else do
        lib <- Lib.loadLibrary
        case t of
          Nothing -> do
            text <- field "#mml"
            id <- Lib.newId
            let seconds = Int.round (Mml.compile text).duration
            Lib.putText id text
              ( do
                  ok <- store lib { added = A.snoc lib.added { id, name, composer: info.composer, group: info.group, reading, seconds } }
                  when ok do
                    done
                    -- 追加した曲を選んだ状態にする
                    added <- Ref.read cat.items
                    for_ (A.findIndex (\x -> x.key == "user:" <> id) added) \i -> do
                      D.setValue songSel (show i)
                      Ref.write (show i) env.lastSel
                      Ref.write false env.songDirty
                      saveSongSoon env
                      SP.renderLists pk
              )
              (\_ -> D.alert Txt.library.saveFailed)
          Just item -> do
            ok <- store case item.source of
              Lib.User id -> lib { added = map (\a -> if a.id == id then a { name = info.name, composer = info.composer, group = info.group, reading = info.reading } else a) lib.added }
              _ -> lib { info = A.snoc (A.filter (\e -> e.key /= item.key) lib.info) { key: item.key, name: info.name, composer: info.composer, group: info.group, reading: info.reading } }
            when ok do
              -- 曲リストは曲名で曲を覚えているので、新しい名前に付け替える
              SP.renameKey pk (keyOf item) (keyOf info)
              done
  D.on' "#btnSongAdd" "click" do
    text <- field "#mml"
    if S.trim text == "" then D.alert Txt.library.emptySong
    else open Nothing Txt.library.addTitle { name: "", composer: Txt.library.ownSongs, group: Txt.library.ownSongs, reading: "" }
  D.on' "#btnSongEdit" "click" do
    selected >>= traverse_ \item -> open (Just item) Txt.library.editTitle { name: item.name, composer: item.composer, group: item.group, reading: item.reading }
  D.on' "#songEditSave" "click" save
  D.on' "#btnSongDelete" "click" do
    selected >>= traverse_ \item -> do
      ok <- D.confirm (Txt.library.deleteConfirm { name: item.name })
      when ok do
        lib <- Lib.loadLibrary
        case item.source of
          Lib.User id -> do
            stored <- store lib { added = A.filter (\a -> a.id /= id) lib.added }
            when stored $ Lib.deleteText id
          _ -> void $ store lib { hidden = A.snoc lib.hidden item.key }
        cat.rebuild
  D.on' "#btnSongReset" "click" do
    ok <- D.confirm Txt.library.resetConfirm
    when ok do
      lib <- Lib.loadLibrary
      stored <- store lib { hidden = [], info = [] }
      when stored do
        for_ lib.info \e -> SP.renameKey pk (keyOf e) e.key
        cat.rebuild
  D.on' "#btnSongExport" "click" do
    lib <- Lib.loadLibrary
    Lib.exportJson lib (\json -> D.downloadText "compfms-songs.json" json "application/json") (\_ -> D.alert Txt.library.saveFailed)
  input <- D.qs "#fileSongs"
  D.onPickFile input \f -> D.readFileBytes f \bytes -> do
    lib <- Lib.loadLibrary
    Lib.importJson (D.decodeUtf8 bytes) lib
      (\next -> store next >>= \ok -> when ok cat.rebuild)
      (\_ -> D.alert Txt.library.importFailed)

-- | 曲リスト: 読み込んだ曲を再生する予定なら再生し、曲が終わったら次へ進む。◀ ▶ で前後の曲。
-- | 曲の読み込みは取得を待つことがあるので、再生は「読み込んだあと」の処理 (songLoaded) に登録する
setupPlaylist :: Env -> SP.Picker -> Effect Unit
setupPlaylist env pk = do
  -- 曲を読み込み終えたときの処理: 再生の予定 (pending) があれば 1 回だけ取り出して再生し、選んでいる曲の印を付け直す
  Ref.modify_ (_ `A.snoc` (do
    go <- SP.takePending pk
    when go (play env 0.0)
    SP.renderLists pk)) env.songLoaded
  -- 曲が最後まで鳴ったら、次の曲へ進んで再生を続ける
  Ref.write (SP.advance pk true true 1) env.onEnd
  -- ◀ ▶ は、再生中に押したときだけ、移った先の曲も再生する
  setupSections env
  D.on' "#btnPrev" "click" (Ref.read env.playing >>= \pl -> SP.advance pk false pl (-1))
  D.on' "#btnNext" "click" (Ref.read env.playing >>= \pl -> SP.advance pk false pl 1)

-- | 自動保存した曲があれば戻し、なければ最初の内蔵曲を読み込む。
-- | 保存した内容が内蔵の曲と同じで、編集していなければ、その曲を選んだ状態にする
restoreSong :: Env -> Catalog -> D.Element -> Effect Unit
restoreSong env cat songSel = do
  list <- Ref.read cat.items
  saved <- readSavedSong <<< fromMaybe "null" <<< toMaybe <$> D.lsGet storageKeys.song
  if saved.ok && S.trim saved.text /= "" then do
    Ref.write saved.dirty env.songDirty
    let
      -- idx 保存した内容とまったく同じ内蔵曲の番号、ls 選択欄に入れる値 (編集した曲は「編集中の曲」)
      idx = A.findIndex (\x -> case x.source of
        Lib.Sample k -> map _.mml (A.index sampleSongs k) == Just saved.text
        _ -> false) list
      ls = case idx of
        Just i | not saved.dirty -> show i
        _ -> editingValue
    Ref.write ls env.lastSel
    D.setValue songSel ls
    setSongText env saved.text
  else do
    D.setValue songSel "0"
    loadSong env cat 0

-- | 曲の選択 (編集中の曲を捨てるときは確認する) と、MML 欄の編集。
-- | env.lastSel は直前の選択。「編集中の曲」を選んだときや、確認でやめたときは、そこへ戻す
setupSongSelect :: Env -> Catalog -> D.Element -> D.Element -> Effect Unit
setupSongSelect env cat songSel mml = do
  D.on songSel "change" \_ -> do
    -- 値は曲の番号。「編集中の曲」は負の数
    i <- D.getInt (-1) songSel
    last <- Ref.read env.lastSel
    if i < 0 then D.setValue songSel last
    else do
      dirty <- Ref.read env.songDirty
      ok <- if dirty then D.confirm Txt.app.confirmDiscardForSample else pure true
      if not ok then D.setValue songSel last
      else do
        Ref.write (show i) env.lastSel
        loadSong env cat i
  D.on mml "input" \_ -> do
    Ref.write editingValue env.lastSel
    markEdited env

-- | 楽譜 (PDF / TeX) に書く題名と作曲者名の表記を選ぶ欄と、選んだ値を覚える localStorage のキー。
-- | 値は "ja" (曲の一覧と同じ日本語)、"orig" (原題・原名)、"en" (英語)
sheetNameSelects :: Array { sel :: String, key :: String }
sheetNameSelects = [ { sel: "#sheetTitleLang", key: storageKeys.sheetTitle }, { sel: "#sheetComposerLang", key: storageKeys.sheetComposer } ]

-- | 表記を選ぶ欄に、前回選んだ値を戻し、選び直したら覚える
setupSheetNames :: Effect Unit
setupSheetNames = for_ sheetNameSelects \s -> do
  el <- D.qs s.sel
  saved <- D.lsGet s.key
  for_ (toMaybe saved) \v -> when (A.elem v [ "ja", "orig", "en" ]) $ D.setValue el v
  D.on el "change" \_ -> void (D.lsSet s.key =<< D.getValue el)

-- | 曲名と作曲者名を、選んだ表記に置き換えて onDone に渡す。
-- | 対訳の表 songs/titles.json (tools/make_titles.py が作る) は大きいので、日本語以外を選んだときに初めて読む。
-- | 読んだ表はアプリでは覚えておかない (2 回目からは、ブラウザのキャッシュから読まれるので速い)。表にない曲 (オリジナル曲や、開いたファイル) は、元の名前のままにする
sheetNames :: { title :: String, composer :: String } -> ({ title :: String, composer :: String } -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
sheetNames song onDone onError = do
  titleLang <- D.getValue =<< D.qs "#sheetTitleLang"
  composerLang <- D.getValue =<< D.qs "#sheetComposerLang"
  if titleLang == "ja" && composerLang == "ja" then onDone song
  else D.fetchText "songs/titles.json"
    ( \text ->
        let
          -- lang ("orig" 原題、"en" 英語) の名前を表から選ぶ。"ja" と、表に無い名前は、元のまま返す
          names = SP.parseNames text
          pick lang table s = case lang, Map.lookup s table of
            "orig", Just n -> n.orig
            "en", Just n -> n.en
            _, _ -> s
        in
          onDone { title: pick titleLang names.songs song.title, composer: pick composerLang names.composers song.composer }
    )
    onError

-- | 曲を、選んだ形式 (SP.exportFormats の拡張子) のファイルの中身にして onDone に渡す。
-- | PDF と WAV は出来上がるまで時間がかかるので、結果は後から届く。MML の書き間違いは、読める部分だけを書き出す
fileOf :: Env -> String -> { title :: String, composer :: String } -> String -> (D.Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
fileOf env format song@{ title } text onDone onError = do
  bank <- Ref.read env.bank
  let
    patchName i = maybe "" _.name (A.index bank i)
    withSheet use = sheetNames song (\n -> use { title: n.title, composer: n.composer, score: (SM.importMML text).score, patchName }) onError
  case format of
    "mid" -> onDone (D.bytesBlob (Midi.fromMML text (gmOf bank)).bytes "audio/midi")
    "musicxml" -> onDone (D.textBlob (MX.fromMML text { title, gmOf: gmOf bank, patchName }).text "application/vnd.recordare.musicxml+xml")
    "pdf" -> withSheet \sheet -> Print.sheetPdf sheet onDone onError
    "tex" -> withSheet \sheet -> onDone (D.textBlob (Print.sheetTex sheet) "text/x-tex")
    "wav" -> renderSong env (Mml.compile text) onDone onError
    _ -> onDone (D.textBlob (crlf text) "text/plain")

-- | 改行を CRLF にそろえる (Windows のメモ帳でも改行されるように)
crlf :: String -> String
crlf = Re.replace (Re.unsafeRegex "\\r?\\n" Re.global) "\r\n"

-- | 曲リストの曲の MML (選択欄の値は曲の番号)
songText :: Catalog -> SP.Entry -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
songText cat e onText onError = do
  list <- Ref.read cat.items
  case Int.fromString e.value >>= A.index list of
    Just item -> itemText item onText onError
    Nothing -> onError ""

-- | 曲リストの一括出力。1 曲ずつファイルにして、最後に 1 つの ZIP で保存する。
-- | 進み具合は曲リスト一覧の上 (#listExport) に出す。始めた後に「中止」を押すと、作りかけの曲が終わった所でやめる。
-- | run は出力の番号で、中止や次の出力で進む (番号が変わっていたら、古い出力は止まる)
setupListExport :: Env -> Catalog -> SP.Picker -> Effect Unit
setupListExport env cat pk = do
  box <- D.qs "#listExport"
  label <- D.qs "#listExportText"
  cancel <- D.qs "#listExportCancel"
  run <- Ref.new 0
  let
    -- 進み具合を出す。busy は出力の途中か (「中止」のボタンを出す)
    say busy text = do
      D.setText label text
      D.setHidden box false
      D.setHidden cancel (not busy)
    start name format entries = do
      id <- Ref.modify (_ + 1) run
      let alive k = Ref.read run >>= \now -> when (now == id) k
      exportSongs { alive, say, textOf: songText cat, fileOf: fileOf env format } name format entries
  D.on cancel "click" \_ -> do
    Ref.modify_ (_ + 1) run
    say false Txt.songPicker.exportCancelled
  Ref.write start pk.onExport

-- | 一括出力で、画面や曲の取得とやりとりする窓口。
-- |   alive   この出力がまだ続いていれば、続きを実行する
-- |   say     進み具合を画面に出す
-- |   textOf  曲の MML を取得する
-- |   fileOf  MML をファイルの中身にする
type ExportJob =
  { alive :: Effect Unit -> Effect Unit
  , say :: Boolean -> String -> Effect Unit
  , textOf :: SP.Entry -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
  , fileOf :: { title :: String, composer :: String } -> String -> (D.Blob -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
  }

-- | entries を 1 曲ずつ順に作り (同時に作ると、長い曲の WAV でメモリーが足りなくなるため)、ZIP で保存する。
-- | 作れなかった曲は飛ばして、最後にまとめて知らせる
exportSongs :: ExportJob -> String -> String -> Array SP.Entry -> Effect Unit
exportSongs job name format entries = step 0 [] []
  where
  total = A.length entries
  formatName = fromMaybe format (lookup format SP.exportFormats)
  -- ファイル名の先頭の番号。並べ替えても曲リストの順になるように、けた数をそろえる
  number i = S.joinWith "" (A.replicate (S.length (show total) - S.length (show i)) "0") <> show i
  skipped songs = Txt.songPicker.exportSkipped { songs: S.joinWith "、" songs }
  fail error = job.say false (Txt.songPicker.exportFailed { error })
  -- i 曲目 (0 から) を作る。files はできたファイル、failed は作れなかった曲の名前
  step i files failed = job.alive case A.index entries i of
    Nothing -> finish files failed
    Just e -> do
      job.say true (Txt.songPicker.exporting { name, format: formatName, done: show (i + 1), total: show total, song: e.name })
      let
        -- 次の曲は、画面が固まらないように、一度ブラウザに処理を返してから始める
        next files' failed' = void $ D.setTimeout 0 (step (i + 1) files' failed')
        skip _ = next files (A.snoc failed e.name)
        add blob = next (A.snoc files { name: number (i + 1) <> " " <> SP.fileSafe e.name <> "." <> format, blob }) failed
      void $ D.setTimeout 0 $ job.textOf e (\text -> job.alive (job.fileOf { title: e.name, composer: e.composer } text add skip)) skip
  finish files failed
    | A.null files = fail (skipped failed)
    | otherwise = do
        job.say true (Txt.songPicker.exportZip { name })
        Print.zipFiles files (format /= "wav")
          (\zip -> job.alive do
            D.downloadBlobImpl (SP.fileSafe name <> " (" <> formatName <> ").zip") zip
            job.say false (Txt.songPicker.exportDone { name, count: show (A.length files) } <> (if A.null failed then "" else " " <> skipped failed)))
          (\error -> job.alive (fail error))

-- | 曲をファイルに保存するボタンと、ファイルを開く操作
setupSongFiles :: Env -> SP.Picker -> D.Element -> D.Element -> Effect Unit
setupSongFiles env pk songSel mml = do
  setupSheetNames
  setupSaveButtons env pk songSel mml
  fileMml <- D.qs "#fileMml"
  D.onPickFile fileMml \f -> do
    -- 編集中の曲が消えるので、変更があれば先に確かめる
    dirty <- Ref.read env.songDirty
    ok <- if dirty then D.confirm Txt.app.confirmDiscardForFile else pure true
    when ok $ D.readFileBytes f (openFile env (D.fileName f))

-- | 保存のボタン。どれも MML 欄の内容から作り、書き間違いがあれば知らせたうえで、読める部分だけを保存する。
-- | MML・MIDI・MusicXML はその場で、PDF と TeX は (題名の対訳を読むことがあるので) 後から出来上がる
setupSaveButtons :: Env -> SP.Picker -> D.Element -> D.Element -> Effect Unit
setupSaveButtons env pk songSel mml = do
  onSave "#btnSaveMml" \name text -> D.downloadText (name <> ".mml") (crlf text) "text/plain"
  -- MIDI と MusicXML の楽器番号と名前は、音色編集で変えたものも含む、いまの音色バンクから決める
  onSave "#btnSaveMidi" \name text -> do
    bank <- Ref.read env.bank
    let r = Midi.fromMML text (gmOf bank)
    showErrors r.errors
    D.downloadBytes (name <> ".mid") r.bytes "audio/midi"
  onSave "#btnSaveXml" \name text -> do
    bank <- Ref.read env.bank
    let r = MX.fromMML text { title: name, gmOf: gmOf bank, patchName: \i -> maybe "" _.name (A.index bank i) }
    showErrors r.errors
    D.downloadText (name <> ".musicxml") r.text "application/vnd.recordare.musicxml+xml"
  onSave "#btnSavePdf" \name text -> do
    song <- about name
    btn <- D.qs "#btnSavePdf"
    done <- D.busy btn Txt.player.pdfExporting
    showErrors (SM.importMML text).errors
    -- ボタンの表示が変わってから始める (長い曲では、割り付けに数秒かかる)
    void $ D.setTimeout 20 $ fileOf env "pdf" song text
      (\blob -> D.downloadBlobImpl (name <> ".pdf") blob *> done)
      (\error -> showErrors [ Txt.player.pdfFailed { error } ] *> done)
  onSave "#btnSaveTex" \name text -> do
    song <- about name
    showErrors (SM.importMML text).errors
    fileOf env "tex" song text (D.downloadBlobImpl (name <> ".tex"))
      (\error -> showErrors [ Txt.player.texFailed { error } ])
  where
  -- ボタンを押したら、保存するファイルの名前 (拡張子なし) と MML を渡して save を実行する
  -- MML は押した時点の内容を使う (作っている途中で書き換えても、保存するファイルは変わらない)
  onSave id save = D.on' id "click" do
    name <- baseName
    save name =<< D.getValue mml
  -- 曲を選んでいればその曲名、そうでなければ song
  -- 選択欄の値は曲の番号で、曲を選んでいなければ負の数。safeName はファイル名に使えない文字を除くので、
  -- 何も残らなければ、やはり song にする
  baseName = do
    i <- D.getInt (-1) songSel
    t <- D.selectedText songSel
    let s = safeName (if i >= 0 then t else "song")
    pure (if s == "" then "song" else s)
  -- 楽譜に書く題名と作曲者 (編集中の曲では、作曲者は分からないので空)
  about name = do
    v <- D.getValue songSel
    entry <- A.find (\e -> e.value == v) <$> Ref.read pk.entries
    pure { title: maybe name _.name entry, composer: maybe "" _.composer entry }

-- | 読み込んだファイルを MML 欄に入れる。MIDI と MusicXML は楽譜モデルを経て MML に変換する。
-- | 拡張子か先頭の内容 (MIDI は MThd・RIFF) で種類を判定し、どちらでもなければ UTF-8 の MML とみなす。
-- | 読み込んだ曲は「編集中の曲」の扱いにする
openFile :: Env -> String -> Array Int -> Effect Unit
openFile env name bytes =
  -- MusicXML は、圧縮の伸長が終わってから結果が届く (その間は、前の曲のまま)
  if isXml then MX.readTree bytes case _ of
    Nothing -> xmlFailed Txt.musicXml.broken
    Just tree -> case MX.toScore tree { maxParts: Mml.maxTracks } of
      Left err -> xmlFailed err
      Right { score, title, warnings } -> do
        -- 曲名は MML のコメント行に入れるので、改行を含めない
        let song = Re.replace (Re.unsafeRegex "\\s+" Re.global) " " (fromMaybe fileTitle title)
        setSongText env (SM.exportMML score (Txt.app.musicXmlConvertedTitle { title: song }))
        unless (A.null warnings) $ showErrors (map (\message -> Txt.app.musicXmlWarning { message }) warnings)
        edited
  -- MIDI: 楽譜に直してから MML にする。読めたが省いたもの (warnings) があれば、曲を開いたうえで知らせる
  else if isMidi then case Midi.toScore bytes { maxParts: Mml.maxTracks, keepLeadingRest: false } of
    Left err -> showErrors [ Txt.app.midiReadFailed { error: err } ]
    Right { score, warnings } -> do
      let title = fileTitle
      setSongText env (SM.exportMML score (Txt.app.midiConvertedTitle { title }))
      unless (A.null warnings) $ showErrors (map (\message -> Txt.app.midiWarning { message }) warnings)
      edited
  -- どちらでもなければ、MML のテキストとみなしてそのまま入れる
  else do
    setSongText env (D.decodeUtf8 bytes)
    edited
  where
  -- 拡張子を除いたファイル名。中に曲名が書かれていないファイルの曲名にする
  fileTitle = Re.replace (Re.unsafeRegex "\\.[^.]+$" Re.noFlags) "" name
  xmlFailed error = showErrors [ Txt.app.musicXmlReadFailed { error } ]
  -- MML は「<」(オクターブの上げ下げ) で始まることがあるので、1 文字だけでは MusicXML と判定しない
  isXml = Re.test (Re.unsafeRegex "\\.(musicxml|xml|mxl)$" Re.ignoreCase) name || MX.looksLikeXml bytes
  sig = fromCharCodes (A.take 4 bytes)
  isMidi = Re.test (Re.unsafeRegex "\\.(mid|midi|rmi|smf)$" Re.ignoreCase) name || sig == "MThd" || sig == "RIFF"
  edited = do
    Ref.write editingValue env.lastSel
    markEdited env

-- | 音源の切り替え (FM 音源 / SoundFont) と、SoundFont ファイルを開く・保存を消す操作。
-- | 開いたファイルはブラウザに保存して、次に開いたときに読み戻す (そのとき使っていた音源も戻す)
setupSoundSource :: Effect Unit
setupSoundSource = do
  select <- D.qs "#soundSource"
  input <- D.qs "#fileSf2"
  sfOption <- D.qs "#sfOption"
  removeButton <- D.qs "#btnSfRemove"
  -- 読み込んである SoundFont と、選択欄に出す名前
  loaded <- Ref.new Nothing
  -- 開こうとした回数。開いている途中で別のファイルを開いたら、前の結果は捨てる
  opens <- Ref.new 0
  let
    use font = do
      -- 再生中なら、鳴っている音を止めてから切り替える (再生は続き、次の音から新しい音源になる)
      Au.setSoundFont font
      D.setValue select (maybe "fm" (const "sf") font)
    -- 使っている音源を覚えておき、次に開いたときに戻す
    remember source = void $ D.lsSet storageKeys.soundSource source
    option label = D.setOptionText select "sf" label
    -- ファイルを開く。読めたら一覧に出して k。読めなければ理由を出して、表示を元に戻す。
    -- sampleFailed は、開いた後に波形を読めなかったとき (元のファイルが消されたなど) の知らせ
    register name file k = do
      ticket <- Ref.modify (_ + 1) opens
      SF.parse file (showErrors [ Txt.soundFont.sampleFailed ]) \result -> do
        current <- Ref.read opens
        when (current == ticket) $ registered name k result
    -- 開いた結果の後始末 (register の続き)。理由の名前を、画面に出す文にする
    registered name k = case _ of
      Left reason -> failed case reason of
        "notSf2" -> Txt.soundFont.notSf2
        "compressed" -> Txt.soundFont.compressed
        "unreadable" -> Txt.soundFont.unreadable
        _ -> Txt.soundFont.broken
      Right font -> do
        let label = Txt.soundFont.option { name }
        Ref.write (Just { font, label }) loaded
        option label
        D.setDisabled sfOption false
        k font
    failed message = do
      option =<< (Ref.read loaded <#> maybe "SoundFont" _.label)
      showErrors [ Txt.soundFont.failed { error: message } ]
  -- 音源の切り替え
  D.on select "change" \_ -> do
    v <- D.getValue select
    remember v
    use =<< if v == "sf" then map _.font <$> Ref.read loaded else pure Nothing
  -- ファイルを開く: 読めたらすぐに切り替え、ブラウザにも保存する (保存できなくても、開いている間は使える)
  D.onPickFile input \file -> do
    option Txt.soundFont.loading
    let blob = D.fileBlob file
    register (D.fileName file) blob \font -> do
      showErrors []
      use (Just font)
      remember "sf"
      SF.storeSaved (D.fileName file) blob (D.setHidden removeButton false)
        (\message -> showErrors [ Txt.soundFont.saveFailed { error: message } ])
  -- 保存を消す: 確認してから消し、FM 音源に戻す
  D.on removeButton "click" \_ -> do
    ok <- D.confirm Txt.soundFont.removeConfirm
    when ok do
      SF.removeSaved
        ( do
            Ref.write Nothing loaded
            use Nothing
            remember "fm"
            option "SoundFont"
            D.setDisabled sfOption true
            D.setHidden removeButton true
        )
        (\message -> showErrors [ Txt.soundFont.removeFailed { error: message } ])
  -- 前に保存した SoundFont を読み戻す (その前に別のファイルを開き始めていたら、そちらを優先する)
  SF.loadSaved \name file -> do
    D.setHidden removeButton false
    count <- Ref.read opens
    when (count == 0) do
      register name file \font -> do
        source <- toMaybe <$> D.lsGet storageKeys.soundSource
        when (source == Just "sf") $ use (Just font)

-- | 再生・停止・WAV 書き出し・音量のボタン、MML 欄のキー操作 (Ctrl+Enter 再生、Esc 停止、Tab 入力)、
-- | 全消音 (停止して、押している鍵の記録も消す)、同時発音数の上限
setupPlayback :: Env -> D.Element -> Effect Unit
setupPlayback env mml = do
  D.on' "#btnPlay" "click" (play env 0.0)
  D.on' "#btnStop" "click" (stop env)
  D.on' "#btnWav" "click" (exportWav env)
  -- MML 欄のキー操作
  D.on mml "keydown" \e -> do
    let key = D.evKey e
    when (key == "Enter" && D.evCtrl e) do
      D.preventDefault e
      play env 0.0
    when (key == "Escape") do
      D.preventDefault e
      stop env
    -- タブ文字を入力できるように
    when (key == "Tab") do
      D.preventDefault e
      D.insertTab mml
  D.on' "#masterVol" "input" (Au.setMasterGain =<< masterGain)
  setupSoundSource
  D.on' "#audioState" "click" (ensureAudio env (pure unit))
  D.on' "#btnPanic" "click" do
    stop env
    Ref.write Map.empty env.held
    Ref.write Map.empty env.pcHeld
    Au.postPanic
  -- 同時発音数の上限。値は演奏のたびにスライダーから読む (Player の schedule) ので、ここでは表示と記憶だけを行う。
  -- 右端はメロディのボイスの総数で、それより多くは鳴らないので「制限なし」と出す
  poly <- D.qs "#polyLimit"
  polyText <- D.qs "#polyLimitV"
  D.rememberedSlider poly storageKeys.polyLimit \v ->
    D.setText polyText (if v == show melodicVoices then Txt.player.polyUnlimited else v)

-- ------------------------------------------------------------------ 楽譜エディタ向けの窓口

-- | 楽譜エディタに渡す操作 (Util.AppApi)。楽譜エディタはこれを通して、本体の MML の読み書き・再生・
-- | 試聴・音色名を使う
appApi :: Env -> D.Element -> AppApi
appApi env mml =
  { getMML: D.getValue mml
  , setMML: \text -> do
      cur <- D.getValue mml
      -- 中身が変わるときだけ書き換える (同じなら再生も止めない)
      when (cur /= text) do
        pl <- Ref.read env.playing
        when pl $ stop env
        D.setValue mml text
        markEdited env
  , play: play env
  , stop: stop env
  , isPlaying: Ref.read env.playing
  , songTime: songTime env
  -- 音色が無ければ @0 で鳴らす
  , previewNote: \patch note ms pan -> when (note >= 0 && note <= maxNote) do
      p <- getPatch env patch
      preview env ms (if isJust p then patch else 0) note pan
  -- ドラム d は、そのドラム音色の音程と定位で鳴らす
  , previewDrum: \d ms -> do
      let id = drumFirst + d
      p <- fromMaybe (preset id) <$> getPatch env id
      preview env ms id p.note p.pan
  , patchName: \i -> maybe "?" _.name <$> getPatch env i
  , onSongLoaded: \f -> Ref.modify_ (_ `A.snoc` f) env.songLoaded
  , onFrame: \f -> Ref.write f env.onFrame
  }

-- | 試聴: ms ミリ秒だけ鳴らす。鍵盤と同じボイスを使う。
-- | 呼ぶたびに別の番号 (KPreview) にするので、続けて呼んでも、前の音の消音は後の音に影響しない
preview :: Env -> Int -> Int -> Int -> Int -> Effect Unit
preview env ms patch note pan = do
  k <- Ref.modify (_ + 1) env.previewSeq
  voiceOn env (KPreview k) patch note pan
  void $ D.setTimeout ms (voiceOff env (KPreview k))
