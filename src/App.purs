-- | アプリ本体の組み立て: 曲の一覧・読み込み・自動保存・ファイル・再生の結び付けと、楽譜エディタ向けの窓口。
-- | 音色エディタの操作は App.PatchEditor、鍵盤まわりは App.Keyboard、再生の中身は App.Player にある
module App (init) where

import Prelude

import App.Bank (preset)
import App.Env (Env, HeldKey(..), editingValue, getPatch, newEnv, showErrors)
import App.Library (Catalog, itemText, setupLibrary, setupSongList)
import App.Library as Lib
import App.Keyboard (setupKeyboard, updateKeyboardUI, voiceOff, voiceOn)
import App.PatchEditor (initPatchPicker, setupPatchEditor, drawPatchVisuals)
import App.Player (ensureAudio, exportWav, fmtTime, masterGain, play, renderSong, safeName, songTime, stop, updateAudioBadge, updatePlayerUI, masterBoost)
import App.Visuals (drawScope, newScope, spectrum)
import App.SongPicker as SP
import App.Soundfonts (setupSoundSource)
import Data.Number as Number
import Data.Traversable (traverse)
import Audio as Au
import Data.Array as A
import Data.Either (Either(..))
import Data.Foldable (for_, lookup)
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
import Effect.Exception (try)
import Effect.Ref as Ref
import Midi as Midi
import MusicXml as MX
import Icons as Icons
import Mml as Mml
import Presets (Patch, drumFirst, extFirst, maxNote, presetBank)
import Score.Model as SM
import Score.Print as Print
import Songs (sampleSongs)
import UiText as Txt
import Synth.Types (melodicVoices)
import Util (AppApi, fromCharCodes, jsonStringify, readSavedSong, storageKeys)
import Web.Dom as D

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
  -- ブラウザ (Firefox) は再読み込みで前の入力を戻すことがある。曲は restoreSong で戻すので、
  -- 欄の内容が解析される (区切りの一覧) 前に空にする
  D.setValue mml ""
  -- 音色の選択欄 (楽譜エディタと音色エディタ) を、押すとダイアログが開くようにする
  initPatchPicker "#scPatch"
  initPatchPicker "#patchSelect"
  -- 曲: 一覧・曲選択画面・曲リスト → 保存した曲の復元 → 選び直し・ファイル・再生
  pk <- SP.newPicker songSel
  cat <- setupSongList env songSel pk
  setupLibrary env cat songSel pk (saveSongSoon env)
  setupPlaylist env pk
  setupListExport env cat pk
  restoreSong env cat songSel
  setupSongSelect env cat songSel mml
  setupSongFiles env pk songSel mml
  setupPlayback env mml
  -- 音色エディタと鍵盤
  setupPatchEditor env
  setupKeyboard env
  setupPanelFolding env
  setupEqualizer
  setupCredits
  -- 画面の更新ループ
  updateAudioBadge
  startFrames env
  pure (appApi env mml)

-- | 音色編集・鍵盤・波形などの欄と、MML の欄の折り畳み (初めは閉じていて、開閉は覚える)
setupPanelFolding :: Env -> Effect Unit
setupPanelFolding env = do
  -- 閉じている間は図の大きさが 0 なので、開いたときに描き直す
  fold "#editorToggle" ".panel.editor" storageKeys.editorShown \open -> when open (drawPatchVisuals env)
  fold "#keyboardToggle" ".panel.keyboard-panel" storageKeys.keyboardShown \_ -> pure unit
  draw <- flip spectrum Au.analyserNode =<< D.qs "#spectrum"
  fold "#soundToggle" ".panel.sound-panel" storageKeys.soundShown draw
  mmlToggle <- D.qs "#mmlToggle"
  body <- D.qs ".player-body"
  D.foldable mmlToggle storageKeys.mmlShown false \open -> D.setClass body "mml-folded" (not open)
  where
  fold button panel key changed = do
    toggle <- D.qs button
    section <- D.qs panel
    D.foldable toggle key false \open -> do
      D.setClass section "folded" (not open)
      changed open

-- | イコライザーの欄: つまみを動かすと音に反映し、値を覚える
setupEqualizer :: Effect Unit
setupEqualizer = do
  sliders <- D.qsa "#eqBands input"
  texts <- D.qsa "#eqBands .eqv"
  saved <- maybe [] (S.split (S.Pattern ",")) <<< toMaybe <$> D.lsGet storageKeys.eq
  let
    apply band slider = do
      value <- D.getValue slider
      for_ (Number.fromString value) (Au.setEqGain band)
      for_ (A.index texts band) \t -> D.setText t value
    save = traverse D.getValue sliders >>= \vs -> void $ D.lsSet storageKeys.eq (S.joinWith "," vs)
  forWithIndex_ sliders \band slider -> do
    for_ (A.index saved band) (D.setValue slider)
    apply band slider
    D.on slider "input" \_ -> apply band slider *> save
  reset <- D.qs "#eqReset"
  D.on reset "click" \_ -> do
    forWithIndex_ sliders \band slider -> D.setValue slider "0" *> apply band slider
    save

-- | 「曲の出典」のダイアログ (中身は index.html に書いてある)
setupCredits :: Effect Unit
setupCredits = do
  dlg <- D.qs "#creditsDlg"
  D.on' "#btnCredits" "click" (D.setHidden dlg false)
  D.dismissible dlg "#creditsClose"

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
    -- 保存した本文の解析で例外 (深すぎる再帰など) が出ても、起動は続ける
    try (setSongText env saved.text) >>= case _ of
      Right _ -> pure unit
      Left _ -> setAsideSong env cat songSel saved.text
  else do
    D.setValue songSel "0"
    loadSong env cat 0

-- | 自動保存した曲を読み込めなかったとき。本文の写しを別のキーに残して、MML 欄を空にする。
-- | ほかの曲を読み込むと自動保存が上書きするので、写しを残せなかったときは何も読み込まない
setAsideSong :: Env -> Catalog -> D.Element -> String -> Effect Unit
setAsideSong env cat songSel text = do
  kept <- D.lsSet storageKeys.unreadableSong text
  mml <- D.qs "#mml"
  D.setValue mml ""
  let value = if kept then "0" else editingValue
  D.setValue songSel value
  Ref.write value env.lastSel
  when kept (loadSong env cat 0)
  D.alert (if kept then Txt.app.savedSongSetAside else Txt.app.savedSongNotCopied)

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
    score = (SM.importMML text).score
    -- 楽譜に表示できないほど音符の多い曲は、清書もしない
    withSheet use
      | SM.tooDense score { parts = map SM.sortNotes score.parts } = onError Txt.score.tooDense
      | otherwise = sheetNames song (\n -> use { title: n.title, composer: n.composer, score, patchName }) onError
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
        add blob = next (A.snoc files { name: number (i + 1) <> " " <> Print.entryName (SP.fileSafe e.name) <> "." <> format, blob }) failed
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
  volume <- D.qs "#masterVol"
  volumeText <- D.qs "#masterVolV"
  let
    applyVolume = do
      v <- D.getValue volume
      D.setText volumeText (v <> "%")
      Au.setMasterGain =<< masterGain
      Au.setOutputBoost =<< masterBoost
  D.rememberedSlider volume storageKeys.volume \_ -> applyVolume
  applyVolume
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
  , onMidiNote: \f -> Ref.write f env.midiInput
  }

-- | 試聴: ms ミリ秒だけ鳴らす。鍵盤と同じボイスを使う。
-- | 呼ぶたびに別の番号 (KPreview) にするので、続けて呼んでも、前の音の消音は後の音に影響しない
preview :: Env -> Int -> Int -> Int -> Int -> Effect Unit
preview env ms patch note pan = do
  k <- Ref.modify (_ + 1) env.previewSeq
  voiceOn env (KPreview k) patch note pan
  void $ D.setTimeout ms (voiceOff env (KPreview k))
