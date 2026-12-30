-- | SoundFont (.sf2) と SFZ の管理: 開く、複数を重ねる、並べ替える、外す、ブラウザに保存して次回も使う。
-- |   同じ音色が複数にあるときは、一覧の上にあるものを使う (新しく開いたものが上)。
-- |
-- | このモジュールの中身
-- |   前半: 状態と、音源の切り替え (重ね直しと表示の更新)
-- |   中ほど: ファイルを開く (SF2 と SFZ)
-- |   後半: 一覧の行 (割り当て・順番・削除) と、保存したものの読み戻し
-- | 読み解きと発音は SoundFont.purs、保存の実体は SoundFont.js にある
module App.Soundfonts (setupSoundSource) where

import Prelude

import App.Env (showErrors)
import Audio as Au
import Data.Array as A
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.FoldableWithIndex (forWithIndex_)
import Data.Traversable (for)
import Data.Tuple (Tuple(..))
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Nullable (toMaybe)
import Data.String as S
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Ref as Ref
import Presets (presetBank)
import SoundFont as SF
import UiText as Txt
import Util (storageKeys)
import Web.Dom as D

-- | 開いてある 1 件 (保存の内容と、読み解いたもの)
type Loaded = { entry :: SF.Entry, font :: SF.Font }

-- | ドラムの音色として割り当てる番号
drumProgram :: Int
drumProgram = 128

-- | SFZ のファイル名から、割り当てる音色を推し量る (打楽器の名前ならドラム、楽器名が含まれればその番号、なければピアノ)
guessProgram :: String -> Int
guessProgram path =
  if has [ "drum", "kit", "perc" ] then drumProgram
  else fromMaybe 0 (A.findIndex (\p -> S.contains (Pattern (S.toLower p.name)) lower) (A.take drumProgram presetBank))
  where
  lower = S.toLower path
  has = A.any (\w -> S.contains (Pattern w) lower)

-- | 画面の要素と状態。loaded は開いてあるもの (優先順)、merged はそれを重ねたもの (選択欄で SoundFont を選んだときに使う)
type Ui =
  { select :: D.Element -- 音源の選択欄 (FM / SoundFont)
  , sfOption :: D.Element -- その中の SoundFont の項目
  , list :: D.Element -- 一覧の行を入れる場所
  , panel :: D.Element -- 一覧の折り畳み (何も開いていなければ隠す)
  , loaded :: Ref.Ref (Array Loaded)
  , merged :: Ref.Ref (Maybe SF.Font)
  }

-- | 音源の欄に操作を付け、前に保存した SoundFont / SFZ を開き直す
setupSoundSource :: Effect Unit
setupSoundSource = do
  select <- D.qs "#soundSource"
  sfOption <- D.qs "#sfOption"
  list <- D.qs "#sfList"
  panel <- D.qs "#sfPanel"
  loaded <- Ref.new ([] :: Array Loaded)
  merged <- Ref.new (Nothing :: Maybe SF.Font)
  let ui = { select, sfOption, list, panel, loaded, merged }
  -- 音源の切り替え
  D.on select "change" \_ -> do
    v <- D.getValue select
    remember v
    useFont ui =<< if v == "sf" then Ref.read merged else pure Nothing
  for_ [ "#fileSf2", "#fileSfzDir" ] \id -> D.qs id >>= \input -> SF.onPickFiles input (openFiles ui)
  restore ui

-- ---------------------------------------------------------------- 音源の切り替え

-- | 使っている音源 ("fm" か "sf") を覚えておき、次に開いたときに戻す
remember :: String -> Effect Unit
remember source = void $ D.lsSet storageKeys.soundSource source

-- | 音源を切り替える (Nothing は FM 音源)。再生中なら、次の音から新しい音源になる
useFont :: Ui -> Maybe SF.Font -> Effect Unit
useFont ui font = do
  Au.setSoundFont font
  D.setValue ui.select (maybe "fm" (const "sf") font)

-- | 一覧が変わったら、重ね直して、表示と音源に反映する。on なら SoundFont に切り替える
-- | (そうでなければ、選択欄が SoundFont のときだけ新しい重ね方を使う)
refresh :: Ui -> Boolean -> Effect Unit
refresh ui on = do
  items <- Ref.read ui.loaded
  font <- if A.null items then pure Nothing else Just <$> SF.merge (map _.font items) sampleFailed
  Ref.write font ui.merged
  D.setOptionText ui.select "sf" case items of
    [] -> "SoundFont"
    [ one ] -> Txt.soundFont.option { name: one.entry.name }
    _ -> Txt.soundFont.count { count: show (A.length items) }
  D.setDisabled ui.sfOption (A.null items)
  D.setHidden ui.panel (A.null items)
  v <- D.getValue ui.select
  useFont ui (if on || v == "sf" then font else Nothing)
  render ui items

-- | 開いた後で波形を読めなかったとき (元のファイルが消されたなど) の知らせ
sampleFailed :: Effect Unit
sampleFailed = showErrors [ Txt.soundFont.sampleFailed ]

-- | 開けなかった理由 (SoundFont.js の返す名前) の説明
failureText :: String -> String
failureText reason = Txt.soundFont.failed { error: message }
  where
  message = case reason of
    "notSf2" -> Txt.soundFont.notSf2
    "compressed" -> Txt.soundFont.compressed
    "unreadable" -> Txt.soundFont.unreadable
    "noSamples" -> Txt.soundFont.noSamples
    _ -> Txt.soundFont.broken

-- | 開けなかった理由を画面に出す
failed :: String -> Effect Unit
failed reason = showErrors [ failureText reason ]

-- ---------------------------------------------------------------- ファイルを開く

-- | ファイル名が、この拡張子 (小文字で ".sf2" など) で終わるか
hasExtension :: String -> String -> Boolean
hasExtension ext path = S.toLower (S.drop (S.length path - S.length ext) path) == ext

-- | まとめて開くときの 1 件: 名前と、読み解くもの (.sf2 のファイルか、.sfz と使える全部のファイル)
data Job = Sf2 SF.File | Sfz SF.File (Array SF.File)

-- | 一覧に出す名前
jobName :: Job -> String
jobName = case _ of
  Sf2 file -> file.path
  Sfz main _ -> main.path

-- | 読み解けた 1 件 (保存する前)
type Opened = { name :: String, program :: Int, files :: Array SF.File, font :: SF.Font }

-- | 選んだファイルをまとめて開く。.sf2 はそれぞれを、.sfz は (ほかの .sfz に #include されていないもの) それぞれを 1 件にする。
-- | 名前の順に 1 つずつ読み (同時に読むとメモリが足りなくなる)、終わってから、まとめて一覧の上に足す (名前が先のものほど優先)。
-- | 開けなかったものや足りない波形は、最後にまとめて知らせる
openFiles :: Ui -> Array SF.File -> Effect Unit
openFiles ui files = do
  showErrors []
  SF.mainSfz files \mains -> do
    let
      jobs = A.sortWith (S.toLower <<< jobName)
        (map Sf2 (A.filter (hasExtension ".sf2" <<< _.path) files) <> map (\main -> Sfz main files) mains)
      step i opened messages = case A.index jobs i of
        Nothing -> do
          addAll ui opened
          unless (A.null messages) $ showErrors messages
        Just job -> do
          D.setOptionText ui.select "sf" (Txt.soundFont.loadingOf { done: show (i + 1), total: show (A.length jobs) })
          readJob job \result -> case result of
            Left message -> step (i + 1) opened (A.snoc messages message)
            Right r -> step (i + 1) (A.snoc opened r.item) (messages <> r.warnings)
    if A.null jobs then showErrors [ Txt.soundFont.noFile ] else step 0 [] []

-- | 1 件を読み解く。だめなら、ファイル名を添えた理由
readJob :: Job -> (Either String { item :: Opened, warnings :: Array String } -> Effect Unit) -> Effect Unit
readJob job k = case job of
  Sf2 file -> SF.parse file.data sampleFailed case _ of
    Left error -> k (Left (named (failureText error)))
    Right font -> k (Right { item: { name: file.path, program: 0, files: [ file ], font }, warnings: [] })
  Sfz main files -> do
    let program = guessProgram main.path
    readSfzAs files main program case _ of
      Left error -> k (Left (named (failureText error)))
      Right r -> k (Right
        { item: { name: main.path, program, files: r.used, font: r.font }
        , warnings: if r.missing > 0 then [ named (Txt.soundFont.missing { count: show r.missing }) ] else []
        })
  where
  named message = jobName job <> ": " <> message

-- | files の中の main を、program の音色として読み解く
readSfzAs :: Array SF.File -> SF.File -> Int -> (Either String { font :: SF.Font, missing :: Int, used :: Array SF.File } -> Effect Unit) -> Effect Unit
readSfzAs files main = SF.parseSfz (A.cons main (A.filter (\f -> f.path /= main.path) files))

-- | 開いたものを一覧の先頭 (いちばん優先) にまとめて足して、すぐに使い、保存する。何もなければ表示を戻すだけ
addAll :: Ui -> Array Opened -> Effect Unit
addAll ui opened
  | A.null opened = refresh ui false
  | otherwise = do
      top <- Ref.read ui.loaded <#> \items -> maybe 0 (_.entry.order) (A.head items)
      added <- for (A.mapWithIndex Tuple opened) \(Tuple i item) -> do
        id <- SF.newEntryId
        let entry = { id, name: item.name, program: item.program, order: top - A.length opened + i, files: item.files }
        pure { entry, font: item.font }
      Ref.modify_ (added <> _) ui.loaded
      remember "sf"
      refresh ui true
      for_ added (save <<< _.entry)

-- | ブラウザに保存する。保存できなくても、開いている間は使える
save :: SF.Entry -> Effect Unit
save entry = SF.saveEntry entry (pure unit) (\error -> showErrors [ Txt.soundFont.saveFailed { error } ])

-- ---------------------------------------------------------------- 一覧

-- | SFZ の 1 件か (使う音色を選べるのは SFZ だけ)
isSfz :: SF.Entry -> Boolean
isSfz entry = maybe false (hasExtension ".sfz" <<< _.path) (A.head entry.files)

-- | 一覧を作り直す。1 件が 1 行: 名前、(SFZ は) 割り当てる音色、順番を上げる、外す
render :: Ui -> Array Loaded -> Effect Unit
render ui items = do
  D.setHTML ui.list ""
  forWithIndex_ items \i item -> do
    row <- D.element "div" "sfrow"
    D.appendChild row =<< D.textElement "span" "sfname" item.entry.name
    when (isSfz item.entry) $ D.appendChild row =<< programSelect ui item
    up <- button "↑" Txt.soundFont.upTip (moveUp ui i)
    D.setDisabled up (i == 0)
    D.appendChild row up
    D.appendChild row =<< button "×" Txt.soundFont.removeTip (remove ui item.entry)
    D.appendChild ui.list row

-- | 一覧の行の小さなボタン (tip は説明。記号だけのボタンなので、読み上げの名前にもする)
button :: String -> String -> Effect Unit -> Effect D.Element
button label tip action = do
  b <- D.textElement "button" "mini" label
  D.setTitle b tip
  D.setAttr b "aria-label" tip
  D.on b "click" \_ -> action
  pure b

-- | SFZ を割り当てる音色の選択欄。変えると、その音色で読み解き直す
programSelect :: Ui -> Loaded -> Effect D.Element
programSelect ui item = do
  sel <- D.element "select" "mini"
  D.setTitle sel Txt.soundFont.programTip
  forWithIndex_ (A.take drumProgram presetBank) \n p -> D.addOption sel ("@" <> show n <> " " <> p.name) (show n)
  D.addOption sel Txt.soundFont.drums (show drumProgram)
  D.setValue sel (show item.entry.program)
  D.on sel "change" \_ -> do
    program <- fromMaybe 0 <<< Int.fromString <$> D.getValue sel
    for_ (A.head item.entry.files) \main -> readSfzAs item.entry.files main program case _ of
      Left error -> failed error
      Right r -> do
        let entry = item.entry { program = program }
        Ref.modify_ (map \x -> if x.entry.id == entry.id then { entry, font: r.font } else x) ui.loaded
        save entry
        refresh ui false
  pure sel

-- | i 番目を 1 つ上と入れ替え、優先順を振り直して保存する
moveUp :: Ui -> Int -> Effect Unit
moveUp ui i = do
  next <- Ref.read ui.loaded <#> \xs -> fromMaybe xs do
    a <- A.index xs (i - 1)
    b <- A.index xs i
    A.updateAt (i - 1) b xs >>= A.updateAt i a
  let ordered = A.mapWithIndex (\k x -> x { entry = x.entry { order = k } }) next
  Ref.write ordered ui.loaded
  for_ ordered (save <<< _.entry)
  refresh ui false

-- | 確認してから、一覧と保存の両方から外す。最後の 1 つを外したら FM 音源に戻す
remove :: Ui -> SF.Entry -> Effect Unit
remove ui entry = do
  ok <- D.confirm (Txt.soundFont.removeConfirm { name: entry.name })
  when ok $ SF.removeEntry entry.id
    ( do
        Ref.modify_ (A.filter (\x -> x.entry.id /= entry.id)) ui.loaded
        left <- Ref.read ui.loaded
        when (A.null left) do
          remember "fm"
          D.setValue ui.select "fm"
        refresh ui false
    )
    (\error -> showErrors [ Txt.soundFont.removeFailed { error } ])

-- ---------------------------------------------------------------- 読み戻し

-- | 前に保存したものを順に開き直す (1 つずつ。開けないものは飛ばす)。すべて開いたら、前に使っていた音源に戻す
restore :: Ui -> Effect Unit
restore ui = SF.loadEntries \entries ->
  let
    done items = unless (A.null items) do
      -- 読み戻している間に開いたものがあれば、合わせて優先順に並べる
      Ref.modify_ (\now -> A.sortWith (_.entry.order) (now <> items)) ui.loaded
      source <- toMaybe <$> D.lsGet storageKeys.soundSource
      refresh ui (source == Just "sf")
    step i items = case A.index entries i of
      Nothing -> done items
      Just entry -> case A.head entry.files of
        Nothing -> step (i + 1) items
        Just first
          | hasExtension ".sfz" first.path -> SF.parseSfz entry.files entry.program case _ of
              Left _ -> step (i + 1) items
              Right r -> step (i + 1) (A.snoc items { entry, font: r.font })
          | otherwise -> SF.parse first.data sampleFailed case _ of
              Left error -> failed error *> step (i + 1) items
              Right font -> step (i + 1) (A.snoc items { entry, font })
  in step 0 []
