-- | SoundFont (.sf2) と SFZ の管理: 開く、複数を重ねる、並べ替える、外す、覚えておいて次回も使う。
-- |   同じ音色が複数にあるときは、一覧の上にあるものを使う (新しく開いたものが上)。
-- |
-- | このモジュールの中身
-- |   前半: 状態と、音源の切り替え (重ね直しと表示の更新)
-- |   中ほど: ファイルを開く (SF2 と SFZ)
-- |   後半: 一覧の行 (割り当て・順番・削除) と、前に開いたものの読み戻し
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
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (toMaybe)
import Data.String as S
import Data.String.Pattern (Pattern(..))
import Effect (Effect)
import Effect.Ref as Ref
import Presets (instruments, presetBank)
import SoundFont as SF
import UiText as Txt
import Util (storageKeys)
import Web.Dom as D

-- | 開いてある 1 件 (保存の内容と、読み解いたもの)。kept は、次に来たときのために保存するもの
-- | (写しを保存しないものは false。道筋だけを覚えて、次回は同じファイルを選び直してもらう)
type Loaded = { entry :: SF.Entry, font :: SF.Font, kept :: Boolean }

-- | 端末のファイルを直接読むもの (写しではないもの) か
isDirect :: SF.Entry -> Boolean
isDirect entry = A.any (isJust <<< toMaybe <<< _.handle) entry.files

-- | ブラウザの中に写しがあるものか
isCopy :: Loaded -> Boolean
isCopy x = x.kept && not (isDirect x.entry)

-- | ブラウザに保存する写しの上限 (全部の写しを合わせたファイルの数とバイト数)。写すには中身を全部読むので、
-- | これより多いと、直接読めないブラウザ (Firefox など) が長く固まる
maxCopyFiles :: Int
maxCopyFiles = 500
maxCopyBytes :: Number
maxCopyBytes = 128.0 * 1024.0 * 1024.0

-- | 1 件の写しの大きさ
copySize :: SF.Entry -> { files :: Int, bytes :: Number }
copySize entry = { files: A.length entry.files, bytes: A.foldl (\n f -> n + SF.blobSize f.data) 0.0 entry.files }

-- | items を優先順に見て、写しの上限に収まるものを kept にする (取っ手で覚えるものは写さないので、数に入れない)。
-- | used は、すでに保存してある写し
withinLimit :: Array Loaded -> Array Loaded -> Array Loaded
withinLimit used items = (A.foldl add { total: A.foldl plus { files: 0, bytes: 0.0 } (map (copySize <<< _.entry) used), out: [] } items).out
  where
  plus a b = { files: a.files + b.files, bytes: a.bytes + b.bytes }
  add acc x
    | isDirect x.entry = acc { out = A.snoc acc.out x { kept = true } }
    | otherwise =
        let next = plus acc.total (copySize x.entry)
        in if next.files <= maxCopyFiles && next.bytes <= maxCopyBytes then { total: next, out: A.snoc acc.out x { kept = true } }
           else acc { out = A.snoc acc.out x { kept = false } }

-- | ドラムの音色として割り当てる番号
drumProgram :: Int
drumProgram = 128

-- | SFZ・EXS のファイル名から、割り当てる音色を推し量る (対応表は src/Instruments.json)。
-- | ファイル名で分からなければ近い方のフォルダ名から順に見て、どれでも分からなければピアノ
guessProgram :: String -> Int
guessProgram path = fromMaybe 0 (A.findMap match (A.reverse (S.split (Pattern "/") path)))
  where
  match part =
    let words = SF.nameWords part
    in map _.number (A.find (\p -> SF.matches p.pattern words) (instruments.soundFontByName <> instruments.programsByName))

-- | 画面の要素と状態。loaded は開いてあるもの (優先順)、merged はそれを重ねたもの (選択欄で SoundFont を選んだときに使う)
type Ui =
  { select :: D.Element -- 音源の選択欄 (FM / SoundFont)
  , sfOption :: D.Element -- その中の SoundFont の項目
  , list :: D.Element -- 一覧の行を入れる場所
  , panel :: D.Element -- 一覧の折り畳み (何も開いていなければ隠す)
  , current :: D.Element -- 一覧の見出しに出す、使っているファイルの名前 (選択欄の中の文字は折り返せないので、ここに出す)
  , reload :: D.Element -- 「前の SoundFont を読み込む」のボタン (読み込めていないものがあるときだけ出す)
  , keep :: D.Element -- 「写しを保存」の入切 (端末のファイルを直接読めるブラウザでは要らないので出さない)
  , note :: D.Element -- 一覧の中の、前に保存した写しが残っていることの知らせ
  , all :: D.Element -- 「すべて選ぶ / 選択を解除」のボタン
  , removeSel :: D.Element -- 選んだものをまとめて外すボタン
  , picked :: Ref.Ref (Array String) -- まとめて外すために選んだものの id
  , loaded :: Ref.Ref (Array Loaded)
  , waiting :: Ref.Ref (Array SF.Stored) -- 前に開いたもののうち、まだ読み込めていないもの (読む許可がない・元のファイルがない)
  , merged :: Ref.Ref (Maybe SF.Font)
  , reselecting :: Ref.Ref Boolean -- 再読み込みのための選び直し中 (覚えているものだけを開く)
  }

-- | 音源の欄に操作を付け、前に保存した SoundFont / SFZ を開き直す
setupSoundSource :: Effect Unit
setupSoundSource = do
  select <- D.qs "#soundSource"
  sfOption <- D.qs "#sfOption"
  list <- D.qs "#sfList"
  panel <- D.qs "#sfPanel"
  current <- D.qs "#sfCurrent"
  reload <- D.qs "#sfReload"
  keep <- D.qs "#sfKeep"
  note <- D.qs "#sfNote"
  all <- D.qs "#sfAll"
  removeSel <- D.qs "#sfRemoveSel"
  picked <- Ref.new ([] :: Array String)
  loaded <- Ref.new ([] :: Array Loaded)
  waiting <- Ref.new ([] :: Array SF.Stored)
  merged <- Ref.new (Nothing :: Maybe SF.Font)
  reselecting <- Ref.new false
  let ui = { select, sfOption, list, panel, current, reload, keep, note, all, removeSel, picked, loaded, waiting, merged, reselecting }
  D.on all "click" \_ -> pickAll ui
  D.on removeSel "click" \_ -> removePicked ui
  -- 音源の切り替え
  D.on select "change" \_ -> do
    v <- D.getValue select
    remember v
    useFont ui =<< if v == "sf" then Ref.read merged else pure Nothing
  for_ [ "#fileSf2", "#fileSfzDir" ] \id -> D.qs id >>= \input -> do
    -- 自分で開くボタンを押したときは、選んだものをすべて開く
    D.on input "click" \_ -> Ref.write false ui.reselecting
    SF.onPickFiles input (D.setOptionText select "sf" Txt.soundFont.listing) (openFiles ui)
  D.on reload "click" \_ -> reopen ui
  direct <- SF.readsDirectly
  keepLabel <- D.qs "#sfKeepLabel"
  D.setHidden keepLabel direct
  D.rememberedCheck keep storageKeys.keepCopy true (keepChanged ui)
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
    [ _ ] -> "SoundFont"
    _ -> Txt.soundFont.count { count: show (A.length items) }
  D.setText ui.current case A.uncons items of
    Nothing -> ""
    Just { head, tail: [] } -> head.entry.name
    Just { head, tail } -> Txt.soundFont.topOf { name: head.entry.name, count: show (A.length tail) }
  D.setDisabled ui.sfOption (A.null items)
  waiting <- Ref.read ui.waiting
  D.setHidden ui.panel (A.null items && A.null waiting)
  D.setHidden ui.reload (A.null waiting)
  D.setText ui.reload (Txt.soundFont.reload { count: show (A.length waiting) })
  v <- D.getValue ui.select
  useFont ui (if on || v == "sf" then font else Nothing)
  render ui items waiting
  showNote ui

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
    "permission" -> Txt.soundFont.permission
    "missing" -> Txt.soundFont.fileMissing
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
  only <- Ref.read ui.reselecting
  Ref.write false ui.reselecting
  waiting <- Ref.read ui.waiting
  SF.mainSfz files \mains -> do
    let
      known name = A.find (\w -> w.name == name) waiting
      jobs = A.sortWith (S.toLower <<< jobName)
        (A.filter (\job -> not only || isJust (known (jobName job)))
          (map Sf2 (A.filter (hasExtension ".sf2" <<< _.path) files) <> map (\main -> Sfz main files) mains))
      step i opened messages = case A.index jobs i of
        Nothing -> do
          addAll ui opened \skipped -> do
            let notes = messages <> (if skipped > 0 then [ Txt.soundFont.tooLargeToKeep { count: show skipped } ] else [])
            unless (A.null notes) $ showErrors notes
        Just job -> do
          D.setOptionText ui.select "sf" (Txt.soundFont.loadingOf { done: show (i + 1), total: show (A.length jobs) })
          readJob (_.program <$> known (jobName job)) job \result -> do
            -- SFZ が何百もあるときに画面が固まらないように、1 件ごとにブラウザに処理を返す
            let next o m = void $ D.setTimeout 0 (step (i + 1) o m)
            case result of
              Left message -> next opened (A.snoc messages message)
              Right r -> next (A.snoc opened r.item) (messages <> r.warnings)
    if A.null jobs then refresh ui false *> showErrors [ if only then Txt.soundFont.notFound else Txt.soundFont.noFile ] else step 0 [] []

-- | 1 件を読み解く。saved は前に割り当てた音色 (あれば SFZ に使う)。だめなら、ファイル名を添えた理由
readJob :: Maybe Int -> Job -> (Either String { item :: Opened, warnings :: Array String } -> Effect Unit) -> Effect Unit
readJob saved job k = case job of
  Sf2 file -> SF.parse file.data sampleFailed case _ of
    Left error -> k (Left (named file.path (failureText error)))
    Right font -> k (Right { item: { name: file.path, program: 0, files: [ file ], font }, warnings: [] })
  Sfz main files -> do
    let program = fromMaybe (guessProgram main.path) saved
    readSfzAs files main program case _ of
      Left error -> k (Left (named main.path (failureText error)))
      Right r -> k (Right
        { item: { name: main.path, program, files: r.used, font: r.font }
        , warnings: missingText main.path r.missing
        })

-- | どれのことか分かるように、名前を添える
named :: String -> String -> String
named name message = name <> ": " <> message

-- | SFZ の音声ファイルが count 個足りないことの知らせ (0 なら空)
missingText :: String -> Int -> Array String
missingText name count = if count > 0 then [ named name (Txt.soundFont.missing { count: show count }) ] else []

-- | files の中の main を、program の音色として読み解く
readSfzAs :: Array SF.File -> SF.File -> Int -> (Either String { font :: SF.Font, missing :: Int, used :: Array SF.File } -> Effect Unit) -> Effect Unit
readSfzAs = SF.parseSfz

-- | 開いたものを一覧の先頭 (いちばん優先) にまとめて足して、すぐに使い、保存する。何もなければ表示を戻すだけ。
-- | まだ読み込めていないものと同じ名前なら、開き直したとみなして、順番を引き継ぎ、古い方を消す
addAll :: Ui -> Array Opened -> (Int -> Effect Unit) -> Effect Unit
addAll ui opened done
  | A.null opened = refresh ui false *> done 0
  | otherwise = do
      items <- Ref.read ui.loaded
      keep <- D.getChecked ui.keep
      again <- Ref.read ui.waiting <#> A.partition \old -> A.any (\new -> new.name == old.name) opened
      Ref.write again.no ui.waiting
      for_ again.yes \old -> SF.removeEntry old.id (pure unit) (const (pure unit))
      let top = A.foldl min 0 (map _.entry.order items <> map _.order (again.no <> again.yes))
      added <- for (A.mapWithIndex Tuple opened) \(Tuple i item) -> do
        id <- SF.newEntryId
        let
          order = maybe (top - A.length opened + i) _.order (A.find (\old -> old.name == item.name) again.yes)
          entry = { id, name: item.name, program: item.program, order, files: item.files }
        pure { entry, font: item.font, kept: false }
      let
        marked =
          if keep then withinLimit (A.filter isCopy items) added
          else map (\x -> x { kept = isDirect x.entry }) added
      Ref.modify_ (\now -> A.sortWith (_.entry.order) (marked <> now)) ui.loaded
      remember "sf"
      refresh ui true
      for_ marked save
      done (if keep then A.length (A.filter (not <<< _.kept) marked) else 0)

-- | 次に来たときのために保存する (写しを保存しないことにしたものは、道筋だけ)。保存できなくても、開いている間は使える
save :: Loaded -> Effect Unit
save x = SF.saveEntry x.kept x.entry (pure unit) (\error -> showErrors [ Txt.soundFont.saveFailed { error } ])

-- | 「写しを保存」を切り替えたとき。入にしたら、いま開いているものも保存する。
-- | 切にしても、前に保存した写しは勝手に消さない (残っていることと消し方を、一覧を開いて知らせる)
keepChanged :: Ui -> Boolean -> Effect Unit
keepChanged ui keep = do
  items <- Ref.read ui.loaded
  unless (A.null items) do
    when keep do
      let
        marked = withinLimit (A.filter isCopy items) (A.filter (not <<< _.kept) items)
        now = map (\x -> fromMaybe x (A.find (\m -> m.entry.id == x.entry.id) marked)) items
      for_ marked save
      Ref.write now ui.loaded
    unless keep $ when (A.any isCopy items) $ D.setAttr ui.panel "open" ""
    refresh ui false

-- | 写しを保存しない設定なのに、前に保存した写しが残っているときの知らせ
showNote :: Ui -> Effect Unit
showNote ui = do
  keep <- D.getChecked ui.keep
  copies <- A.length <<< A.filter isCopy <$> Ref.read ui.loaded
  D.setHidden ui.note (keep || copies == 0)
  D.setText ui.note (Txt.soundFont.copiesLeft { count: show copies })

-- ---------------------------------------------------------------- 一覧

-- | SFZ の 1 件か (使う音色を選べるのは SFZ だけ)
isSfz :: SF.Entry -> Boolean
isSfz entry = maybe false (\f -> hasExtension ".sfz" f.path || hasExtension ".exs" f.path) (A.head entry.files)

-- | 一覧にあるもの (読み込めていないものも含む) の id
listedIds :: Ui -> Effect (Array String)
listedIds ui = do
  items <- Ref.read ui.loaded
  waiting <- Ref.read ui.waiting
  pure (map _.entry.id items <> map _.id waiting)

-- | まとめて操作するボタンの文字と、押せるかどうかを、選んでいる数に合わせる
showPicked :: Ui -> Effect Unit
showPicked ui = do
  ids <- listedIds ui
  picked <- Ref.read ui.picked
  D.setText ui.all (if not (A.null ids) && A.length picked == A.length ids then Txt.soundFont.pickNone else Txt.soundFont.pickAll)
  D.setText ui.removeSel (Txt.soundFont.removeSelected { count: show (A.length picked) })
  D.setDisabled ui.removeSel (A.null picked)

-- | 全部を選ぶ。全部選んであれば、選ぶのをやめる
pickAll :: Ui -> Effect Unit
pickAll ui = do
  ids <- listedIds ui
  picked <- Ref.read ui.picked
  Ref.write (if A.length picked == A.length ids then [] else ids) ui.picked
  items <- Ref.read ui.loaded
  Ref.read ui.waiting >>= render ui items

-- | 行の左の、選ぶボタン。一覧が長くても重くならないように、押したボタンだけを書き換える
pickButton :: Ui -> String -> String -> Effect D.Element
pickButton ui id name = do
  b <- D.element "button" "mini sfpick"
  let
    mark on = do
      D.setText b (if on then "✓" else "")
      D.setAttr b "aria-pressed" (show on)
  D.setTitle b (Txt.soundFont.pickTip { name })
  D.setAttr b "aria-label" (Txt.soundFont.pickTip { name })
  mark <<< A.elem id =<< Ref.read ui.picked
  D.on b "click" \_ -> do
    Ref.modify_ (\xs -> if A.elem id xs then A.delete id xs else A.snoc xs id) ui.picked
    mark <<< A.elem id =<< Ref.read ui.picked
    showPicked ui
  pure b

-- | 一覧を作り直す。1 件が 1 行: 選ぶボタン、名前、(SFZ は) 割り当てる音色、順番を上げる、外す。
-- | まだ読み込めていないもの (waiting) は、その下に、選ぶボタンと名前と「外す」だけの行で並べる
render :: Ui -> Array Loaded -> Array SF.Stored -> Effect Unit
render ui items waiting = do
  D.setHTML ui.list ""
  ids <- listedIds ui
  Ref.modify_ (A.filter (_ `A.elem` ids)) ui.picked
  showPicked ui
  forWithIndex_ items \i item -> do
    row <- D.element "div" "sfrow"
    D.appendChild row =<< pickButton ui item.entry.id item.entry.name
    D.appendChild row =<< D.textElement "span" "sfname" (if item.kept then item.entry.name else Txt.soundFont.notKept { name: item.entry.name })
    when (isSfz item.entry) $ D.appendChild row =<< programSelect ui item
    up <- button "↑" Txt.soundFont.upTip (moveUp ui i)
    D.setDisabled up (i == 0)
    D.appendChild row up
    D.appendChild row =<< button "×" Txt.soundFont.removeTip (remove ui item.entry.id (if isCopy item then Txt.soundFont.removeCopyConfirm { name: item.entry.name } else Txt.soundFont.removeConfirm { name: item.entry.name }))
    D.appendChild ui.list row
  for_ waiting \entry -> do
    row <- D.element "div" "sfrow"
    D.appendChild row =<< pickButton ui entry.id entry.name
    let text = if SF.pathsOnly entry then Txt.soundFont.reselect else Txt.soundFont.waiting
    D.appendChild row =<< D.textElement "span" "sfname sfwaiting" (text { name: entry.name })
    D.appendChild row =<< button "×" Txt.soundFont.removeTip (remove ui entry.id (Txt.soundFont.removeConfirm { name: entry.name }))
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
  -- 百数十個の項目は、触れたときに作る (一覧が何百行もあると、全部の行に作るだけで固まる)
  let
    label n
      | n == drumProgram = Txt.soundFont.drums
      | n > drumProgram = fromMaybe "" (A.index groupNames (n - drumProgram - 1))
      | otherwise = "@" <> show n <> " " <> maybe "" _.name (A.index presetBank n)
    -- SF.groups と同じ並び
    groupNames = [ Txt.soundFont.allBrass, Txt.soundFont.allWoodwinds, Txt.soundFont.allStrings ]
    current = item.entry.program
  D.addOption sel (label current) (show current)
  filled <- Ref.new false
  let
    fill _ = Ref.read filled >>= \was -> unless was do
      Ref.write true filled
      value <- D.getValue sel
      D.setHTML sel ""
      for_ (A.range 0 SF.lastProgram) \n -> D.addOption sel (label n) (show n)
      D.setValue sel value
  D.on sel "pointerdown" fill
  D.on sel "focus" fill
  D.on sel "change" \_ -> do
    program <- fromMaybe 0 <<< Int.fromString <$> D.getValue sel
    for_ (A.head item.entry.files) \main -> readSfzAs item.entry.files main program case _ of
      Left error -> failed error
      Right r -> do
        -- kept は、この行を作った後に切り替わっていることがあるので、いまのものを使う
        Ref.modify_ (map \x -> if x.entry.id == item.entry.id then x { entry = x.entry { program = program }, font = r.font } else x) ui.loaded
        now <- Ref.read ui.loaded
        for_ (A.find (\x -> x.entry.id == item.entry.id) now) save
        refresh ui false
  pure sel

-- | i 番目を 1 つ上と入れ替えて保存する。優先順の番号は、読み込めていないものとぶつからないように、いまあるものを付け替える
moveUp :: Ui -> Int -> Effect Unit
moveUp ui i = do
  xs <- Ref.read ui.loaded
  let
    next = fromMaybe xs do
      a <- A.index xs (i - 1)
      b <- A.index xs i
      A.updateAt (i - 1) b xs >>= A.updateAt i a
    ordered = A.zipWith (\x old -> x { entry = x.entry { order = old.entry.order } }) next xs
  Ref.write ordered ui.loaded
  for_ ordered save
  refresh ui false

-- | question で確認してから、一覧と保存の両方から外す
remove :: Ui -> String -> String -> Effect Unit
remove ui id question = do
  ok <- D.confirm question
  when ok $ dropEntry ui id (refreshRemoved ui)

-- | 選んだものを、1 回の確認でまとめて外す。表示と音源の重ね直しは、全部外し終わってから 1 回だけ
removePicked :: Ui -> Effect Unit
removePicked ui = do
  ids <- Ref.read ui.picked
  ok <- D.confirm (Txt.soundFont.removeSelectedConfirm { count: show (A.length ids) })
  when ok do
    let
      step i = case A.index ids i of
        Nothing -> refreshRemoved ui
        Just id -> dropEntry ui id (step (i + 1))
    step 0

-- | 1 件を保存と一覧から消して、next へ進む (消せなければ知らせて、一覧に残したまま進む)
dropEntry :: Ui -> String -> Effect Unit -> Effect Unit
dropEntry ui id next = SF.removeEntry id
  ( do
      Ref.modify_ (A.filter (\x -> x.entry.id /= id)) ui.loaded
      Ref.modify_ (A.filter (\x -> x.id /= id)) ui.waiting
      next
  )
  ( \error -> do
      showErrors [ Txt.soundFont.removeFailed { error } ]
      next
  )

-- | 外した後の表示と音源。最後の 1 つを外していたら FM 音源に戻す
refreshRemoved :: Ui -> Effect Unit
refreshRemoved ui = do
  left <- Ref.read ui.loaded
  when (A.null left) do
    remember "fm"
    D.setValue ui.select "fm"
  refresh ui false

-- ---------------------------------------------------------------- 読み戻し

-- | 前に開いたものを開き直す (ページを開いたとき)。読む許可が切れているものは、ボタンを押してもらうまで待つ
-- | (ブラウザが許可を聞けるのは、利用者が何か押した直後だけなので)。使う音源は、前に使っていたものに戻す
restore :: Ui -> Effect Unit
restore ui = SF.loadEntries \entries -> unless (A.null entries) do
  openStored false entries \r -> do
    Ref.modify_ (_ <> map _.entry r.failed) ui.waiting
    source <- toMaybe <$> D.lsGet storageKeys.soundSource
    addOpened ui (source == Just "sf") r.opened
    -- 許可を待っているだけのものは、ボタンで分かるので知らせない
    let messages = r.warnings <> map reasonText (A.filter (\f -> f.reason /= "permission" && f.reason /= "reselect") r.failed)
    unless (A.null messages) $ showErrors messages

-- | 読み込めていないものを開き直す (ボタンを押したとき)。道筋しか覚えていないものだけなら、選び直してもらう
-- | (選ぶ画面は、ボタンを押した直後にしか出せないので、待たずに出す)
reopen :: Ui -> Effect Unit
reopen ui = do
  showErrors []
  waiting <- Ref.read ui.waiting
  let { yes: paths, no: entries } = A.partition SF.pathsOnly waiting
  if A.null entries then do
    -- フォルダから開いたもの (道筋に / がある) は、フォルダを選んでもらう
    let inFolder = A.any (\w -> S.contains (Pattern "/") w.name) paths
    input <- D.qs (if inFolder then "#fileSfzDir" else "#fileSf2")
    D.click input
    Ref.write true ui.reselecting
  else reopenStored ui entries

-- | 取っ手か写しのあるものを、許可を聞いて開き直す。開けたら、すぐに SoundFont で鳴らす
reopenStored :: Ui -> Array SF.Stored -> Effect Unit
reopenStored ui entries = do
  D.setDisabled ui.reload true
  openStored true entries \r -> do
    D.setDisabled ui.reload false
    -- 開いている間に外したものは、もう足さない
    still <- Ref.read ui.waiting
    let
      opened = A.filter (\x -> A.any (\w -> w.id == x.entry.id) still) r.opened
      isOpened w = A.any (\x -> x.entry.id == w.id) opened
      on = not (A.null opened)
    Ref.write (A.filter (not <<< isOpened) still) ui.waiting
    when on $ remember "sf"
    addOpened ui on opened
    let messages = r.warnings <> map reasonText r.failed
    unless (A.null messages) $ showErrors messages

-- | 読み込めなかった 1 件と、その理由 (名前)
type Failed = { entry :: SF.Stored, reason :: String }

-- | 読み込めなかった 1 件の知らせ
reasonText :: Failed -> String
reasonText f = named f.entry.name (failureText f.reason)

-- | 読み戻したものを、優先順に並べて一覧に足す (読み戻している間に、新しく開いたものがあることもある)
addOpened :: Ui -> Boolean -> Array Loaded -> Effect Unit
addOpened ui on items = do
  Ref.modify_ (\now -> A.sortWith (_.entry.order) (now <> items)) ui.loaded
  refresh ui on

-- | 保存してあるものを 1 つずつ開く。ask なら、読む許可がないときに利用者に聞く
openStored :: Boolean -> Array SF.Stored -> ({ opened :: Array Loaded, failed :: Array Failed, warnings :: Array String } -> Effect Unit) -> Effect Unit
openStored ask entries k = step 0 { opened: [], failed: [], warnings: [] }
  where
  step i acc = case A.index entries i of
    Nothing -> k acc
    Just stored ->
      let
        bad reason = step (i + 1) acc { failed = A.snoc acc.failed { entry: stored, reason } }
        good entry font warnings = step (i + 1) acc { opened = A.snoc acc.opened { entry, font, kept: true }, warnings = acc.warnings <> warnings }
      in
        SF.openEntry ask stored
          ( \entry -> case A.head entry.files of
              Nothing -> bad "missing"
              Just first
                | isSfz entry -> SF.parseSfz entry.files first entry.program case _ of
                    Left reason -> bad reason
                    Right r -> good entry r.font (missingText entry.name r.missing)
                | otherwise -> SF.parse first.data sampleFailed case _ of
                    Left reason -> bad reason
                    Right font -> good entry font []
          )
          bad
