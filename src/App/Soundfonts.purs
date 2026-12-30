-- | SoundFont (.sf2) と SFZ の管理: 開く、複数を重ねる、並べ替える、外す、ブラウザに保存して次回も使う。
-- |   同じ音色が複数にあるときは、一覧の上にあるものを使う (新しく開いたものが上)。
module App.Soundfonts (setupSoundSource) where

import Prelude

import App.Env (showErrors)
import Audio as Au
import Data.Array as A
import Data.Either (Either(..))
import Data.Foldable (for_, traverse_)
import Data.FoldableWithIndex (forWithIndex_)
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

setupSoundSource :: Effect Unit
setupSoundSource = do
  select <- D.qs "#soundSource"
  sfOption <- D.qs "#sfOption"
  list <- D.qs "#sfList"
  panel <- D.qs "#sfPanel"
  loaded <- Ref.new ([] :: Array Loaded)
  -- 重ねたもの (選択欄で SoundFont を選んだときに使う)
  merged <- Ref.new (Nothing :: Maybe SF.Font)
  let
    remember source = void $ D.lsSet storageKeys.soundSource source
    use font = do
      Au.setSoundFont font
      D.setValue select (maybe "fm" (const "sf") font)
    sampleFailed = showErrors [ Txt.soundFont.sampleFailed ]
    reason = case _ of
      "notSf2" -> Txt.soundFont.notSf2
      "compressed" -> Txt.soundFont.compressed
      "unreadable" -> Txt.soundFont.unreadable
      "noSamples" -> Txt.soundFont.noSamples
      _ -> Txt.soundFont.broken
    failed error = showErrors [ Txt.soundFont.failed { error: reason error } ]
    -- 一覧が変わったら、重ね直して、表示と音源に反映する
    refresh on = do
      items <- Ref.read loaded
      font <- if A.null items then pure Nothing else Just <$> SF.merge (map _.font items) sampleFailed
      Ref.write font merged
      D.setOptionText select "sf" case items of
        [] -> "SoundFont"
        [ one ] -> Txt.soundFont.option { name: one.entry.name }
        _ -> Txt.soundFont.count { count: show (A.length items) }
      D.setDisabled sfOption (A.null items)
      D.setHidden panel (A.null items)
      v <- D.getValue select
      use (if on || v == "sf" then font else Nothing)
      render items
    save entry = SF.saveEntry entry (pure unit) (\error -> showErrors [ Txt.soundFont.saveFailed { error } ])
    -- 開いたものを一覧の先頭に足して、すぐに使う
    add item = do
      Ref.modify_ (A.cons item) loaded
      remember "sf"
      refresh true
      save item.entry
    topOrder = Ref.read loaded <#> \items -> maybe 0 (\x -> x.entry.order - 1) (A.head items)
    openSf2 file = do
      D.setOptionText select "sf" Txt.soundFont.loading
      SF.parse file.data sampleFailed case _ of
        Left error -> failed error *> refresh false
        Right font -> do
          id <- SF.newEntryId
          order <- topOrder
          add { entry: { id, name: file.path, program: 0, order, files: [ file ] }, font }
    -- files の中の main を、program の音色として開く
    openSfz files main program k = do
      D.setOptionText select "sf" Txt.soundFont.loading
      SF.parseSfz (A.cons main (A.filter (\f -> f.path /= main.path) files)) program case _ of
        Left error -> failed error *> refresh false
        Right r -> do
          when (r.missing > 0) $ showErrors [ Txt.soundFont.missing { count: show r.missing } ]
          k r
    update id f = do
      Ref.modify_ (map \x -> if x.entry.id == id then f x else x) loaded
    render items = do
      D.setHTML list ""
      forWithIndex_ items \i item -> do
        row <- D.element "div" "sfrow"
        D.appendChild row =<< D.textElement "span" "sfname" item.entry.name
        when (isSfz item.entry) do
          sel <- D.element "select" "mini"
          D.setTitle sel Txt.soundFont.programTip
          forWithIndex_ (A.take drumProgram presetBank) \n p -> D.addOption sel ("@" <> show n <> " " <> p.name) (show n)
          D.addOption sel Txt.soundFont.drums (show drumProgram)
          D.setValue sel (show item.entry.program)
          D.on sel "change" \_ -> do
            program <- fromMaybe 0 <<< Int.fromString <$> D.getValue sel
            for_ (A.head item.entry.files) \main -> openSfz item.entry.files main program \r -> do
              let entry = item.entry { program = program }
              update entry.id (const { entry, font: r.font })
              save entry
              refresh false
          D.appendChild row sel
        up <- button "↑" Txt.soundFont.upTip do
          -- 1 つ上と入れ替え、優先順を振り直して保存する
          next <- Ref.read loaded <#> \xs -> fromMaybe xs do
            a <- A.index xs (i - 1)
            b <- A.index xs i
            A.updateAt (i - 1) b xs >>= A.updateAt i a
          let ordered = A.mapWithIndex (\k x -> x { entry = x.entry { order = k } }) next
          Ref.write ordered loaded
          traverse_ (save <<< _.entry) ordered
          refresh false
        D.setDisabled up (i == 0)
        D.appendChild row up
        remove <- button "×" Txt.soundFont.removeTip do
          ok <- D.confirm (Txt.soundFont.removeConfirm { name: item.entry.name })
          when ok $ SF.removeEntry item.entry.id
            ( do
                Ref.modify_ (A.filter (\x -> x.entry.id /= item.entry.id)) loaded
                left <- Ref.read loaded
                when (A.null left) do
                  remember "fm"
                  D.setValue select "fm"
                refresh false
            )
            (\error -> showErrors [ Txt.soundFont.removeFailed { error } ])
        D.appendChild row remove
        D.appendChild list row
    button label tip action = do
      b <- D.textElement "button" "mini" label
      D.setTitle b tip
      D.setAttr b "aria-label" tip
      D.on b "click" \_ -> action
      pure b
    isSfz entry = maybe false (\f -> isSfzPath f.path) (A.head entry.files)
    isSfzPath path = S.toLower (S.drop (S.length path - 4) path) == ".sfz"
    pick files = do
      showErrors []
      let sf2 = A.filter (\f -> S.toLower (S.drop (S.length f.path - 4) f.path) == ".sf2") files
      traverse_ openSf2 sf2
      SF.mainSfz files \mains -> do
        for_ mains \main -> do
          let program = guessProgram main.path
          openSfz files main program \r -> do
            id <- SF.newEntryId
            order <- topOrder
            add { entry: { id, name: main.path, program, order, files: r.used }, font: r.font }
        when (A.null mains && A.null sf2) $ showErrors [ Txt.soundFont.noFile ]
  -- 音源の切り替え
  D.on select "change" \_ -> do
    v <- D.getValue select
    remember v
    use =<< if v == "sf" then Ref.read merged else pure Nothing
  for_ [ "#fileSf2", "#fileSfzDir" ] \id -> D.qs id >>= \input -> SF.onPickFiles input pick
  -- 前に保存したものを、順に開き直す。すべて開いたら、前に使っていた音源に戻す
  SF.loadEntries \entries -> do
    let
      restore items = do
        Ref.modify_ (\now -> A.sortWith (_.entry.order) (now <> items)) loaded
        source <- toMaybe <$> D.lsGet storageKeys.soundSource
        refresh (source == Just "sf")
      step i items = case A.index entries i of
        Nothing -> unless (A.null items) $ restore items
        Just entry -> case A.head entry.files of
          Nothing -> step (i + 1) items
          Just first
            | isSfzPath first.path -> SF.parseSfz entry.files entry.program case _ of
                Left _ -> step (i + 1) items
                Right r -> step (i + 1) (A.snoc items { entry, font: r.font })
            | otherwise -> SF.parse first.data sampleFailed case _ of
                Left error -> failed error *> step (i + 1) items
                Right font -> step (i + 1) (A.snoc items { entry, font })
    step 0 []
