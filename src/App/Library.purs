-- | 内蔵曲の追加・削除・曲情報の変更。
-- |   サーバーのない静的なサイトなので、変更はこのブラウザに保存し、一覧を作るときに内蔵曲に重ねる。
-- |   書き出した JSON を読み込めば、ほかの端末にも同じ変更を反映できる。
module App.Library
  ( Lib, Info, Added, Source(..), Item, items, loadLibrary, storeLibrary, newId
  , getText, putText, deleteText, exportJson, importJson
  ) where

import Prelude

import App.SongPicker (LibSong)
import Data.Array as A
import Data.Maybe (Maybe(..), maybe)
import Effect (Effect)
import Songs (SongEntry)

-- | 変更できる曲の情報
type Info = { name :: String, composer :: String, group :: String, reading :: String }

-- | 追加した曲 (MML は id を鍵にして IndexedDB に置く)
type Added = { id :: String, name :: String, composer :: String, group :: String, reading :: String, seconds :: Int }

-- | 保存する変更。hidden 消した内蔵曲の鍵、info 曲情報を直した内蔵曲 (key はもとの「グループ、タブ、曲名」)
type Lib =
  { hidden :: Array String
  , info :: Array { key :: String, name :: String, composer :: String, group :: String, reading :: String }
  , added :: Array Added
  }

-- | 曲の MML のありか: app.js の中の曲 (番号)、songs/ のファイル、追加した曲 (id)
data Source = Sample Int | File String | User String

-- | 一覧の 1 曲。key は内蔵曲ではもとの曲の鍵 (変更を覚えるのに使う)
type Item =
  { key :: String, group :: String, name :: String, composer :: String, reading :: String, seconds :: Int, source :: Source }

foreign import loadLibrary :: Effect Lib
foreign import storeLibrary :: Lib -> Effect Boolean
foreign import newId :: Effect String
foreign import getText :: String -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
foreign import putText :: String -> String -> Effect Unit -> (String -> Effect Unit) -> Effect Unit
foreign import deleteText :: String -> Effect Unit
foreign import exportJson :: Lib -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
foreign import importJson :: String -> Lib -> (Lib -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit

-- | 一覧に出す曲。並びは app.js の中の曲、追加した曲、songs/ の曲
-- | (songs/ の一覧は後から届くので、最後にすると、先の曲の番号が変わらない)
items :: Lib -> Array SongEntry -> Array LibSong -> Array Item
items lib samples files =
  A.catMaybes (A.mapWithIndex (\i s -> builtin (Sample i) s.group s.name s.composer s.reading s.seconds) samples)
    <> map added lib.added
    <> A.mapMaybe (\s -> builtin (File s.file) s.group s.name s.composer s.reading s.seconds) files
  where
  added a = { key: "user:" <> a.id, group: a.group, name: a.name, composer: a.composer, reading: a.reading, seconds: a.seconds, source: User a.id }
  -- 消した曲は出さず、曲情報を直した曲は直した内容にする
  builtin :: Source -> String -> String -> String -> String -> Int -> Maybe Item
  builtin source group name composer reading seconds =
    let
      key = group <> "\t" <> name
      over = A.find (\e -> e.key == key) lib.info
      item = maybe { key, group, name, composer, reading, seconds, source }
        (\o -> { key, group: o.group, name: o.name, composer: o.composer, reading: o.reading, seconds, source }) over
    in if A.elem key lib.hidden then Nothing else Just item
