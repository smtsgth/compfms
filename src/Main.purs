-- | 入口: アプリ本体を作り、楽譜エディタをつなぐ
module Main (main) where

import Prelude

import App as App
import Effect (Effect)
import Score.Editor as Editor

-- | ページを開いたときに 1 回だけ動く。アプリ本体が返す窓口 (AppApi) を、楽譜エディタに渡す
main :: Effect Unit
main = do
  api <- App.init
  Editor.init api
