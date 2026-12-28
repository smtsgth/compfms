-- | 楽器のアイコン (色付き)
-- |
-- | 音色の系統 (8 音色ずつ、patchFamilies と同じ並び) ごとのアイコンと、ドラム用のアイコン。
-- | 図形と対応表は src/Icons.json にある (48×48 の枠に、層を重ねて描く形)。このモジュールは描き方を受け持つ。
-- | 表示するときは絵の実際の範囲を測り、枠いっぱいに合わせる。
module Icons
  ( Layer
  , keyOf
  , keyOfPatch
  , svg
  , uiIcon
  , fillUiIcons
  , draw
  , family
  ) where

import Prelude

import Data.Array as A
import Data.Foldable (for_)
import Data.Map as Map
import Data.Maybe (Maybe, fromMaybe, maybe)
import Data.String as S
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Presets (drumFirst, extFirst, familySize)
import Util (toFixed)
import Web.Dom as D

-- | 重ねて描く図形 1 枚。d SVG パスの形、fill 塗りの色、stroke 線の色 (どちらも "" なら描かない)、w 線の太さの倍率
type Layer = { d :: String, fill :: String, stroke :: String, w :: Number }

-- | SVG の d → canvas に描ける Path2D。同じ文字列なら前に作ったものを返す
foreign import cachedPath :: String -> D.Path2D

-- | 図形の一覧と、音色番号との対応表 (src/Icons.json を tools/gen_data.mjs がまとめたもの)
-- |   icons: アイコン名と、重ねて描く層 (48×48 の枠で描いた SVG パスの d・塗り fill・線 stroke・線の太さの倍率 w。"" は描かない)
-- |     box は絵の範囲。lineScale: 倍率 w が 1 の線の太さ (絵の範囲の一辺に対する割合)
-- |   family: 音色の系統 (patchFamilies の順) → アイコン名
-- |   gm: GM 104〜127 (民族楽器・パーカッシブ・効果音) の 1 音色ごとのアイコン名
-- |   drums: ドラム音色 (160〜、Presets の並び順) ごとのアイコン名
-- |   ui: 操作のアイコン (1 色の線の絵)。name 名前、size 枠の一辺、svg 中身の図形
foreign import iconData
  :: { icons :: Array Icon
     , lineScale :: Number
     , family :: Array String
     , gm :: Array String
     , drums :: Array String
     , ui :: Array { name :: String, size :: Int, svg :: String }
     }

-- | 絵の範囲 (図形の座標での、正方形の左上と一辺)
type Box = { x :: Number, y :: Number, size :: Number }

-- | 楽器のアイコン 1 つ: 名前、下から順に重ねる層、絵の範囲 (この範囲を、描く大きさいっぱいに広げる)
type Icon = { name :: String, layers :: Array Layer, box :: Box }

-- | アイコン名 → 図形
icons :: Map.Map String Icon
icons = Map.fromFoldable (map (\i -> Tuple i.name i) iconData.icons)

-- | 名前で図形を探す
find :: String -> Maybe Icon
find k = Map.lookup k icons

-- | 音色の系統 (patchFamilies の順) → アイコン
family :: Array String
family = iconData.family

-- | 名前がアイコンの中にあればそのまま、無ければ "piano"
keyOf :: String -> String
keyOf k = if Map.member k icons then k else "piano"

-- | iconData.gm の先頭の音色番号 (GM の民族楽器から)
gmKeysFirst :: Int
gmKeysFirst = 104

-- | GM のストリングス系 (48〜51) は、弦楽器の絵にする
stringsFirst :: Int
stringsFirst = 48

-- | ストリングス系の最後の番号
stringsLast :: Int
stringsLast = 51

-- | 音色番号から (ドラムと、民族楽器から後の GM は 1 音色ごと、ほかは系統ごとの絵)
keyOfPatch :: Int -> String
keyOfPatch p
  | p >= drumFirst = fromMaybe "kit" (A.index iconData.drums (p - drumFirst))
  | p >= gmKeysFirst && p < extFirst = fromMaybe "ethnic" (A.index iconData.gm (p - gmKeysFirst))
  | p >= stringsFirst && p <= stringsLast = "violin"
  | otherwise = fromMaybe "piano" (A.index family (p / familySize))

-- | アイコン名の層 (無ければ空)
layersOf :: String -> Array Layer
layersOf k = maybe [] _.layers (find k)

-- | 絵の範囲 (アイコンの大きさいっぱいに広げる正方形)。ビルドのときに計算してある
boxOf :: String -> Box
boxOf k = maybe { x: 0.0, y: 0.0, size: 1.0 } _.box (find k)

-- | 線の太さは表示の大きさに対して一定 (枠いっぱいに拡大しても太くなりすぎない)
body :: String -> Box -> String
body k bx =
  let unit = iconData.lineScale * bx.size
  in S.joinWith "" $ layersOf k <#> \l ->
    "<path d=\"" <> l.d <> "\" fill=\"" <> (if l.fill == "" then "none" else l.fill) <> "\""
      <> (if l.stroke /= "" then " stroke=\"" <> l.stroke <> "\" stroke-width=\"" <> toFixed 3 (unit * l.w) <> "\" stroke-linecap=\"round\" stroke-linejoin=\"round\"" else "")
      <> "/>"

-- | DOM に入れる SVG 文字列
svg :: String -> Int -> String
svg k0 size =
  let
    k = keyOf k0
    bx = boxOf k
    vb = S.joinWith " " (map (toFixed 2) [ bx.x, bx.y, bx.size, bx.size ])
  in
    "<svg class=\"ficon\" viewBox=\"" <> vb <> "\" width=\"" <> show size <> "\" height=\"" <> show size <> "\" aria-hidden=\"true\">" <> body k bx <> "</svg>"

-- | 操作のアイコンの SVG 文字列 (楽器のアイコンと違い、色は文字の色に合わせる)
uiIcon :: String -> String
uiIcon name = A.find (\i -> i.name == name) iconData.ui # maybe "" \i ->
  "<svg viewBox=\"" <> uiViewBox i.size <> "\" aria-hidden=\"true\">" <> i.svg <> "</svg>"

-- | 操作のアイコンの枠 (左上が原点の正方形)
uiViewBox :: Int -> String
uiViewBox size = "0 0 " <> show size <> " " <> show size

-- | index.html の <svg data-icon="名前"> に、操作のアイコンの絵を入れる (画面の準備のとき 1 回だけ)
fillUiIcons :: Effect Unit
fillUiIcons = D.qsa "svg[data-icon]" >>= \els -> for_ els \el -> do
  name <- D.getData el "icon"
  for_ (A.find (\i -> i.name == name) iconData.ui) \i -> do
    D.setAttr el "viewBox" (uiViewBox i.size)
    D.setAttr el "aria-hidden" "true"
    D.setHTML el i.svg

-- | アイコンをキャンバスに描く (k0 は名前、x y は左上、size は一辺)
draw :: D.Ctx -> String -> Number -> Number -> Number -> Effect Unit
draw c k0 x y size = do
  let
    k = keyOf k0
    bx = boxOf k
    s = size / bx.size
    -- 線の太さ。もとの枠 (frame) での太さを、範囲の大きさに合わせて縮める
    u = iconData.lineScale * bx.size
  D.save c
  -- 絵の範囲 (bx) が、(x, y) から size 四方にちょうど収まるように座標を移す
  D.translate c x y
  D.scale c s s
  D.translate c (-bx.x) (-bx.y)
  D.setLineCap c "round"
  D.setLineJoin c "round"
  -- 層を書いた順に、塗りつぶし、線の順で重ねる (色が "" なら描かない)
  for_ (layersOf k) \l -> do
      let p = cachedPath l.d
      when (l.fill /= "") do
        D.setFill c l.fill
        D.fillPath c p
      when (l.stroke /= "") do
        D.setStroke c l.stroke
        D.setLineWidth c (u * l.w)
        D.strokePath c p
  D.restore c
