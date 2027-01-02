-- | DOM と Canvas 2D の薄い接続部分 (FFI。1 つの API を呼ぶだけで、判断や計算は呼ぶ側で行う) と、それを組み合わせた画面の部品
module Web.Dom where

import Prelude

import Data.Array as A
import Data.ArrayBuffer.Types (ArrayBuffer)
import Data.Foldable (for_, traverse_)
import Data.Int as Int
import Data.Maybe (fromMaybe, maybe)
import Data.Nullable (Nullable, toMaybe)
import Data.Number as N
import Effect (Effect)
import Effect.Ref as Ref

-- | HTML の要素
foreign import data Element :: Type
-- | イベント
foreign import data Event :: Type
-- | 利用者が選んだファイル
foreign import data File :: Type

-- | 画面上の位置と大きさ (px)
type Rect = { left :: Number, top :: Number, width :: Number, height :: Number }

-- | 指 1 本の位置と番号
type Touch = { x :: Number, y :: Number, id :: Int }

-- | 要素の取得・作成・並べ替え。
-- | qs: セレクタで 1 つ探す (無いとエラー)、qsa: 全部、qsIn: 要素の中から探す (無ければ null)

-- | セレクタに合う最初の要素 (なければエラー)
foreign import qs :: String -> Effect Element
-- | セレクタに合う要素すべて
foreign import qsa :: String -> Effect (Array Element)
-- | 要素の中で、セレクタに合う最初のもの (なければ null)
foreign import qsIn :: Element -> String -> Effect (Nullable Element)
-- | 名前 ("div" など) の要素を作る
foreign import createElement :: String -> Effect Element
-- | 1 つ目の要素の最後に、2 つ目を加える
foreign import appendChild :: Element -> Element -> Effect Unit
-- | 要素を取り除く
foreign import removeEl :: Element -> Effect Unit
-- | 子の要素すべて
foreign import children :: Element -> Effect (Array Element)
-- | 親の要素
foreign import parentEl :: Element -> Effect Element
-- | 要素の中身・属性・クラス・スタイルの設定 (setText は文字、setHTML は HTML。HTML には外部の文字列を入れない)

-- | 文字を書く (同じ文字なら何もしない)
foreign import setText :: Element -> String -> Effect Unit
-- | HTML を書く
foreign import setHTML :: Element -> String -> Effect Unit
-- | 属性 (名前、値)
foreign import setAttr :: Element -> String -> String -> Effect Unit
-- | スタイル (名前、値)。"--lit" のような CSS 変数も書ける
foreign import setStyle :: Element -> String -> String -> Effect Unit
-- | クラスを付ける (true) か外す (false)
foreign import setClass :: Element -> String -> Boolean -> Effect Unit
-- | クラスを全部置き換える
foreign import setClassName :: Element -> String -> Effect Unit
-- | 入力欄・選択欄・チェックボックスの値、data 属性、表示・無効の状態

-- | 入力欄・選択欄の値
foreign import getValue :: Element -> Effect String
-- | 値を書く。同じ値なら何もしない (カーソルの位置が飛ばないように)
foreign import setValue :: Element -> String -> Effect Unit
-- | チェックが入っているか
foreign import getChecked :: Element -> Effect Boolean
-- | チェックを入れる・外す
foreign import setChecked :: Element -> Boolean -> Effect Unit
-- | 使えない状態にするか
foreign import setDisabled :: Element -> Boolean -> Effect Unit
-- | 隠すか
foreign import setHidden :: Element -> Boolean -> Effect Unit
-- | data-〜 属性の値 (なければ "")。名前には「data-」を付けない
foreign import getData :: Element -> String -> Effect String
-- | data-〜 属性に書く (名前、値)
foreign import setData :: Element -> String -> String -> Effect Unit
-- | マウスを載せたときの説明
foreign import setTitle :: Element -> String -> Effect Unit
-- | フォーカス・スクロール・大きさ・位置の取得と設定 (clientWidth は内側、offsetWidth は枠込み)

-- | フォーカスする (画面はスクロールさせない)
foreign import focus :: Element -> Effect Unit
-- | フォーカスを外す
foreign import blur :: Element -> Effect Unit
-- | 要素が見える位置まで、滑らかにスクロールする
foreign import scrollIntoView :: Element -> Effect Unit
-- | 画面上の位置と大きさ
foreign import rect :: Element -> Effect Rect
-- | 内側の幅と高さ (枠とスクロールバーを除く)
foreign import clientWidth :: Element -> Effect Number
-- | 内側の高さ
foreign import clientHeight :: Element -> Effect Number
-- | 枠も含む幅と高さ
foreign import offsetWidth :: Element -> Effect Number
-- | 枠も含む高さ
foreign import offsetHeight :: Element -> Effect Number
-- | スクロールの位置 (左と上)
foreign import scrollLeft :: Element -> Effect Number
-- | 上からのスクロールの位置
foreign import scrollTop :: Element -> Effect Number
-- | スクロールの位置を変える
foreign import setScrollLeft :: Element -> Number -> Effect Unit
-- | 縦のスクロールの位置を変える
foreign import setScrollTop :: Element -> Number -> Effect Unit
-- | 要素の比較・包含・選択欄 (select) の項目の操作・イベントの発火

-- | 同じ要素か
foreign import isSameEl :: Element -> Element -> Boolean
-- | フォーカスのある要素
foreign import activeElement :: Effect Element
-- | 1 つ目の要素の中に、2 つ目があるか
foreign import contains :: Element -> Element -> Effect Boolean
-- | 選択欄の項目すべて
foreign import options :: Element -> Effect (Array Element)
-- | 選択欄 (またはグループ) に項目を足す (表示の文字、値)
foreign import addOption :: Element -> String -> String -> Effect Unit
-- | 選択欄に見出し付きのグループを足す。返ったものに addOption で項目を足す
foreign import addOptGroup :: Element -> String -> Effect Element
-- | 値で項目を探し、表示の文字を変える (値、文字)
foreign import setOptionText :: Element -> String -> String -> Effect Unit
-- | 選んでいる項目の表示の文字
foreign import selectedText :: Element -> Effect String
-- | 使えない状態か
foreign import isDisabled :: Element -> Effect Boolean
-- | 要素の文字
foreign import textOf :: Element -> Effect String
-- | スライダーの範囲の下限と上限
foreign import getMin :: Element -> Effect Number
-- | スライダーの範囲の上限
foreign import getMax :: Element -> Effect Number
-- | イベント ("input"、"change" など) を起こす。値をプログラムから変えたことを知らせるのに使う
foreign import dispatch :: Element -> String -> Effect Unit
-- | 要素を押したことにする
foreign import click :: Element -> Effect Unit

-- | イベントの登録 (on: 要素、onWindow: window)

-- | 要素にイベントの処理を付ける
foreign import on :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
-- | preventDefault できるリスナー (passive: false)
foreign import onActive :: Element -> String -> (Event -> Effect Unit) -> Effect Unit
-- | window にイベントの処理を付ける
foreign import onWindow :: String -> (Event -> Effect Unit) -> Effect Unit
-- | イベントの中身を読む (キー・マウス・ポインタ・ホイール・ファイルの情報)。
-- | evKey は文字、evCode はキーの物理的な位置 (レイアウトによらない)

-- | ブラウザの標準の動作を止める
foreign import preventDefault :: Event -> Effect Unit
-- | 外側の要素にイベントを伝えない
foreign import stopPropagation :: Event -> Effect Unit
-- | 入力された文字 ("a"、"Escape" など)
foreign import evKey :: Event -> String
-- | キーの位置 ("KeyZ" など)
foreign import evCode :: Event -> String
-- | Ctrl または Command
foreign import evCtrl :: Event -> Boolean
-- | Shift・Alt を押しているか
foreign import evShift :: Event -> Boolean
-- | Alt を押しているか
foreign import evAlt :: Event -> Boolean
-- | 押し続けによる繰り返しか
foreign import evRepeat :: Event -> Boolean
-- | 画面上の座標 (px)
foreign import evX :: Event -> Number
-- | 画面上の縦の座標 (px)
foreign import evY :: Event -> Number
-- | マウスのボタン (0 左、1 中、2 右)
foreign import evButton :: Event -> Int
-- | ポインタの番号 (指ごとに違う) と、種類 ("mouse"・"pen"・"touch")
foreign import evPointerId :: Event -> Int
-- | ポインタの種類 ("mouse"・"pen"・"touch")
foreign import evPointerType :: Event -> String
-- | ホイールの回転量
foreign import evDeltaX :: Event -> Number
-- | ホイールの縦の回転量
foreign import evDeltaY :: Event -> Number
-- | イベントの起きた要素
foreign import evTarget :: Event -> Element
-- | ファイル選択欄で選ばれたファイル (使うのは下の onPickFile)
foreign import evFiles :: Event -> Array File
-- | ポインタを要素に捕まえる (要素の外に出ても、離すまで move・up を受け取る。ドラッグ用)

-- | 捕まえる (要素、ポインタの番号)
foreign import setPointerCapture :: Element -> Int -> Effect Unit
-- | 放す
foreign import releasePointerCapture :: Element -> Int -> Effect Unit
-- | 捕まえているか
foreign import hasPointerCapture :: Element -> Int -> Effect Boolean

-- | ブラウザの機能: 画面の倍率、アニメーションフレーム、タイマー、localStorage (lsGet / lsSet)、確認・入力のダイアログ、乱数、要素の大きさの監視

-- | 画面の倍率 (高精細な画面では 2 など)
foreign import devicePixelRatio :: Effect Number
-- | 次に画面を描く直前に 1 回呼ぶ。渡る数は時刻 (ミリ秒)
foreign import requestAnimationFrame :: (Number -> Effect Unit) -> Effect Unit
-- | 指定したミリ秒の後に 1 回呼ぶ。返る番号を clearTimeout に渡すと取り消せる
foreign import setTimeout :: Int -> Effect Unit -> Effect Int
-- | setTimeout の予約を取り消す
foreign import clearTimeout :: Int -> Effect Unit
-- | 指定したミリ秒ごとに呼ぶ。clearInterval で止める
foreign import setInterval :: Int -> Effect Unit -> Effect Int
-- | setInterval の繰り返しを止める
foreign import clearInterval :: Int -> Effect Unit
-- | localStorage の値 (名前)。ないか、使えなければ null
foreign import lsGet :: String -> Effect (Nullable String)
-- | localStorage に書く (名前、値)。書けたら true
foreign import lsSet :: String -> String -> Effect Boolean
-- | 「OK / キャンセル」を尋ねる。OK なら true
foreign import confirm :: String -> Effect Boolean
-- | 0 以上 1 未満の乱数
foreign import random :: Effect Number
-- | 文字の入力を尋ねる (説明、初めの値)。キャンセルなら null
foreign import prompt :: String -> String -> Effect (Nullable String)
-- | メッセージを出す
foreign import alert :: String -> Effect Unit
-- | 要素の大きさが変わるたびに呼ぶ
foreign import observeResize :: Element -> Effect Unit -> Effect Unit
-- | 要素が画面に見えているかが変わったときに呼ぶ
foreign import observeVisible :: Element -> (Boolean -> Effect Unit) -> Effect Unit
-- | window に値を置く (開発・テスト用)
foreign import setGlobal :: forall a. String -> a -> Effect Unit

-- | そのほか: 座標から要素を探す、タブが隠れているか、キー入力中か、Tab の挿入、ファイルの読み込み、
-- | ネットワークからの読み込み (fetchText)、ファイルとしてのダウンロード

-- | ファイルの中身になるデータ
foreign import data Blob :: Type
-- | 画面上の座標にある一番手前の要素
foreign import elementFromPoint :: Number -> Number -> Effect (Nullable Element)
-- | el から上へ sel に合う要素を探し、その属性 k (なければ "")
foreign import closestAttr :: Element -> String -> String -> Effect String
-- | タブが隠れているか
foreign import docHidden :: Effect Boolean
-- | イベントの種類 ("pointerup" など)
foreign import evType :: Event -> String
-- | 文字の入力欄や選択欄での操作か (このときは、PC キーでの演奏などをしない)
foreign import isTyping :: Event -> Boolean
-- | スライダーでの操作か
foreign import targetIsRange :: Event -> Boolean
-- | テキスト欄のカーソル位置にタブを入れる
foreign import insertTab :: Element -> Effect Unit
-- | ファイルの名前
foreign import fileName :: File -> String
-- | ファイルの大きさ (バイト。中身は読まない)
foreign import fileSize :: File -> Number
-- | ファイルを読み、中身のバイト列を渡す
foreign import readFileBytes :: File -> (Array Int -> Effect Unit) -> Effect Unit
-- | UTF-8 のバイト列 → 文字列
foreign import decodeUtf8 :: Array Int -> String
-- | URL のテキストを読む。引数は、URL、読めたとき (本文)、失敗したとき (理由)
foreign import fetchText :: String -> (String -> Effect Unit) -> (String -> Effect Unit) -> Effect Unit
-- | ファイルとして保存させる (名前、中身、種類)
foreign import downloadText :: String -> String -> String -> Effect Unit
-- | 同じく、中身がバイト列のもの
foreign import downloadBytes :: String -> Array Int -> String -> Effect Unit
-- | 同じく、作っておいた Blob
foreign import downloadBlobImpl :: String -> Blob -> Effect Unit
-- | 文字列とバイト列から Blob を作る (中身 → 種類)
-- | 選ばれたファイルを Blob として扱う (中身は読まない)
foreign import fileBlob :: File -> Blob
-- | 文字列から Blob を作る (中身、種類)
foreign import textBlob :: String -> String -> Blob
-- | バイト列から Blob を作る (中身、種類)
foreign import bytesBlob :: Array Int -> String -> Blob
-- | 文字列の Blob を作って URL (blob:) を返す
foreign import textBlobUrl :: String -> String -> Effect String
-- | 文字列 (1 つ目) を種類 (2 つ目) の data: URL にする
foreign import textDataUrl :: String -> String -> String
-- | ArrayBuffer の中身の Blob (種類 type)
foreign import bufferBlob :: ArrayBuffer -> String -> Blob

-- | セレクタで要素を探してイベントを付ける (イベントの中身は使わない)
on' :: String -> String -> Effect Unit -> Effect Unit
on' sel typ f = do
  el <- qs sel
  on el typ (\_ -> f)

-- ------------------------------------------------------------------ 組み合わせた部品
-- ここから rememberedSlider までは、上の関数を組み合わせて、画面のあちこちで使う決まった手順をまとめたもの

-- | クラス名 (空白で区切ればいくつでも) を付けた要素を作る。
-- | 作っただけでは画面に出ないので、呼ぶ側で中身を整えてから appendChild で入れる
element :: String -> String -> Effect Element
element tag cls = do
  el <- createElement tag
  setClassName el cls
  pure el

-- | 文字の入った要素を作る (引数はタグ名、クラス名、文字)。
-- | 文字は setText で入れるので、曲名などに < や & があっても、HTML とは解釈されずそのまま出る
textElement :: String -> String -> String -> Effect Element
textElement tag cls text = do
  el <- element tag cls
  setText el text
  pure el

-- | 時間のかかる処理の間、ボタンを押せなくして、文字を text に変える。
-- | 返すのは元に戻す処理で、成功しても失敗しても、終わったら必ず呼ぶ。
-- | 元の文字はボタンから読んで覚えておくので、HTML を直しても、ここを直さなくてよい。
-- | 文字だけのボタンに使う (中にアイコンがあると、文字を入れ替えたときに消える)
busy :: Element -> String -> Effect (Effect Unit)
busy button text = do
  label <- textOf button
  setDisabled button true
  setText button text
  pure do
    setDisabled button false
    setText button label

-- | 入力欄や選択欄の値を数として読む (数でなければ 1 つ目の引数の値)。
-- | 欄が空のときも数ではないので、1 つ目の引数の値になる。範囲の確認はしないので、必要なら呼ぶ側で行う
getNumber :: Number -> Element -> Effect Number
getNumber other el = fromMaybe other <<< N.fromString <$> getValue el

-- | 同じく、整数として読む。小数 (「1.5」など) は整数ではないので、これも 1 つ目の引数の値になる。
-- | 番号を値に持つ選択欄では、「何も選んでいない」を見分けたいときに -1 を渡す
getInt :: Int -> Element -> Effect Int
getInt other el = fromMaybe other <<< Int.fromString <$> getValue el

-- | どれか 1 つを選ぶボタンの組 (sel はボタンのセレクタ)。押すと、そのボタンの data-〜 属性 key の値を pick に渡す。
-- | key は「data-」を付けない名前 (data-len なら "len")。ボタンは呼んだときに探すので、後から加えたボタンには効かない。
-- | 光らせ方は変えないので、選んだ後の見た目は、呼ぶ側で markChosen を使って合わせる
onChoose :: String -> String -> (String -> Effect Unit) -> Effect Unit
onChoose sel key pick = qsa sel >>= traverse_ \b -> on b "click" \_ -> pick =<< getData b key

-- | ボタンの組のうち、data-〜 属性 key の値が isOn に合うものを光らせ、ほかは戻す。
-- | 光らせるのは、クラス on を付けること (見た目は CSS が決める)。
-- | 判定が値ごとなので、同時にいくつ光らせてもよく、どれも光らせないこともできる
markChosen :: String -> String -> (String -> Boolean) -> Effect Unit
markChosen sel key isOn = qsa sel >>= traverse_ \b -> setClass b "on" <<< isOn =<< getData b key

-- | ダイアログを閉じる操作を付ける: 閉じるボタン (button はそのセレクタ)、背景、Esc。
-- | 始めに 1 回だけ呼ぶ。開くほうは、中身の準備がダイアログごとに違うので、それぞれで書く。
-- | 背景は dlg そのもの、中身は dlg の子なので、押した所が dlg 自身のときだけ閉じる
dismissible :: Element -> String -> Effect Unit
dismissible dlg button = do
  on' button "click" (setHidden dlg true)
  on dlg "click" \e -> when (isSameEl (evTarget e) dlg) (setHidden dlg true)
  -- Esc は、ダイアログの中に入力の位置がなくても届くように window で受ける。
  -- 閉じているときに押されても、隠したものをもう一度隠すだけなので、開いているかは調べなくてよい
  onWindow "keydown" \e -> when (evKey e == "Escape") (setHidden dlg true)

-- | 覚えてある入切 (localStorage のキー key。"1" が入、"0" が切)。まだ何も覚えていなければ initial
-- | (何も覚えていないことと「切」は区別する。初めて開いた人には initial を見せるため)
recall :: String -> Boolean -> Effect Boolean
recall key initial = maybe initial (_ == "1") <<< toMaybe <$> lsGet key

-- | 入切を覚える。保存できない環境 (プライベートブラウズなど) では何も起きず、そのページを開いている間だけ効く
remember :: String -> Boolean -> Effect Unit
remember key value = void (lsSet key (if value then "1" else "0"))

-- | 開閉するボタン: 押すたびに開閉し、状態を key に覚える。show は開閉に合わせて画面を変える処理。
-- | 初めに 1 回、覚えてある状態 (なければ initial) に合わせる。開閉の印の ▸ ▾ は、aria-expanded を見て CSS か show が出す
-- |
-- | 始めに 1 回だけ呼ぶ。key には保存しないまま合わせるので、開いただけでは何も保存されず、
-- | 後から initial を変えれば、まだ押していない人には新しい初期値が効く
foldable :: Element -> String -> Boolean -> (Boolean -> Effect Unit) -> Effect Unit
foldable toggle key initial show = do
  opened <- Ref.new =<< recall key initial
  let
    update = do
      open <- Ref.read opened
      setAttr toggle "aria-expanded" (if open then "true" else "false")
      show open
  update
  on toggle "click" \_ -> do
    Ref.modify_ not opened
    update
    -- 覚えるのは、利用者が押したときだけ
    remember key =<< Ref.read opened

-- | 状態を key に覚えるチェックボックス (見た目は入切のボタン)。show は入切に合わせて画面を変える処理。
-- | 初めに 1 回、覚えてある状態 (なければ initial) に合わせる
-- | (プログラムから setChecked で変えても change は起きないので、初めに合わせるときは保存されない)
rememberedCheck :: Element -> String -> Boolean -> (Boolean -> Effect Unit) -> Effect Unit
rememberedCheck box key initial show = do
  first <- recall key initial
  setChecked box first
  show first
  on box "change" \_ -> do
    checked <- getChecked box
    show checked
    remember key checked

-- | 値を key に覚えるスライダー。apply は値 (文字のまま) に合わせて画面や動作を変える処理で、動かしている間も呼ぶ。
-- | 覚えてある値があれば、初めにそれに合わせる (範囲の外の値は、ブラウザが範囲に収める)。
-- | なければ何も呼ばないので、初めの表示は HTML と CSS に書いたままになる
-- | 開閉や入切と違って値は文字のまま覚えるので、recall と remember は使わない
rememberedSlider :: Element -> String -> (String -> Effect Unit) -> Effect Unit
rememberedSlider el key apply = do
  saved <- toMaybe <$> lsGet key
  saved # traverse_ \v -> do
    setValue el v
    -- 範囲や刻みに合わせて直された後の値を使うために、欄から読み直す
    apply =<< getValue el
  on el "input" \_ -> do
    value <- getValue el
    apply value
    void (lsSet key value)

-- | テスト用: window.FMScore.score で今の値 (楽譜) を見られるようにする
foreign import setScoreGlobal :: forall a. Effect a -> Effect Unit

-- ================================================================== Canvas 2D

-- | canvas の描画コンテキスト。以下は、CanvasRenderingContext2D の同じ機能をそのまま呼ぶ
foreign import data Ctx :: Type
-- | 作っておいた図形 (SVG のパスから作る)
foreign import data Path2D :: Type

-- | canvas の描画コンテキスト
foreign import getContext :: Element -> Effect Ctx
-- | 画面に出さない canvas を作る (裏で描いて写すため)
foreign import newCanvas :: Effect Element
-- | canvas の画素数 (幅、高さ)
foreign import setCanvasSize :: Element -> Int -> Int -> Effect Unit
-- | ここから setLineJoin までは、塗りの色・線の色・太さ・フォント・文字の基準位置・線の端と角の形の設定
foreign import setFill :: Ctx -> String -> Effect Unit
-- | 線の色
foreign import setStroke :: Ctx -> String -> Effect Unit
-- | 線の太さ
foreign import setLineWidth :: Ctx -> Number -> Effect Unit
-- | フォント ("bold 11px sans-serif" など、CSS と同じ書き方)
foreign import setFont :: Ctx -> String -> Effect Unit
-- | 文字の横の基準 ("left"・"center"・"right")
foreign import setTextAlign :: Ctx -> String -> Effect Unit
-- | 文字の縦の基準 ("alphabetic"・"middle" など)
foreign import setTextBaseline :: Ctx -> String -> Effect Unit
-- | 線の端の形 ("butt"・"round" など)
foreign import setLineCap :: Ctx -> String -> Effect Unit
-- | 線の角の形 ("miter"・"round" など)
foreign import setLineJoin :: Ctx -> String -> Effect Unit
-- | 長方形 (x、y、幅、高さ) を塗る・枠を描く・消す
foreign import fillRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
-- | 長方形の枠を描く
foreign import strokeRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
-- | 長方形の中を消して透明にする
foreign import clearRect :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
-- | ここから rectPath までは、これから塗る図形を組み立てる命令
foreign import beginPath :: Ctx -> Effect Unit
-- | 始まりの点まで線を引いて、図形を閉じる
foreign import closePath :: Ctx -> Effect Unit
-- | 線を引かずに、次の始まりの点へ移る
foreign import moveTo :: Ctx -> Number -> Number -> Effect Unit
-- | 直前の点から、ここまで線を引く
foreign import lineTo :: Ctx -> Number -> Number -> Effect Unit
-- | 円弧 (中心 x・y、半径、始めと終わりの角度)
foreign import arc :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
-- | 角を丸める (角の点、次の点、半径)
foreign import arcTo :: Ctx -> Number -> Number -> Number -> Number -> Number -> Effect Unit
-- | 2 次曲線 (制御点、終点)
foreign import quadTo :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
-- | 長方形を図形に加える (x、y、幅、高さ)
foreign import rectPath :: Ctx -> Number -> Number -> Number -> Number -> Effect Unit
-- | 組み立てた図形を塗る
foreign import fill :: Ctx -> Effect Unit
-- | 組み立てた図形の線を引く
foreign import stroke :: Ctx -> Effect Unit
-- | これから描く範囲を、組み立てた図形の中だけにする (save と restore で元に戻す)
foreign import clip :: Ctx -> Effect Unit
-- | 文字を書く (文字、x、y)
foreign import fillText :: Ctx -> String -> Number -> Number -> Effect Unit
-- | 文字の幅 (px)
foreign import measureText :: Ctx -> String -> Effect Number
-- | いまの設定を覚える。restore で戻す
foreign import save :: Ctx -> Effect Unit
-- | save で覚えた設定に戻す
foreign import restore :: Ctx -> Effect Unit
-- | 座標の原点をずらす・拡大する・変換を決め直す
foreign import translate :: Ctx -> Number -> Number -> Effect Unit
-- | 座標を拡大する (横、縦の倍率)
foreign import scale :: Ctx -> Number -> Number -> Effect Unit
-- | 座標の変換を決め直す (a b c d e f。x' = a x + c y + e、y' = b x + d y + f)
foreign import setTransform :: Ctx -> Number -> Number -> Number -> Number -> Number -> Number -> Effect Unit
-- | 別の canvas の内容を写す (左上の位置)
foreign import drawCanvas :: Ctx -> Element -> Number -> Number -> Effect Unit
-- | 作っておいた図形を塗る・線を引く
foreign import fillPath :: Ctx -> Path2D -> Effect Unit
-- | 作っておいた図形の線を引く
foreign import strokePath :: Ctx -> Path2D -> Effect Unit

-- | ファイル選択欄で、ファイルが選ばれたときの処理を付ける。
-- | 同じファイルをもう一度選んでも change が届くように、選ばれるたびに欄を空へ戻しておく
onPickFile :: Element -> (File -> Effect Unit) -> Effect Unit
onPickFile input act = on input "change" \e -> do
  let files = evFiles e
  setValue input ""
  for_ (A.head files) act
