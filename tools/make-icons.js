/*
 * make-icons.js — ファビコンの PNG を作る (開発用)
 *
 *   node tools/make-icons.js
 *
 * icons/favicon.svg を縮小して、icons/favicon-16.png, icons/favicon-32.png, icons/apple-touch-icon.png (180px) を作る。
 * 縮小には Playwright (Chromium) を使う。favicon.svg を直したら、この手順で作り直す。
 * (楽器のアイコンは src/Icons.json の図形をアプリが描くので、画像ファイルは要らない)
 */
const fs = require('fs');
const path = require('path');
const { chromium } = require('playwright');

// リポジトリの直下 (このファイルは tools/ にある)
const ROOT = path.join(__dirname, '..');

(async () => {
  // 画面なしの Chromium を起動し、空のページで描く
  const browser = await chromium.launch();
  const page = await browser.newPage();

  // ファビコン: SVG を各サイズの PNG に (16・32px はブラウザのタブ用、180px は iOS のホーム画面用)
  const fav = fs.readFileSync(path.join(ROOT, 'icons', 'favicon.svg'), 'utf8');
  for (const [name, s] of [['favicon-16.png', 16], ['favicon-32.png', 32], ['apple-touch-icon.png', 180]]) {
    const b64 = await page.evaluate(async ({ fav, s, name }) => {
      // SVG を画像として読み込み、キャンバスに縮小して描く
      const img = new Image();
      img.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(fav);
      await img.decode();
      const cv = document.createElement('canvas');
      cv.width = cv.height = s;
      const c = cv.getContext('2d');
      if (name.startsWith('apple')) { c.fillStyle = '#0d9488'; c.fillRect(0, 0, s, s); } // iOS は角を自分で丸める
      c.drawImage(img, 0, 0, s, s);
      // PNG にして base64 の部分だけ返す ("data:image/png;base64," を除く)
      return cv.toDataURL('image/png').split(',')[1];
    }, { fav, s, name });
    fs.writeFileSync(path.join(ROOT, 'icons', name), Buffer.from(b64, 'base64'));
  }
  await browser.close();
})();
