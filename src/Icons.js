// アイコンの図形と対応表 (src/Icons.json)。tools/gen_data.mjs がまとめたものを、ビルドのときに取り込む
import data from '../icons-data.js';

export const iconData = data;

// アイコンの絵の範囲 (SVG の getBBox) と Path2D の保存。同じ絵を何度も測る・作ることを避ける
const boxes = new Map();
const paths = new Map();
let probe = null;
// SVG パス d の範囲 (x, y, 幅, 高さ)。画面に出さない小さな SVG に d を入れて測る。測れなければ 48×48 (枠全体) として扱う
export const pathBBox = (d) => {
  if (boxes.has(d)) return boxes.get(d);
  let r = { x: 0, y: 0, width: 48, height: 48 };
  try {
    if (!probe) {
      probe = document.createElementNS('http://www.w3.org/2000/svg', 'svg');
      probe.setAttribute('style', 'position:absolute;left:-9999px;top:0;width:24px;height:24px;visibility:hidden');
      probe.innerHTML = '<path/>';
      document.body.appendChild(probe);
    }
    probe.firstChild.setAttribute('d', d);
    const b = probe.firstChild.getBBox();
    r = { x: b.x, y: b.y, width: b.width, height: b.height };
  } catch (e) { /* 測れないときは枠全体のまま */ }
  boxes.set(d, r);
  return r;
};
// SVG パス d の Path2D (キャンバスに描く経路)。同じ d は 1 回だけ作って使い回す
export const cachedPath = (d) => {
  if (!paths.has(d)) paths.set(d, new Path2D(d));
  return paths.get(d);
};
