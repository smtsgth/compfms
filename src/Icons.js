// アイコンの図形と対応表 (src/Icons.json)。tools/gen_data.mjs がまとめたものを、ビルドのときに取り込む
import data from '../icons-data.js';

export const iconData = data;

const paths = new Map();
// SVG パス d の Path2D (キャンバスに描く経路)。同じ d は 1 回だけ作って使い回す
export const cachedPath = (d) => {
  if (!paths.has(d)) paths.set(d, new Path2D(d));
  return paths.get(d);
};
