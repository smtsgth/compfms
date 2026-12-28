// プリセット音色 (src/Presets.json)・アルゴリズム (src/Algorithms.json)・楽器の対応表 (src/Instruments.json)。
// tools/gen_data.mjs が確かめてまとめたものを、ビルドのときに取り込む
import algorithmTable from '../algorithms-data.js';
import instrumentTables from '../instruments-data.js';
import patches from '../presets-data.js';

export const algorithms = algorithmTable;
export const presetBank = patches;
export const instruments = instrumentTables;
