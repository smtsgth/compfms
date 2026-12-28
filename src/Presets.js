// プリセット音色 (src/Presets.json)・アルゴリズム (src/Algorithms.json)・楽器の対応表 (src/Instruments.json)・
// 音色の値の範囲 (src/Params.json)・PC キーの割り当て (src/Keys.json)。
// tools/gen_data.mjs が確かめてまとめたものを、ビルドのときに取り込む
import algorithmTable from '../algorithms-data.js';
import instrumentTables from '../instruments-data.js';
import keys from '../keys-data.js';
import params from '../params-data.js';
import patches from '../presets-data.js';

export const algorithms = algorithmTable;
export const keyLayout = keys;
export const paramRanges = params;
export const presetBank = patches;
export const instruments = instrumentTables;
