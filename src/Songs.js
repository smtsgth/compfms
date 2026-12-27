// 内蔵のサンプル曲と、曲名を直した曲の表。tools/gen_data.mjs が、src/Songs/ の一覧と .mml、
// renamed.json をまとめたものを、ビルドのときに取り込む
import songs from '../builtin-songs.js';
import renamed from '../renamed-songs.js';

export const builtin = songs;
export const renamedSongs = renamed;
