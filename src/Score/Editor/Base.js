import data from '../glyphs.txt';

// 楽譜の記号用フォント (Bravura の一部。base64 の WOFF をビルド時に埋め込む。PDF にも同じフォントを入れるので (Print.js)、ブラウザの機能だけで中身を取り出せる WOFF にしている)。読み込めたら onLoaded を呼ぶ
export const loadGlyphFontImpl = (onLoaded) => () => {
  if (typeof FontFace === 'undefined') return;
  const face = new FontFace('ScoreGlyphs', `url(data:font/woff;base64,${data})`);
  face.load().then(() => { document.fonts.add(face); onLoaded(); }, () => {});
};
