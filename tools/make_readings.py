#!/usr/bin/env python3
"""songs/index.json の曲に、曲名の読み (ひらがな。"reading") と作曲者 ("composer") を書き足す。

使い方 (リポジトリのルートで):
  python3 tools/make_readings.py          読みか作曲者のない曲にだけ書き足す (曲を足したら実行する)
  python3 tools/make_readings.py --check  何も書かずに、漢字の残った読みと、表から作った読みとの違いを出す

すでにある読みと作曲者は書き換えない。言葉の表だけでは決まらない読み (副題や別名を足したもの) を手で直してあるため。
作り直したい曲は、その曲の "reading" を消してから実行する。漢字の読みが表にないときは、書かずにその曲を知らせて
終わるので、tools/data/readings.json に言葉を足して実行し直す。
表は tools/data/ にある: readings.json (言葉の読み)、composers.json (作曲者名の読み)。
内蔵曲の読みと作曲者は src/Songs/index.json に直接書く (このスクリプトでは扱わない)。"""
import json, os, re, sys
DATA = os.path.join(os.path.dirname(os.path.abspath(__file__)), 'data')
# tools/data/ の表を読む
def table(name): return json.load(open(os.path.join(DATA, name), encoding='utf8'))

READINGS = table('readings.json')
# 長い言葉から順に置き換える (短い言葉が、長い言葉の一部を先に置き換えないように)
def longest_first(words): return sorted(words.items(), key=lambda w: -len(w[0]))
GERMAN = longest_first(READINGS['german']) # オルガンのコラールなどの、ドイツ語の曲名の発音
WORDS = longest_first(READINGS['words']) # そのほかの言葉
COMPOSERS = table('composers.json')
BY_LENGTH = sorted(COMPOSERS, key=len, reverse=True) # 「J. シュトラウス II」を「J. シュトラウス I」より先に調べる
ORIGINAL = 'オリジナル・テスト' # このアプリ用のオリジナル曲

# かたかなをひらがなにする。ヴ は、検索で打ちやすいように ば行にする
def hira(s):
    s = ''.join(chr(ord(c) - 0x60) if 'ァ' <= c <= 'ヶ' else c for c in s)
    for a, b in (('う゛', 'ゔ'), ('ゔぁ', 'ば'), ('ゔぃ', 'び'), ('ゔぇ', 'べ'), ('ゔぉ', 'ぼ'), ('ゔ', 'ぶ')):
        s = s.replace(a, b)
    return s

# songs/ の曲は、グループ名 (group) の先頭が作曲者名になっている。表にない作曲者は「その他」
def composer_of_lib(group):
    return next((c for c in BY_LENGTH if group.startswith(c)), 'その他')

# 調の名前: 嬰ヘ短調 → えいへたんちょう
def key_reading(m):
    return {'変': 'へん', '嬰': 'えい'}.get(m[1], '') + hira(m[2]) + {'長': 'ちょうちょう', '短': 'たんちょう'}[m[3]]

# 読みに残っていてはいけない文字
KANJI = re.compile('[一-龠々]')

# 曲名から読みを作る。表の言葉を順に置き換えて、最後に作曲者の読みを足す
def lib_reading(group, name):
    # 曲名の後ろの (作曲者) は、下で作曲者の読みを足すので除く
    r = re.sub(r' \((%s)\)$' % '|'.join(map(re.escape, BY_LENGTH)), '', name)
    for k, v in GERMAN: r = r.replace(k, v)
    r = re.sub('([変嬰]?)([イロハニホヘト])([長短])調', key_reading, r)
    for k, v in WORDS: r = r.replace(k, v)
    r = re.sub(r'\bBWV\b', 'bwv', r)
    r = re.sub(r' +', ' ', re.sub('[「」・、]', ' ', r)).replace('( ', '(').replace(' )', ')').strip()
    comp = COMPOSERS.get(composer_of_lib(group), {}).get('reading', '')
    return hira(r + (' ' + comp if comp else ''))

# 一覧の曲に読みを付けて書き直す (check なら書かずに、付く読みを表示するだけ)
def main(check):
    idx = json.load(open('songs/index.json'))
    if check:
        plain = lambda s: re.sub(r'[ 「」・、()]', '', s) # 空白や記号だけの違いは出さない
        # 今の読みと、表から作り直した読みを比べて、違うものを出すだけ (書き換えない)
        for e in idx:
            if e['composer'] == ORIGINAL: continue # tools/compose_acid_jazz.mjs が書いた読み
            made = lib_reading(e['group'], e['name'])
            if KANJI.search(e.get('reading', '')): print('漢字が残っている:', e['name'], '|', e['reading'])
            if plain(e.get('reading', '')) != plain(made): print('表から作った読みと違う:', e['name'], '|', e.get('reading'), '|', made)
        return
    # 読みか作曲者のない曲にだけ書き足す (手で直した読みは変えない)。unknown は、読みに漢字が残った曲
    added, unknown = 0, []
    for e in idx:
        if e.get('reading') and e.get('composer'): continue
        added += 1
        if not e.get('composer'): e['composer'] = composer_of_lib(e['group'])
        if not e.get('reading'):
            e['reading'] = lib_reading(e['group'], e['name'])
            if KANJI.search(e['reading']): unknown.append(e)
        print(e['composer'], '|', e['name'], '|', e['reading'])
    # 1 曲でも読めない言葉があれば、一覧は書き換えずに終わる
    if unknown:
        sys.exit('漢字の読みが表にない曲があるので、書かずに終わります。言葉を足してください:\n' + '\n'.join(f"{e['name']} | {e['reading']}" for e in unknown))
    if added: open('songs/index.json', 'w').write(json.dumps(idx, separators=(',', ':'), ensure_ascii=False))
    print(f'{len(idx)} 曲のうち {added} 曲に書き足しました')

if __name__ == '__main__':
    main('--check' in sys.argv[1:])
