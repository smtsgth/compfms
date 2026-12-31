#!/usr/bin/env python3
"""songs/ の曲の出典を集めて、CREDITS.md と画面の「曲の出典」ダイアログの曲数を作り直す。

出典は各 MML の先頭コメント「(… より)」から判定する (midi_to_mml.mjs の --credit が書く)。
midi_to_mml.mjs の最後に自動で呼ばれる。手で実行するには: python3 tools/make_credits.py
出典と作曲者の表は tools/data/sources.json と composers.json にある。新しい出典・作曲者の曲を足したら、そこに書き足す。
"""
import collections, json, os, re, sys

root = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
songs = os.path.join(root, 'songs')
index = json.load(open(os.path.join(songs, 'index.json'), encoding='utf8'))
# このアプリ用に作ったオリジナル曲 (tools/compose_acid_jazz.mjs が書く) は、外部の出典の集計に入れない
originals = [e for e in index if e['composer'] == 'オリジナル・テスト']
index = [e for e in index if e['composer'] != 'オリジナル・テスト']

# tools/data/ の表を読む
def table(name): return json.load(open(os.path.join(root, 'tools', 'data', name), encoding='utf8'))
# 出典名 → (見出し, 説明, リンク, 権利)。出典名の最初の言葉 (空白の前まで) を、MML の先頭コメントから探す
SOURCES = {k: (s['title'], s['content'], s['url'], s['rights']) for k, s in table('sources.json').items()}
# 作曲者の正式名称 (曲選択画面の作曲者名 → 日本語の正式名, 原語, 生没年)。原語名は、典拠と書き方の違う人だけ "credit" に書いてある
COMPOSERS = {c: (v['formal'], v.get('credit', v['english']), v['years']) for c, v in table('composers.json').items() if 'formal' in v}
# CREDITS.md の見出しに書く作曲者名: 正式名 (原語名, 生没年)
def formal(c):
    j, o, y = COMPOSERS.get(c, (c, '', ''))
    return f'{j} ({o}, {y})' if o else j

# 曲の出典名 (SOURCES のキー)。先頭コメントに「(… より)」がなければ「不明」
def source_of(e):
    text = open(os.path.join(songs, e['file']), encoding='utf8').read()
    m = re.search(r'\(([^()]*?)\s*より\)', text)
    if m:
        for k in SOURCES:
            if k.split(' ')[0] in m.group(1):
                return k
        return m.group(1)
    return '不明'

# 集計: groups (出典, グループ) → 曲、comp_counts 作曲者 → 曲数、group_comp グループ → 作曲者、counts 出典 → 曲数
groups = collections.defaultdict(list)
comp_counts = collections.Counter()
group_comp = {}
counts = collections.Counter()
for e in index:
    s = source_of(e)
    counts[s] += 1
    groups[(s, e['group'])].append(e)
    comp_counts[e['composer']] += 1
    group_comp[e['group']] = e['composer']

# CREDITS.md の行 (o) を、上から順に組み立てる: 前書き、出典の表、作曲者の表、曲ごとの一覧
o = ['# 外部から取り込んだ曲の出典\n',
     f'`songs/` の外部から取り込んだ曲 (全 {len(index)} 曲) の出典と権利についての一覧です。'
     'このファイルは `tools/make_credits.py` が作ります (手で直さないでください)。\n',
     'いずれも元のデータを MML に変換したもので、読みやすくするための手直し (小節の頭の揃え直し、細かいテンポ変更の整理など) を含む曲があります。\n',
     '## 出典\n', '| 出典 | 曲数 | 内容 | ライセンス・権利 |', '|---|---|---|---|']
for k, (title, desc, url, rights) in SOURCES.items():
    o.append(f'| {("[" + title + "](" + url + ")") if url else title} | {counts[k]} | {desc} | {rights} |')
# SOURCES にない出典 (新しく取り込んだ曲など) も、抜け落ちないように「要確認」で載せる
for k in counts:
    if k not in SOURCES:
        o.append(f'| {k} | {counts[k]} | | (要確認) |')
o += [f'| 本アプリのオリジナル曲 (songs/) | {len(originals)} | `songs/aj-*.mml` の acid jazz (`tools/compose_acid_jazz.mjs` で作曲) | このプロジェクトで作ったオリジナル曲 |',
      '| 本アプリ内蔵曲 | | `src/Songs/` の内蔵曲 | このプロジェクトで作ったオリジナル曲と、音色の確認用の曲 (全 128 音色めぐりなど) |\n',
      '## 作曲者\n', '原語名と生没年は米国議会図書館 (Library of Congress) の典拠データ (id.loc.gov) と照合済み (ハイドンは同データでは Joseph Haydn、本表は通称の Franz Joseph Haydn。宮城道雄は日本語版ウィキペディア、パッヘルベルは Mutopia Project の表記、ペツォールトは VIAF、ピアポントは IMSLP で確認)。生没年は Mutopia Project の作曲者表記とも一致する。日本語表記は本プロジェクトでの表記。\n', '| 作曲者 | 正式名称 | 生没年 | 曲数 |', '|---|---|---|---|']
# 作曲者は生没年の順。年の分からない人は最後にする
def by_year(c):
    return COMPOSERS.get(c, ('', '', '9999'))[2]
for c, n in sorted(comp_counts.items(), key=lambda kv: by_year(kv[0])):
    j, orig, y = COMPOSERS.get(c, (c, '', ''))
    o.append(f'| {c} | {j}' + (f' ({orig})' if orig else '') + f' | {y} | {n} |')
o += ['', '## 曲ごとの一覧\n']
# 見出しと、その組の曲 (es) の表を書く
def song_table(title, es):
    o.append(f'### {title} ({len(es)} 曲)\n')
    o.append('| 曲名 | ファイル |\n|---|---|')
    o.extend(f"| {e['name']} | `songs/{e['file']}` |" for e in es)
    o.append('')
# 外部の曲を出典・グループの順に、その後にオリジナル曲を、一覧での順のまま
for (s, g), es in sorted(groups.items()):
    song_table(f'{g} — {formal(group_comp[g])} / {s}', es)
for g in dict.fromkeys(e['group'] for e in originals):
    song_table(f'{g} — 本アプリのオリジナル曲', [e for e in originals if e['group'] == g])
open(os.path.join(root, 'CREDITS.md'), 'w', encoding='utf8').write('\n'.join(o))

# 画面のダイアログ (index.html の目印の間)
# h は HTML の行。曲のない出典は載せない
h = []
for k, (title, desc, url, rights) in SOURCES.items():
    if counts[k]:
        h.append(f'        <h3>{title} ({counts[k]} 曲)</h3>\n'
                 f'        <p>{desc}。{('<a href="' + url + '" target="_blank" rel="noopener">' + title + '</a>') if url else title} の楽譜データから変換しました。{rights.replace("`", "")}。</p>')
for k in counts:
    if k not in SOURCES:
        h.append(f'        <h3>{k} ({counts[k]} 曲)</h3>\n        <p>出典の権利を要確認。</p>')
# CREDITS.html は、GitHub Pages が CREDITS.md から作るページ。リポジトリの名前が変わっても直さずに済むように、相対の位置で書く
names = '、'.join(COMPOSERS.get(c, (c,))[0] for c in sorted(comp_counts, key=by_year))
h.append(f'        <h3>作曲者</h3>\n        <p>{names}。(正式名称・生没年は <a href="CREDITS.html" target="_blank" rel="noopener">出典の一覧</a>)</p>')
if originals:
    h.append(f'        <h3>本アプリのオリジナル曲 ({len(originals)} 曲)</h3>\n'
             '        <p>曲の一覧の「Acid Jazz」の曲は、このアプリ用に作ったオリジナル曲です (外部の曲の取り込みではありません)。</p>')
# 目印の間だけを入れ替える。置き換える文字列の中の逆スラッシュが特別扱いされないように、関数で渡す。変わらなければ書かない
block = '<!--credits:start-->\n' + '\n'.join(h) + '\n        <!--credits:end-->'
p = os.path.join(root, 'index.html')
html = open(p, encoding='utf8').read()
new = re.sub(r'<!--credits:start-->.*?<!--credits:end-->', lambda _: block, html, flags=re.S)
if new != html:
    open(p, 'w', encoding='utf8').write(new)
print('credits', dict(counts), 'originals', len(originals))
