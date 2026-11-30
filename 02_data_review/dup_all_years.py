"""Duplicate candidates across GAIN 2021-2026 (all examples, 2026 included).
usage: python3 dup_all_years.py <scratch dir with history.json, examples.json, items3/>"""
import json, sys, os, re, glob, difflib, unicodedata, collections
S = sys.argv[1]
H = json.load(open(os.path.join(S, 'history.json')))
E = json.load(open(os.path.join(S, 'examples.json')))
def fold(s): return re.sub(r'[^a-z0-9 ]+', ' ', unicodedata.normalize('NFKD', str(s or '')).encode('ascii', 'ignore').decode().lower()).strip()
STOP = set('the of and for in on to a an de la le les des du et en el los las y with by from at as is was are be this that their our data statistics statistical survey national report'.split())
YR = re.compile(r'(?<!\d)(19|20)\d\d(?!\d)')
def toks(s): return {w for w in fold(s).split() if len(w) > 2 and w not in STOP and not YR.fullmatch(w)}
SRC = {'A': 'Survey', 'B': 'Administrative data', 'C': 'Census', 'D': 'Data integration', 'E': 'Non-traditional', 'F': 'Strategy', 'G': 'Guidance/toolkit', 'H': 'Workshop/training', 'X': 'Other'}
recs = []
for h in H:
    src = '; '.join(SRC.get(x.strip(), x.strip()) for x in h['srcs'].split(';') if x.strip()) or h['src'].title()
    recs.append(dict(key='%s-%s' % (h['year'], h['index']), year=h['year'], index=h['index'], pindex2=h['pindex2'], title=h['title'], desc=h['desc'], org=h['org'], country=h['country'],
                     lead=h['lead'], src=src, use=h['use'], recs=h['recs'], phase=(h['phase'] or '').title(), pops=h['pops']))
for e in E:
    recs.append(dict(key='2026-%s' % e['g'], year='2026', index=e['g'], gindex=e['g'], title=e['title'], desc=e['desc'][:400], org=e['org'], country=e['cty'], lead=e['lead'] or e['otype'],
                     src=e['src'], use={'01': 'Yes', '02': 'No', '08': "Don't know"}.get(e['use'], e['use']), recs=e['recs'], phase=e['phase'], pops=e['pop']))
pairs = []
for i in range(len(recs)):
    a = recs[i]; ta = toks(a['title'])
    if not ta: continue
    for j in range(i + 1, len(recs)):
        b = recs[j]
        same_c = fold(a['country']) and fold(a['country']) == fold(b['country'])
        same_o = fold(a['org']) and fold(a['org']) == fold(b['org'])
        if not (same_c or (same_o and not a['country'] and not b['country'])): continue
        tb = toks(b['title'])
        if not tb: continue
        jac = len(ta & tb) / len(ta | tb); ov = len(ta & tb) / min(len(ta), len(tb))
        seq = difflib.SequenceMatcher(None, fold(a['title']), fold(b['title'])).ratio()
        dsim = difflib.SequenceMatcher(None, fold(a['desc'])[:300], fold(b['desc'])[:300]).ratio() if a['desc'] and b['desc'] and len(a['desc']) > 40 and len(b['desc']) > 40 else 0
        score = max(seq, jac, 0.85 * ov if len(ta & tb) >= 3 else 0, dsim if dsim > .8 else 0)
        if score >= 0.72 or (same_o and score >= 0.6):
            tscore = max(seq, jac, 0.85 * ov if len(ta & tb) >= 3 else 0)
            pairs.append((round(score, 2), same_o, a, b, round(tscore, 2), round(dsim, 2)))
# already covered by the 2026 review (2026 dup_example and repeat items)
done = set()
for f in glob.glob(os.path.join(S, 'items3', 'items_*.json')):
    for it in json.load(open(f))['items']:
        if it['kind'] in ('dup_example', 'repeat') and it.get('gindex') is not None:
            done.add('2026-%s' % it['gindex'])
items = []
for score, same_o, a, b, tscore, dsim in sorted(pairs, key=lambda p: (-p[0])):
    if a['year'] > b['year']: a, b = b, a
    same_year = a['year'] == b['year']
    ya = set(YR.findall(a['title'])); yb = set(YR.findall(b['title']))
    yrs_a = set(re.findall(r'(?<!\d)(?:19|20)\d\d(?!\d)', a['title'])); yrs_b = set(re.findall(r'(?<!\d)(?:19|20)\d\d(?!\d)', b['title']))
    new_edition = bool(yrs_a and yrs_b and yrs_a != yrs_b)
    if new_edition:
        verdict, reason = 'include', 'Titles name different years (%s vs %s): separate editions or rounds, which GAIN counts each time%s.' % (', '.join(sorted(yrs_a)), ', '.join(sorted(yrs_b)), ' (both reported in GAIN %s)' % a['year'] if same_year else '')
    elif same_year and tscore < 0.72:
        verdict, reason = 'lean include', 'Both in GAIN %s from %s with near-identical descriptions (%d%%) but different titles: probably separate outputs from one source, not a double entry.' % (a['year'], 'the same organisation' if same_o else 'the same country', dsim * 100)
    elif same_year:
        verdict, reason = ('exclude' if score >= .85 else 'lean exclude'), 'Both in GAIN %s from %s; titles %d%% alike: likely the same example entered twice. Keep one.' % (a['year'], 'the same organisation' if same_o else 'the same country', score * 100)
    else:
        verdict, reason = ('lean exclude' if score >= .9 and same_o else 'lean include'), 'Reported in GAIN %s and again in %s, titles %d%% alike%s. Check whether %s brought new work.' % (a['year'], b['year'], score * 100, ', same organisation' if same_o else '', b['year'])
    cid = 'dupall-%s-%s' % (a['key'], b['key'])
    card = lambda r: dict(year=r['year'], title=r['title'], org=r['org'], country=r['country'], lead=r['lead'], src=r['src'], use=r['use'], recs=r['recs'], phase=r['phase'], pops=r['pops'], desc=r['desc'],
                         gindex=r.get('gindex'), pindex2=r.get('pindex2'), index=r['index'])
    items.append(dict(id=cid, kind='dup_all', ref='GAIN %s #%s vs GAIN %s #%s' % (a['year'], a['index'], b['year'], b['index']), reason='same year' if same_year else 'across years',
                      reason_label='Within GAIN %s' % a['year'] if same_year else 'GAIN %s and %s' % (a['year'], b['year']), proposal='Exclude' if verdict == 'exclude' else 'Check',
                      why=reason, org=b['org'], country=b['country'], title=b['title'], other_title=a['title'], other_org=a['org'], detail=card(b), other=card(a), score=score,
                      in_2026_review=(b['key'] in done or a['key'] in done), years=[a['year'], b['year']],
                      assess=dict(verdict=verdict, reason=reason), decision=None, by='Claude (all-years scan, 29 Nov)'))
out = os.path.join(S, 'dupall'); os.makedirs(out, exist_ok=True)
for f in glob.glob(out + '/*.json'): os.remove(f)
chunk, n, size = [], 0, 0
def flush():
    global chunk, n, size
    if chunk: n += 1; json.dump({'items': chunk}, open('%s/dupall_%d.json' % (out, n), 'w'), ensure_ascii=False); chunk, size = [], 0
for it in items:
    s = len(json.dumps(it, ensure_ascii=False))
    if size + s > 28000: flush()
    chunk.append(it); size += s
flush()
print('pairs', len(items), 'docs', n)
print(collections.Counter((('same' if it['reason'] == 'same year' else 'cross'), it['assess']['verdict']) for it in items))
print(collections.Counter(tuple(it['years']) for it in items).most_common(12))
for it in items[:25]: print(it['score'], it['reason_label'], '|', it['other_title'][:45], '<>', it['title'][:45], '|', it['assess']['verdict'])
