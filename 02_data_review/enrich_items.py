"""Enrich the GAIN 2026 review items: full details, side-by-side comparison, and precedents from GAIN 2021-2025.
usage: python3 enrich_items.py <scratch dir with items_*.json, examples.json, history.json> <duplicate check xlsx> <out dir>
Threshold calls are softened (Exclude -> Check) when similar work was counted in an earlier GAIN round."""
import json, sys, os, re, glob, difflib, unicodedata, collections, openpyxl

S, dup_xlsx, out = sys.argv[1:4]
items = [it for f in sorted(glob.glob(os.path.join(S, 'items_*.json'))) for it in json.load(open(f))['items']]
EX = {e['g']: e for e in json.load(open(os.path.join(S, 'examples.json')))}
H = json.load(open(os.path.join(S, 'history.json')))
SRC = {'A': 'Survey', 'B': 'Administrative data', 'C': 'Census', 'D': 'Data integration', 'E': 'Non-traditional', 'F': 'Strategy', 'G': 'Guidance/toolkit', 'H': 'Workshop/training', 'X': 'Other'}
for h in H:
    h['src'] = '; '.join(SRC.get(x.strip(), x.strip()) for x in h['srcs'].split(';') if x.strip()) or h['src'].title()

def fold(s):
    return re.sub(r'[^a-z0-9 ]+', ' ', unicodedata.normalize('NFKD', str(s or '')).encode('ascii', 'ignore').decode().lower()).strip()
STOP = set('the of and for in on to a an de la le les des du et en el los las y with by from at as is was are be this that their our 2021 2022 2023 2024 2025 2026 2027 data statistics statistical survey national report'.split())
def toks(s):
    return {w for w in fold(s).split() if len(w) > 3 and w not in STOP}
def sim(a, b):
    ta, tb = toks(a), toks(b)
    return len(ta & tb) / max(1, min(len(ta), len(tb))) if ta and tb else 0

# kinds of work, to find earlier examples of the same kind
CATS = [
    ('needs assessment', r'\bmsna\b|multi.?sector(al)? needs|needs assessment|vulnerability assessment|rapid (needs |vulnerability )?assessment|whole of \w+ assessment'),
    ('protection or return monitoring', r'protection monitoring|post.?return monitoring|reintegration monitoring|protection survey|border monitoring|return monitoring'),
    ('intention survey', r'intentions? survey|return intention'),
    ('registration or enrolment', r'\bregistration\b|\benrol|case management'),
    ('programme evaluation', r'impact evaluation|\bevaluation\b|baseline|endline|programmatic survey|programme survey'),
    ('assistance or service delivery', r'cash (assistance|transfer|support)|multi.?purpose cash|\bgbv\b|gender.based violence|\bfgm\b|childcare|\beore\b|explosive|livelihood|vocational|skills development|life.?s?a?ving|safe house|voluntary repatriation|deported'),
    ('policy or planning framework', r'cooperation framework|\bunsdcf\b|common country analysis|\bmigration policy\b|road ?map|governance'),
    ('research or conference', r'working paper|\bresearch\b|conference|academic|private sector'),
    ('training or workshop', r'\btraining\b|workshop|\bcourse\b|webinar'),
    ('labour or general migration', r'labou?r migration|labou?r market information|passenger|border crossing|foreign offenders|non.custodial'),
    ('gender statistics', r'\bgender\b'),
]
def cats(text):
    t = fold(text)
    return [c for c, rx in CATS if re.search(rx, t)]

def hist_card(h, why, score=None):
    return dict(year=h['year'], title=h['title'], org=h['org'], country=h['country'], lead=h['lead'], src=h['src'], use=h['use'], recs=h['recs'],
                phase=h['phase'].title(), pops=h['pops'], desc=h['desc'], why=why, score=round(score, 2) if score is not None else None)
def ex_card(e):
    if not e: return None
    return dict(year='2026', title=e['title'], org=e['org'], country=e['cty'], lead=e['lead'] or e['otype'], otype=e['otype'], level=e['lev'], start=e['start'], end=e['end'],
                phase=e['phase'], pops=e['pop'], src=e['src'], src2=e['src2'], use={'01': 'Yes', '02': 'No', '08': "Don't know"}.get(e['use'], e['use']), recs=e['recs'],
                desc=e['desc'], partners=e['partners'], public=e['public'], link=e['link'] if e['link'].startswith('https://') else '', gindex=e['g'])

def precedents(e):
    text = e['title'] + ' ' + e['desc']
    my = set(cats(text)); org = fold(e['org'])
    same_org = [h for h in H if org and fold(h['org']) == org]
    same_kind = [(h, max((sim(text, h['title'] + ' ' + h['desc']),), default=0)) for h in H if my & set(cats(h['title'] + ' ' + h['desc']))]
    same_kind.sort(key=lambda x: -x[1])
    close = sorted(((h, sim(e['title'], h['title'])) for h in H), key=lambda x: -x[1])[:3]
    cards, seen = [], set()
    for h, s in same_kind[:4]:
        k = (h['year'], h['index'])
        if k in seen: continue
        seen.add(k); cards.append(hist_card(h, 'Same kind of work (' + ', '.join(sorted(my & set(cats(h['title'] + ' ' + h['desc'])))) + '), counted in GAIN ' + h['year'], s))
    for h in [h for h in same_org if fold(h['country']) == fold(e['cty'])][:2]:
        k = (h['year'], h['index'])
        if k not in seen: seen.add(k); cards.append(hist_card(h, 'Same organisation and country, counted in GAIN ' + h['year']))
    for h, s in close:
        k = (h['year'], h['index'])
        if s >= 0.5 and k not in seen:
            seen.add(k); cards.append(hist_card(h, 'Similar title, counted in GAIN ' + h['year'], s))
    years = sorted({c['year'] for c, s in same_kind})
    close_kind = sum(1 for h, s in same_kind if s >= 0.2)
    return cards[:6], sorted(my), len(same_kind), years, close_kind

# the kept form for each duplicate-form cluster
wb = openpyxl.load_workbook(dup_xlsx, data_only=True)
subs = [dict(zip([str(c.value) for c in wb['Submissions'][1]], r)) for r in wb['Submissions'].iter_rows(min_row=2, values_only=True)]
by_cluster = collections.defaultdict(list)
for s_ in subs:
    if s_.get('cluster'): by_cluster[s_['cluster']].append(s_)
def form_card(s_):
    return dict(year='2026', title='Form submitted ' + str(s_['time']), org=s_['org'] or '', country=s_['country'] or '', person=s_['person'] or '',
                examples=s_['n'], future=s_['future'] or '', any=s_['any'] or '', index=s_['index'], action=s_['action'])

softened = 0
for it in items:
    k = it['kind']
    if k == 'threshold':
        e = EX.get(it['gindex'])
        it['detail'] = ex_card(e)
        cards, my, n_kind, years, close_kind = precedents(e)
        it['precedents'] = cards; it['kinds'] = my
        it['precedent_note'] = ('%d earlier GAIN example%s of the same kind (%s)' % (n_kind, '' if n_kind == 1 else 's', ', '.join(years))) if n_kind else 'No earlier GAIN example of this kind'
        it['first_pass'] = it['proposal']
        if it['proposal'] == 'Exclude' and it['reason'] not in ('T7',) and (close_kind >= 1 or n_kind >= 3):
            it['proposal'] = 'Check'; softened += 1
            it['why'] = it['why'] + '. Softened to Check: ' + it['precedent_note'] 
    elif k == 'dup_example':
        it['detail'] = ex_card(EX.get(it['gindex'])); it['other'] = ex_card(EX.get(it['other'] if it['other'] != it['gindex'] else None))
        if it['other'] is None or it['other'].get('gindex') == it['gindex']:
            a, b = [int(x) for x in it['ref'].split()[-3::2]]
            other = b if it['gindex'] == a else a
            it['other'] = ex_card(EX.get(other))
    elif k == 'repeat':
        e = EX.get(it['gindex']); it['detail'] = ex_card(e)
        m = re.search(r'GAIN (20\d\d) ex\d+: (.+)$', it.get('why', ''))
        best = None
        if m:
            yr, t = m.group(1), m.group(2)
            cand = [h for h in H if h['year'] == yr]
            best = max(cand, key=lambda h: difflib.SequenceMatcher(None, fold(h['title']), fold(t)).ratio(), default=None)
        if not best and e:
            best = max(H, key=lambda h: sim(e['title'], h['title']) + (0.3 if fold(h['org']) == fold(e['org']) else 0))
        it['other'] = hist_card(best, 'Earlier example it may repeat (GAIN ' + best['year'] + ')') if best else None
    elif k == 'dup_submission':
        mine = next((s_ for s_ in subs if s_.get('index') == it.get('index')), None)
        it['detail'] = form_card(mine) if mine else None
        keep = [s_ for s_ in by_cluster.get(it.get('cluster'), []) if s_.get('index') != it.get('index')]
        it['others'] = [form_card(s_) for s_ in keep]

os.makedirs(out, exist_ok=True)
for f in glob.glob(os.path.join(out, 'items_*.json')): os.remove(f)
chunk, n, size = [], 0, 0
def flush():
    global chunk, n, size
    if chunk:
        n += 1; json.dump({'items': chunk}, open(os.path.join(out, 'items_%d.json' % n), 'w'), ensure_ascii=False); chunk, size = [], 0
for it in items:
    s_ = len(json.dumps(it, ensure_ascii=False))
    if size + s_ > 28000: flush()
    chunk.append(it); size += s_
flush()
json.dump({'n': n, 'built_at': '2026-11-29', 'note': 'Threshold calls checked against GAIN 2021-2025 precedents'}, open(os.path.join(out, 'meta.json'), 'w'))
print('docs', n, 'softened', softened, collections.Counter((i['kind'], i['proposal']) for i in items))
