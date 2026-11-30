"""Enrich the Data review's duplicate, repeat and form cards: both sides with year, organisation, focal point and English text.

usage: python3 build_dup_enrich.py <dump dir with cleaning/*.json> <analysis-ready folder> <translations csv or -> <out dir>
Writes <out dir>/x_1.json, x_2.json ... ({"items": {id: {"sides": [...]}}}) small enough for the portal's database,
and <out dir>/to_translate.json: texts on either side that look non-English and have no English yet.
Focal points are personal data: they go only to the portal's private database, never to a public file.
"""
import csv, glob, json, os, re, sys
import openpyxl

dump, folder, tr_csv, out = sys.argv[1:5]
card_tr = json.load(open(sys.argv[5], encoding='utf-8')) if len(sys.argv) > 5 and os.path.exists(sys.argv[5]) else {}   # hand translations of card titles/descriptions
os.makedirs(out, exist_ok=True)


def load(name):
    ws = openpyxl.load_workbook(os.path.join(folder, name), read_only=True).worksheets[0]; ws.reset_dimensions()
    rows = list(ws.iter_rows(values_only=True)); h = [str(c) for c in rows[0]]
    return [dict(zip(h, list(r) + [None] * (len(h) - len(r)))) for r in rows[1:]]


def i(v):
    try: return int(float(v))
    except Exception: return None


def s(v): return '' if v is None else str(v).strip()


main = load('analysis_ready_main_roster.xlsx'); grp = load('analysis_ready_group_roster.xlsx')
main_by = {i(r['pindex2']): r for r in main}
main26 = {i(r['index']): r for r in main if i(r['year']) == 2026}
grp_by = {(i(r['year']), i(r['index'])): r for r in grp}
grp_title = {}
for r in grp: grp_title.setdefault((i(r['year']), s(r.get('PRO02A')).lower()[:60]), r)
trans = {}
if tr_csv != '-' and os.path.exists(tr_csv):
    for r in csv.DictReader(open(tr_csv, encoding='utf-8-sig')): trans[(i(r['pindex2']), i(r['index']))] = r


def lang(t):
    t = s(t)
    if not t: return ''
    if re.search('[؀-ۿ]', t): return 'ar'
    if re.search('[Ѐ-ӿ]', t): return 'ru'
    w = set(re.findall(r"[a-záéíóúñçèàêôûœ']+", t.lower()))
    sc = {'en': len(w & {'the', 'and', 'of', 'to', 'is', 'in', 'for', 'with', 'on', 'data', 'this', 'survey', 'refugees'}),
          'fr': len(w & {'le', 'la', 'les', 'des', 'et', 'du', 'une', 'est', 'pour', 'dans', 'sur', 'données', 'réfugiés', 'enquête'}),
          'es': len(w & {'el', 'la', 'los', 'las', 'de', 'y', 'en', 'para', 'con', 'una', 'datos', 'del', 'por', 'encuesta', 'refugiados'})}
    best = max(sc, key=sc.get)
    return best if sc[best] > 0 else '?'


def focal(m):
    if not m: return None
    name = s(m.get('NameFOC01')) or (s(m.get('FOC01A')) + ' ' + s(m.get('FOC01B'))).strip()
    return {'name': name, 'position': s(m.get('FOC02'))[:120], 'email': s(m.get('FOC03A')), 'org': s(m.get('morganization'))}


def side_from_group(r, fallback):
    if r is None:
        return {'year': s(fallback.get('year')), 'org': s(fallback.get('org')), 'title': s(fallback.get('title')), 'desc': s(fallback.get('desc'))[:600], 'focal': None, 'found': False}
    y = i(r['year']); t = trans.get((i(r['pindex2']), i(r['index']))) if y == 2026 else None
    SRC = [('A', 'Survey'), ('B', 'Administrative data'), ('C', 'Census'), ('D', 'Data integration'), ('E', 'Non-traditional'), ('F', 'Strategy'), ('G', 'Guidance/toolkit'), ('H', 'Workshop/training'), ('X', 'Other')]
    yrv = lambda v: '' if i(v) is None else ('open-ended' if i(v) >= 9998 else str(i(v)))
    LEAD = {1: 'Country-led', 2: 'Institution-led', 3: 'CSO-led or other'}; LEVEL = {1: 'Global', 2: 'Regional', 3: 'Country', 8: "Don't know"}
    USE = {1: 'Yes', 2: 'No', 8: "Don't know", 9: 'No response'}
    srcs = [lab for k, lab in SRC if i(r.get('PRO08B.' + k)) == 1]
    d = {'year': str(y), 'index': i(r['index']), 'org': s(r.get('morganization')), 'country': s(r.get('mcountry')),
         'title': s(r.get('PRO02A')), 'desc': (s(r.get('PRO13')) or s(fallback.get('desc')))[:900], 'focal': focal(main_by.get(i(r['pindex2']))), 'found': True,
         # request 30 Nov: the example itself, to judge duplicates on substance
         'src_main': s(r.get('PRO08_label')) or s(r.get('PRO08')), 'src_all': ', '.join(srcs) or s(r.get('PRO08B')),
         'start': yrv(r.get('PRO04_year')), 'end': yrv(r.get('PRO05_year')), 'phase': s(r.get('phase')).capitalize(), 'pops': s(r.get('PRO07')),
         'lead': LEAD.get(i(r.get('g_conled')), ''), 'level': LEVEL.get(i(r.get('PRO03B')), ''),
         'uses_recs': USE.get(i(r.get('PRO09')), ''), 'recs': s(r.get('PRO10')) or s(r.get('recommendations')),
         'partners': s(r.get('PRO18')).replace('\n', ', ')[:300], 'results_link': s(r.get('PRO14A'))[:200], 'qre_link': s(r.get('PRO16'))[:200]}
    if t and t.get('PRO13_lang') not in ('en', None, ''):
        d['desc_en'] = s(t.get('PRO13_en'))[:600]; d['lang'] = t.get('PRO13_lang')
    return d


items = []
for f in glob.glob(os.path.join(dump, 'cleaning', '*.json')):
    b = os.path.basename(f)
    if b.startswith(('items_', 'dupall_')) and 'meta' not in b:
        dd = json.load(open(f)); items += dd.get('data', dd).get('items', [])

res, todo = {}, []
for it in items:
    k = it['kind']
    sides = []
    if k == 'dup_submission':
        forms = [it.get('detail') or {}]
        try: forms += json.loads(it['others'].replace("'", '"')) if isinstance(it.get('others'), str) else (it.get('others') or [])
        except Exception: pass
        for fm in forms:
            m = main26.get(i(fm.get('index')))
            sides.append({'year': '2026', 'index': i(fm.get('index')), 'org': s(fm.get('org')), 'title': s(fm.get('title')), 'examples': s(fm.get('examples')), 'focal': focal(m), 'found': m is not None})
    else:
        for part in ((it.get('detail') or {},) if k == 'threshold' else (it.get('detail') or {}, it.get('other') or {})):   # threshold cards: the one example (request 30 Nov)
            y = i(part.get('year')) or (2026 if part.get('gindex') not in (None, 'None', '') else None)
            idx = i(part.get('gindex')) if part.get('gindex') not in (None, 'None', '') else i(part.get('index'))
            r = grp_by.get((y, idx)) if idx is not None else None
            if r is None and y: r = grp_title.get((y, s(part.get('title')).lower()[:60]))
            sides.append(side_from_group(r, part))
    a_ = it.get('assess') or {}
    if sides and k in ('threshold', 'dup_example', 'repeat'):   # the first-pass review already translated this example's title/description
        if a_.get('title_en') and a_.get('title_en') != sides[0].get('title'): sides[0].setdefault('title_en', a_['title_en'])
        if a_.get('desc_en') and not sides[0].get('desc_en') and a_.get('desc_en') != sides[0].get('desc'): sides[0]['desc_en'] = a_['desc_en'][:900]
    for sd in sides:
        for fld in ('title', 'desc'):
            txt = sd.get(fld, '')
            if txt in card_tr: sd[fld + '_en'] = card_tr[txt]; sd['lang'] = lang(txt); continue
            if re.fullmatch(r'\s*(https?://\S+[\s;]*)+', txt or ''): continue   # links only: nothing to translate
            if txt and lang(txt) not in ('en', '?', '') and not sd.get(fld + '_en'):
                todo.append({'id': it['id'], 'year': sd.get('year'), 'index': sd.get('index'), 'field': fld, 'text': txt})
                sd['lang'] = lang(txt)
    res[it['id']] = {'kind': k, 'sides': sides}

# split into docs under ~28 KB
chunks, cur, size = [], {}, 0
for k, v in res.items():
    n = len(json.dumps(v, ensure_ascii=False).encode())
    if cur and size + n > 28000: chunks.append(cur); cur, size = {}, 0
    cur[k] = v; size += n
if cur: chunks.append(cur)
for n, c in enumerate(chunks, 1): json.dump({'items': c}, open(os.path.join(out, f'x_{n}.json'), 'w', encoding='utf-8'), ensure_ascii=False)
json.dump({'n': len(chunks)}, open(os.path.join(out, 'x_meta.json'), 'w'))
json.dump(todo, open(os.path.join(out, 'to_translate.json'), 'w', encoding='utf-8'), ensure_ascii=False, indent=0)
found = sum(1 for v in res.values() for sd in v['sides'] if sd.get('focal'))
print(f"{len(res)} cards, {sum(len(v['sides']) for v in res.values())} sides, {found} with a focal point; {len(chunks)} docs; {len(todo)} texts to translate")
