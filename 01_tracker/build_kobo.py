"""Cross-reference the GAIN 2026 submissions feed (the public tracker dashboard) with the Outreach Desk.

usage: python3 build_kobo.py <threads_dir> <preid.json> <out_dir> [feed.csv ...]
  Without feed files it downloads both published copies of
  https://<owner>.github.io/GAIN-story/dashboard/data/gain2026.csv (egrisstats, mitrovif) and uses the newer.
writes <out_dir>/kobo.json {by_thread, preid, feed_latest, built_at, row_docs} and kobo_rows_1..N.json {rows}
(one record per feed row: examples and example-less responses)
"""
import csv, difflib, glob, io, json, os, re, subprocess, sys, unicodedata, urllib.request, datetime

tdir, preid_path, out = sys.argv[1:4]
feeds = sys.argv[4:]
now = datetime.datetime.now(datetime.timezone.utc).strftime('%Y-%m-%dT%H:%M:%SZ')


def read_feed():
    best = None
    srcs = feeds or ['https://%s.github.io/GAIN-story/dashboard/data/gain2026.csv' % o for o in ('egrisstats', 'mitrovif')]
    for src in srcs:
        try:
            txt = open(src, encoding='utf-8').read() if os.path.exists(src) else subprocess.run(['curl', '-sfL', '--max-time', '30', src], capture_output=True, check=True).stdout.decode('utf-8')
            rows = list(csv.DictReader(io.StringIO(txt)))
        except Exception as e:  # one copy may be missing
            print('feed not read:', src, e, file=sys.stderr)
            continue
        latest = max((r.get('submitted_at') or '' for r in rows), default='')
        if rows and (best is None or latest > best[1]):
            best = (rows, latest, src)
    if not best:
        sys.exit('no feed could be read')
    return best


rows, latest, src = read_feed()
threads = {os.path.basename(f)[:-5]: json.load(open(f)) for f in glob.glob(os.path.join(tdir, '*.json'))}
preid = json.load(open(preid_path))['rows']

GENERIC = set('of the and for de la del des du le el y et national nacional nationale institute instituto institut statistics statistical statistic statistique estadistica estadisticas estatistica office bureau department departamento direction directorate general central state republic service services committee commission agency ministry government federal unit division sector'.split())
NSO = re.compile(r'statist|estad|estat|census|bureau|\b(ine|instat|ins|nso|nbs|ons|cso|abs|ssb|ubos|inegi|inei|dane|ess)\b', re.I)


def fold(s):
    s = unicodedata.normalize('NFKD', str(s or '')).encode('ascii', 'ignore').decode().lower()
    return re.sub(r'[^a-z0-9 ]+', ' ', s).strip()


def toks(s):
    return {w for w in fold(s).split() if len(w) > 2 and w not in GENERIC}


def acr(s):
    return {a.lower() for a in re.findall(r'\(([A-Za-z\-]{2,10})\)', str(s or '')) if a.isupper() or (sum(ch.isupper() for ch in a) >= 2 and a[0].isupper())}


def ctry(s):
    s = fold(s)
    s = re.sub(r'^(the |rep of |republic of |united republic of |plurinational state of |bolivarian republic of |islamic republic of |kingdom of )', '', s)
    s = re.sub(r' (of great britain and northern ireland|islamic republic of|bolivarian republic of|plurinational state of)$', '', s)
    s = re.sub(r' \(.*$', '', s).strip()
    return {'ireland': 'ireland', 'united states of america': 'united states', 'usa': 'united states', 'uk': 'united kingdom', 'turkiye': 'turkey', 'lao people s democratic republic': 'laos', 'lao pdr': 'laos'}.get(s, s)


def org_match(t_org, t_cty, f_org, f_cty, nso_rule=False):
    """1.0 same org; 0 no. Country must agree when both are given."""
    if not f_org or fold(f_org) in ('no institution organization', 'no institution'):
        return 0
    reg = lambda c: not c or re.search(r'regional|global', c, re.I)
    if not reg(t_cty) and ctry(t_cty) != ctry(f_cty):
        return 0  # a country conversation only matches submissions from that country
    a, b = fold(t_org), fold(f_org)
    if not a or not b:
        return 0
    if a == b:
        return 1
    cset = {fold(t_cty), fold(f_cty), ctry(t_cty), ctry(f_cty)}
    if (acr(t_org) & (acr(f_org) | set(b.split())) or acr(f_org) & set(a.split())) - cset:
        if t_cty and f_cty or not (t_cty or f_cty):
            return .95
    ta, tb = toks(t_org) - {fold(t_cty)}, toks(f_org) - {fold(f_cty)}
    r = difflib.SequenceMatcher(None, a, b).ratio()
    if ta and tb and (ta <= tb or tb <= ta) and r > .5 and len(ta & tb) / len(ta | tb) >= .5:
        return .9
    if r >= .82:
        return .85
    if nso_rule and t_cty and f_cty and NSO.search(f_org) and not re.search(r'migration|immigration|home affairs|foreign|refugee|unhcr|iom|undp|unfpa|world bank|development|university|ngo|council|commission for', f_org, re.I):
        return .8
    return 0


def title_sim(a, b):
    a, b = fold(a), fold(b)
    r = difflib.SequenceMatcher(None, a, b).ratio()
    ta, tb = set(a.split()) - GENERIC, set(b.split()) - GENERIC
    j = len(ta & tb) / max(1, min(len(ta), len(tb)))
    return max(r, j * .9)


# one record per feed row
recs = []
for r in rows:
    recs.append({'rid': r.get('response_id', ''), 'at': (r.get('submitted_at') or '')[:16], 'kind': r.get('kind', ''),
                 'country': (r.get('country') or '').strip(), 'org': (r.get('organisation') or '').strip(), 'lead': r.get('lead', ''),
                 'title': (r.get('title') or '').strip(), 'recs': r.get('recommendations', ''), 'src': r.get('data_source', ''),
                 'pops': r.get('population_groups', ''), 'phase': r.get('phase', ''), 'survey': r.get('survey', ''),
                 'rep': r.get('repeat_suggested', ''), 'scope': r.get('scope_hint', ''),
                 'threads': []})

# threads -> feed
by_thread = {}
for tid, t in threads.items():
    nso = t.get('campaign') == 'preid' and bool(NSO.search(t.get('org') or ''))
    hits = []
    for i, f in enumerate(recs):
        s = org_match(t.get('org') or '', t.get('country') or '', f['org'], f['country'], nso_rule=nso)
        if s:
            hits.append((s, i))
    if not hits:
        continue
    top = max(s for s, _ in hits)
    hits = [i for s, i in hits if s >= min(top, .9) or s == top]
    for i in hits:
        recs[i]['threads'].append(tid)
    ex = [recs[i] for i in hits if recs[i]['kind'] == 'example']
    by_thread[tid] = {'examples': len(ex), 'responses': len({recs[i]['rid'] for i in hits}), 'last': max(recs[i]['at'] for i in hits),
                      'orgs': sorted({recs[i]['org'] for i in hits})[:3], 'sure': top >= .9}

# pre-identified examples -> feed titles of the matched organisation
pre = {}
for p in preid:
    tid = p.get('thread') or ''
    mine = [f for f in recs if tid and tid in f['threads'] and f['kind'] == 'example']
    best = max(((title_sim(p['example'], f['title']), f) for f in mine), key=lambda x: x[0], default=(0, None))
    o = pre.setdefault(p['oid'], {'submitted': bool(by_thread.get(tid)), 'examples': len(mine), 'last': (by_thread.get(tid) or {}).get('last', ''), 'ex': []})
    o['ex'].append({'example': p['example'], 'match': best[1]['title'] if best[1] and best[0] >= .6 else '', 'score': round(best[0], 2)})

# the page reads small docs: tracker/kobo (summary) and tracker/kobo_rows_N (the feed, 80 rows each)
allrows = [dict(f) for f in recs]
chunks = [allrows[i:i + 80] for i in range(0, len(allrows), 80)]
doc = {'by_thread': by_thread, 'preid': pre, 'feed_latest': latest, 'feed_source': src, 'built_at': now, 'row_docs': len(chunks)}
os.makedirs(out, exist_ok=True)
for f in glob.glob(os.path.join(out, 'kobo_rows_*.json')):
    os.remove(f)
json.dump(doc, open(os.path.join(out, 'kobo.json'), 'w'), ensure_ascii=False)
for i, c in enumerate(chunks):
    json.dump({'rows': c, 'built_at': now}, open(os.path.join(out, 'kobo_rows_%d.json' % (i + 1)), 'w'), ensure_ascii=False)
print('feed', src, len(recs), 'rows, latest', latest)
print('threads matched', len(by_thread), 'of', len(threads), '; feed rows with a thread', sum(1 for f in recs if f['threads']))
