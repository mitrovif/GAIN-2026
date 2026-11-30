"""Add a small data snippet to every variable in freq.json, so the tabulation can be read next to real rows.

usage: python3 add_samples.py <freq.json> <analysis-ready folder>
For each variable (not personal data, not ids): up to three rows from 2026 and three from the latest earlier year that has values,
each with the year, which example it is (title, or organisation for the respondent file) and the value as stored.
Personal fields (names, emails, phones, focal points) are never sampled.
"""
import csv, json, os, sys
import openpyxl

freq_p, folder = sys.argv[1:3]
d = json.load(open(freq_p, encoding='utf-8'))


def load(name):
    p = os.path.join(folder, name)
    if not os.path.exists(p):
        p2 = os.path.join(folder, name.replace('.csv', '.xlsx'))
        if not os.path.exists(p2): return None, None
        p = p2
    if p.endswith('.csv'):
        rows = list(csv.reader(open(p, encoding='utf-8-sig', newline='')))
    else:
        ws = openpyxl.load_workbook(p, read_only=True).worksheets[0]; ws.reset_dimensions()
        rows = [['' if v is None else v for v in r] for r in ws.iter_rows(values_only=True)]
    h = [str(c) for c in rows[0]]
    return h, [dict(zip(h, list(r) + [''] * (len(h) - len(r)))) for r in rows[1:]]


def yr(v):
    try: return str(int(float(v)))
    except Exception: return str(v or '')


def cut(v, n):
    s = str(v).replace('\n', ' ').strip()
    if isinstance(v, float) and v.is_integer(): s = str(int(v))
    return s if len(s) <= n else s[:n - 1] + '…'


def label(r):
    for k in ('PRO02A', 'PRO03', '_FPR02', 'project'):
        if str(r.get(k, '')).strip(): return cut(r[k], 60)
    for k in ('morganization', 'organization'):
        if str(r.get(k, '')).strip(): return cut(r[k], 60)
    return ''


def empty(v): return v is None or str(v).strip() in ('', 'NA', 'nan')


n_var = 0
for f in d['files']:
    h, rows = load(f['name'])
    if rows is None: continue
    by = {}
    for r in rows: by.setdefault(yr(r.get('year')), []).append(r)
    years = sorted(by)
    for v in f['vars']:
        if v.get('type') in ('personal', 'id') or v['name'] not in h: continue
        name = v['name']; out = []
        cur = [r for r in by.get('2026', []) if not empty(r.get(name))][:3]
        prev_years = [y for y in years if y != '2026' and any(not empty(r.get(name)) for r in by[y])]
        prev = [r for r in by[prev_years[-1]] if not empty(r.get(name))][:3] if prev_years else []
        for r in cur + prev:
            out.append({'y': yr(r.get('year')), 'ex': label(r), 'v': cut(r.get(name), 140)})
        if out: v['sample'] = out; n_var += 1
json.dump(d, open(freq_p, 'w', encoding='utf-8'), ensure_ascii=False)
print(f'data snippet added to {n_var} variables')
