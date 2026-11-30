"""Turn the Data review board (GAIN Outreach Desk) into the decisions file the cleaning script reads.

usage: python3 export_decisions.py <dump dir> <out csv>
  <dump dir> holds ArtifactData "list" dumps of the desk's collections:
     <dump dir>/cleaning/items_*.json, dupall_*.json   (review items, written by Claude)
     <dump dir>/cleaning_dec/*.json                    (Filip's moves on the board: decision keep | exclude)
Rule (Filip, 29 Nov 2026): every example stays in until Filip moves it to Exclude on the board himself.
Claude's verdict is written alongside (claude_verdict) for reference only and never excludes anything.
For a duplicate pair across years (kind dup_all), "exclude" drops the later example (the card's left column):
a 2026 example by its group_roster index, a 2021-2025 example by (hist_year, hist_index) in the analysis-ready history.
"""
import csv, glob, json, os, sys

dump, out = sys.argv[1:3]
def load(path):
    d = json.load(open(path)); return d.get('data', d)
items = []
for f in glob.glob(os.path.join(dump, 'cleaning', '*.json')):
    b = os.path.basename(f)
    if b.startswith(('items_', 'dupall_')) and 'meta' not in b:
        items += load(f).get('items', [])
dec = {os.path.basename(f)[:-5]: load(f).get('decision') for f in glob.glob(os.path.join(dump, 'cleaning_dec', '*.json'))}

rows = []
for it in items:
    d = dec.get(it['id'])
    v = (it.get('assess') or {}).get('verdict') or {'Exclude': 'exclude', 'Keep': 'include'}.get(it.get('proposal'), 'include')
    final = d if d in ('keep', 'exclude') else 'keep'
    r = dict(id=it['id'], kind=it['kind'], gindex='', index=it.get('index', '') or '', hist_year='', hist_index='',
             reason=it.get('reason', ''), reason_label=it.get('reason_label', ''), org=it.get('org', ''), title=it.get('title', ''),
             claude_proposal=it.get('proposal', ''), claude_verdict=v, decision=d or '', final=final, source='Filip' if d else 'Kept until Filip decides')
    if it['kind'] == 'dup_all':
        later = it.get('detail') or {}
        if str(later.get('year')) == '2026':
            r['gindex'] = later.get('gindex', '')
        else:
            r['hist_year'], r['hist_index'] = later.get('year', ''), later.get('index', '')
    elif it.get('gindex') is not None:
        r['gindex'] = it['gindex']
    rows.append(r)
with open(out, 'w', newline='', encoding='utf-8') as fh:
    w = csv.DictWriter(fh, fieldnames=list(rows[0])); w.writeheader(); w.writerows(rows)
n_f = sum(1 for r in rows if r['source'] == 'Filip')
print('%d items, %d decided by Filip, %d excluded in total' % (len(rows), n_f, sum(1 for r in rows if r['final'] == 'exclude')))
