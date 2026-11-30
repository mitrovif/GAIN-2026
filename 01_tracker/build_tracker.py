"""Build the Outreach Desk's Tracker tab data.

usage: python3 build_tracker.py <Pre-identified examples_tracker.xlsx> <review_dir> <threads_dir> <out_dir>
  review_dir  : ArtifactData out_dir of the GAIN Alignment Review (holds queue/*.json and decisions/*.json)
  threads_dir : ArtifactData out_dir listing of the desk's threads collection (threads/*.json)
writes <out_dir>/preid.json and <out_dir>/review.json, each one db doc: {rows: [...], source, built_at}
"""
import glob, json, os, sys, datetime
import openpyxl

xlsx, rdir, tdir, out = sys.argv[1:5]
now = datetime.datetime.utcnow().strftime('%Y-%m-%dT%H:%M:%SZ')


def load(d):
    return {os.path.basename(f)[:-5]: json.load(open(f)) for f in glob.glob(os.path.join(d, '*.json'))}


threads = load(tdir)


def yes(v):
    return str(v or '').strip().lower() in ('yes', 'y', '1', 'true')


def s(v):
    v = '' if v is None else str(v).strip()
    return '' if v == 'None' else v


# ---------- pre-identified ----------
wb = openpyxl.load_workbook(xlsx, data_only=True)
ws = wb['Tracker']
rows = []
for i, r in enumerate(ws.iter_rows(min_row=2, values_only=True)):
    if not r[1]:
        continue
    oid = s(r[1])
    tid = 'pre-' + oid
    t = threads.get(tid)
    link = s(r[8])
    rows.append({
        'oid': oid, 'country': s(r[2]), 'org': (t or {}).get('org') or (s(r[3])[4:] if s(r[3]).startswith('the ') else s(r[3])),
        'email': s(r[4]), 'cc': s(r[5]), 'example': s(r[7]),
        'link': link if link.startswith('https://') and 'safelinks' not in link else '',
        'bounced': yes(r[9]), 'contact_note': s(r[10]),
        'submitted': yes(r[11]), 'org_has_examples': yes(r[12]),
        'example_in': yes(r[15]), 'reminder': yes(r[16]), 'after_reminder': yes(r[17]),
        'thread': tid if t else '',
    })
preid = {'rows': rows, 'source': 'Pre-identified examples_tracker.xlsx (06 Sample Files), Tracker sheet',
         'source_modified': datetime.datetime.utcfromtimestamp(os.path.getmtime(xlsx)).strftime('%Y-%m-%dT%H:%M:%SZ'),
         'built_at': now}

# ---------- alignment review ----------
queue = load(os.path.join(rdir, 'queue'))
dec = load(os.path.join(rdir, 'decisions'))
ex_thread = {}
for tid, t in threads.items():
    if t.get('campaign') != 'review':
        continue
    for e in t.get('examples') or []:
        if isinstance(e, dict) and e.get('key'):
            ex_thread[e['key']] = (tid, t, e)
LABEL = {'edit': 'Count as using', 'aligned': 'Aligned, not counted as use', 'keep': 'Keep their answer',
         'outreach': 'Send the recommendations', 'nocat': 'Keep: groups can’t be told apart',
         'outscope': 'Keep: not statistics', 'chose': 'Keep: they chose not to use them'}
rrows = []
for key in sorted(set(queue) | set(ex_thread)):
    q = queue.get(key, {})
    tid, t, e = ex_thread.get(key, ('', {}, {}))
    d = dec.get(key, {})
    oc = d.get('outcome') or e.get('outcome') or ''
    rrows.append({
        'key': key, 'org': t.get('org') or q.get('organisation') or '', 'country': t.get('country') or q.get('country') or q.get('region') or '',
        'title': q.get('title') or e.get('title') or key, 'answer': q.get('answer') or e.get('answer') or '',
        'kind': q.get('kind_name') or '', 'outcome': oc,
        'outcome_label': LABEL.get(oc) or e.get('outcome_label') or ('To review' if not oc else oc),
        'decided_at': (d.get('saved_at') or '')[:10], 'notified_on': d.get('notified_on') or '',
        'in_queue': key in queue, 'thread': tid,
    })
review = {'rows': rrows, 'source': 'GAIN Alignment Review (queue and decisions) + review conversations in this desk', 'built_at': now}

os.makedirs(out, exist_ok=True)
json.dump(preid, open(os.path.join(out, 'preid.json'), 'w'), ensure_ascii=False, indent=1)
json.dump(review, open(os.path.join(out, 'review.json'), 'w'), ensure_ascii=False, indent=1)
print('preid', len(rows), 'rows,', len({r['oid'] for r in rows}), 'orgs,', sum(1 for r in rows if r['thread']), 'linked')
print('review', len(rrows), 'rows,', sum(1 for r in rrows if r['outcome']), 'decided,', sum(1 for r in rrows if r['thread']), 'linked')
