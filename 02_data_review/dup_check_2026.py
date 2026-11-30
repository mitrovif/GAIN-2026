"""GAIN 2026 duplicate check.
usage: python3 dup_check_2026.py <Kobo main-sheet xlsx (sheet 'Submissions' or first sheet)> <dashboard feed csv> <out.xlsx>
Proposes deletions in the layout the 2025 R script reads (del_main: index = Kobo _index; reason).
Nothing is deleted here: every proposal has a Decision column for a person to confirm."""
import csv, re, sys, difflib, unicodedata, collections, datetime
import openpyxl
from openpyxl.styles import Font, PatternFill, Alignment

src, feed, out = sys.argv[1:4]
wb = openpyxl.load_workbook(src, read_only=True, data_only=True)
ws = wb['Submissions'] if 'Submissions' in wb.sheetnames else wb.worksheets[0]
rows = list(ws.iter_rows(values_only=True)); H = [re.sub('<[^>]+>', '', str(h or '')).strip() for h in rows[0]]
def col(name, nth=0):
    hits = [i for i, h in enumerate(H) if h == name or h.startswith(name)]
    return hits[nth] if len(hits) > nth else None
C = dict(index=col('_index'), id=col('_id'), time=col('_submission_time'), consent=10, type=11, org=col('organization'), morg=col('morganization'),
         cty=col('What country is your organization located in?'), cty2=col('Which country office are you located in?'), cty3=col('Please select the country of the UN Country Team'),
         first=col('First Name?'), last=col('Last Name?'), email=col('Please provide your email.'), n=col('count_PRO02A'), any=70, future=78)
def fold(s): return re.sub(r'[^a-z0-9]+', ' ', unicodedata.normalize('NFKD', str(s or '')).encode('ascii', 'ignore').decode().lower()).strip()
subs = []
for r in rows[1:]:
    g = lambda k: r[C[k]] if C[k] is not None else None
    n = g('n'); n = int(n) if str(n).isdigit() else 0
    subs.append(dict(index=g('index'), kobo_id=g('id'), time=str(g('time') or '')[:16], consent=g('consent'), type=g('type'), org=str(g('morg') or g('org') or '').strip(),
                     country=str(g('cty') or g('cty2') or g('cty3') or '').strip(), person=(str(g('first') or '') + ' ' + str(g('last') or '')).strip(), email=str(g('email') or '').strip().lower(),
                     n=n, any=g('any'), future=g('future'), cluster='', rule='', action='Keep', why=''))
# clusters: same organisation + country (or same email)
# organisations with a country: one cluster per organisation and country. Without a country (agency HQ and offices
# whose country isn't recorded) different offices look alike, so cluster only forms from the same person.
key = lambda s: (fold(s['org']), fold(s['country'])) if s['country'] else (fold(s['org']), '', s['email'] or fold(s['person']))
grp = collections.defaultdict(list)
for s in subs:
    if s['consent'] == 'No':
        s.update(action='Dropped by R (consent No)', rule='R0 consent', why='INT02 = No: the clean script already drops it')
        continue
    if s['org']: grp[key(s)].append(s)
byemail = collections.defaultdict(set)
for s in subs:
    if s['email'] and s['consent'] != 'No': byemail[s['email']].add(key(s))
cid = 0
for k, v in sorted(grp.items(), key=lambda x: x[0]):
    if len(v) < 2: continue
    cid += 1; v.sort(key=lambda s: s['time'])
    for s in v: s['cluster'] = 'C%03d' % cid
    withex = [s for s in v if s['n'] > 0]
    if not withex:   # restarts only: keep the latest
        for s in v[:-1]:
            fut = str(s['future']) == 'Yes' and str(v[-1]['future']) != 'Yes'
            s.update(rule='R1 restart', action='Check' if fut else 'Delete (proposed)', why=('This form says it has future examples and the latest does not: keep whichever has the future-examples group filled' if fut else 'Another submission from the same organisation, none with examples; keeping the latest (%s)' % v[-1]['time']))
        v[-1].update(rule='R1 restart', why='Latest of %d submissions without examples' % len(v))
    else:
        for s in v:
            if s['n'] == 0:
                fut = str(s['future']) == 'Yes'
                s.update(rule='R2 blank then real', action='Check' if fut else 'Delete (proposed)',
                         why=('No examples, but says it has future examples: keep if its future-examples group has content' if fut else 'No examples; the same organisation submitted examples on another form'))
            elif len(withex) > 1:
                s.update(rule='R3 several real forms', why='%d forms from this organisation have examples: keep all, check for the same example twice' % len(withex))
# example-level duplicates from the feed
ex = [r for r in csv.DictReader(open(feed)) if r.get('kind') == 'example']
sim = lambda a, b: difflib.SequenceMatcher(None, fold(a), fold(b)).ratio()
dups = []
for i in range(len(ex)):
    for j in range(i + 1, len(ex)):
        a, b = ex[i], ex[j]
        samec = a['country'] and fold(a['country']) == fold(b['country']); sameo = fold(a['organisation']) == fold(b['organisation'])
        if not (samec or sameo): continue
        s = sim(a['title'], b['title'])
        flagged = b['response_id'] in (a.get('possible_duplicate') or '') or a['response_id'] in (b.get('possible_duplicate') or '')
        if a['response_id'] != b['response_id'] and (s >= .8 or (flagged and s >= .5)):
            dups.append(dict(kind='same organisation' if sameo else 'two organisations, same operation', score=round(s, 2), country=a['country'],
                             org_a=a['organisation'], rid_a=a['response_id'], at_a=a['submitted_at'][:16], title_a=a['title'],
                             org_b=b['organisation'], rid_b=b['response_id'], at_b=b['submitted_at'][:16], title_b=b['title'],
                             proposal='Delete the earlier group row (keep the later, fuller form)' if sameo else 'Check: count once? Keep both and mark as joint, or keep the producer (NSO)'))
# link feed examples to the Kobo example sheet (group_roster) so deletions carry the group _index
groups = []
if 'group_roster' in wb.sheetnames:
    g = list(wb['group_roster'].iter_rows(values_only=True)); gh = [str(h or '') for h in g[0]]
    gi = lambda n: gh.index(n) if n in gh else None
    ix, tt, tm, pa = gi('_index'), gi('_PRO02A'), gi('_submission__submission_time'), gi('_parent_index')
    for r in g[1:]: groups.append(dict(gindex=r[ix], parent=r[pa], time=str(r[tm] or '').replace(' ', 'T')[:16], title=str(r[tt] or '')))
def gfind(rid_at, title):
    c = [x for x in groups if x['time'] == rid_at]
    return max(c, key=lambda x: sim(x['title'], title)) if c else None
for d in dups:
    for k in ('a', 'b'):
        x = gfind(d['at_' + k], d['title_' + k]); d['gindex_' + k] = x['gindex'] if x else ''; d['parent_' + k] = x['parent'] if x else ''
rep = [r for r in ex if r.get('repeat_suggested') or r.get('reported_before')]
for r in rep:
    x = gfind(r['submitted_at'][:16], r['title']); r['gindex'] = x['gindex'] if x else ''
# write
o = openpyxl.Workbook(); hdr = Font(bold=True, color='FFFFFF'); fill = PatternFill('solid', fgColor='1C2D5A')
def sheet(name, cols, data, widths=None):
    w = o.create_sheet(name); w.append(cols)
    for c in w[1]: c.font = hdr; c.fill = fill; c.alignment = Alignment(wrap_text=True, vertical='top')
    for d in data: w.append([d.get(k, '') if isinstance(d, dict) else d[i] for i, k in enumerate(cols)])
    w.freeze_panes = 'A2'; w.auto_filter.ref = w.dimensions
    for i, wd in enumerate(widths or []): w.column_dimensions[openpyxl.utils.get_column_letter(i + 1)].width = wd
    return w
o.remove(o.active)
cnt = collections.Counter(s['action'] for s in subs)
summ = [('Made', datetime.datetime.now().strftime('%Y-%m-%d %H:%M')), ('Kobo main sheet', src), ('Submissions', len(subs)), ('Feed (examples)', feed), ('Examples in feed', len(ex))] + \
       [('Submissions: ' + k, v) for k, v in cnt.most_common()] + [('Organisations with more than one form', cid), ('Duplicate example pairs', len(dups)), ('Examples flagged as repeats of earlier rounds', len(rep)),
       ('', ''), ('How to use', 'Confirm each proposal in the Decision column (Delete / Keep). Copy confirmed submission deletions into del_main of EGRISS_GAIN_2026_-_Data Clean.xlsx (index = Kobo _index), duplicate examples into del_group_roster once the full Kobo export gives the group _index, and earlier-round repeats into errata_gain (action Delete, reason Duplicate).')]
w = o.create_sheet('Summary'); [w.append(list(x)) for x in summ]; w.column_dimensions['A'].width = 44; w.column_dimensions['B'].width = 110
cols = ['cluster', 'rule', 'action', 'Decision', 'why', 'index', 'kobo_id', 'time', 'org', 'country', 'person', 'email', 'n', 'any', 'future', 'type']
sheet('Submissions', cols, sorted(subs, key=lambda s: (s['cluster'] == '', s['cluster'], s['time'])), [7, 18, 22, 10, 60, 8, 12, 16, 40, 18, 22, 28, 5, 9, 9, 22])
sheet('Duplicate examples', ['kind', 'score', 'country', 'org_a', 'gindex_a', 'at_a', 'title_a', 'org_b', 'gindex_b', 'at_b', 'title_b', 'proposal', 'Decision'], dups, [22, 6, 14, 30, 9, 16, 50, 30, 9, 16, 50, 45, 10])
sheet('Repeats of earlier rounds', ['gindex', 'submitted_at', 'country', 'organisation', 'title', 'repeat_suggested', 'repeat_reason', 'reported_before', 'Decision'],
      [{k: r.get(k, '') for k in ['gindex', 'submitted_at', 'country', 'organisation', 'title', 'repeat_suggested', 'repeat_reason', 'reported_before']} for r in rep], [9, 16, 14, 30, 50, 12, 40, 50, 10])
sheet('del_main (proposed)', ['index', 'reason'], [dict(index=s['index'], reason=s['rule'] + ': ' + s['why']) for s in subs if s['action'] == 'Delete (proposed)'], [8, 100])
sheet('del_group_roster (proposed)', ['index', 'reason'], [dict(index=d['gindex_a'], reason='Same example also in a later form of the same organisation (group row %s): %s' % (d['gindex_b'], d['title_a'])) for d in dups if d['kind'] == 'same organisation' and d['gindex_a'] != ''], [8, 100])
o.save(out)
print(dict(cnt), 'clusters', cid, 'dup examples', len(dups), 'repeats', len(rep))
