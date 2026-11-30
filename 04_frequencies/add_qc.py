"""Quality control for Frequencies: explain each 2026 difference against the 2025 and 2026 Kobo forms, and check value types.

usage: python3 add_qc.py <freq.json> <analysis-ready folder> <2025 Kobo form .xlsx> <2026 Kobo form .xlsx>
Run after add_questions.py (uses var["q"]["code"]). Adds var["qc"] = {"verdict", "why", "type"}:
  verdict: "new question in 2026" | "new option in 2026" | "dropped from the 2026 form" | "written differently" | "type differs" | "needs a look" | "ok"
"""
import collections, csv, json, os, re, sys
import openpyxl

freq_p, folder, f25, f26 = sys.argv[1:5]


def form(p):
    wb = openpyxl.load_workbook(p, read_only=True)
    s = list(wb['survey'].iter_rows(values_only=True)); h = [str(c) for c in s[0]]
    ti, ni = h.index('type'), h.index('name')
    c = list(wb['choices'].iter_rows(values_only=True)); hc = [str(x) for x in c[0]]
    cl, cn, cla = hc.index('list_name'), hc.index('name'), hc.index('label::English (en)')
    ch = collections.defaultdict(dict)
    for r in c[1:]:
        if r[cl] and r[cn] is not None: ch[str(r[cl])][str(r[cn])] = re.sub(r'\s+', ' ', re.sub(r'<[^>]+>', '', str(r[cla] or ''))).strip()
    q = {}
    for r in s[1:]:
        if not r[ni]: continue
        t = str(r[ti] or ''); lst = t.split()[-1] if t.startswith('select') else None
        q[str(r[ni])] = {'type': t.split()[0] if t else '', 'opts': ch.get(lst, {}) if lst else {}}
    return q


F25, F26 = form(f25), form(f26)
norm = lambda s: re.sub(r'[^A-Z0-9]+', ' ', str(s).upper().replace('’', "'")).strip()
alias = {'STATELESS': 'STATELESSNESS'}   # 2021-2025 analysis files wrote the option this way


def load(name):
    p = os.path.join(folder, name)
    if not os.path.exists(p): return None
    if p.endswith('.csv'):
        rows = list(csv.reader(open(p, encoding='utf-8-sig', newline='')))
    else:
        ws = openpyxl.load_workbook(p, read_only=True).worksheets[0]; ws.reset_dimensions()
        rows = [['' if v is None else v for v in r] for r in ws.iter_rows(values_only=True)]
    h = [str(c) for c in rows[0]]
    return h, [dict(zip(h, list(r) + [''] * (len(h) - len(r)))) for r in rows[1:]]


def isnum(v):
    if isinstance(v, (int, float)): return True
    try: float(str(v).strip()); return True
    except Exception: return False


def yr(v):
    try: return str(int(float(v)))
    except Exception: return str(v or '')


d = json.load(open(freq_p, encoding='utf-8'))
tally = collections.Counter()
for f in d['files']:
    data = load(f['name']); rows = data[1] if data else []
    years = [y for y in d['years'] if (f.get('rows_by_year') or {}).get(y)]
    for v in f['vars']:
        q = v.get('q') or {}; code = q.get('code') or ''
        nb = v.get('n_by_year') or {}
        prev = [y for y in years if y != '2026' and nb.get(y, 0) > 0]
        has26 = nb.get('2026', 0) > 0
        qc = {'verdict': 'ok', 'why': '', 'type': ''}
        # --- type check: numbers before, text in 2026 (or the reverse)
        if rows and prev and has26 and v.get('type') not in ('personal', 'id'):
            def share(ys):
                vals = [r.get(v['name']) for r in rows if yr(r.get('year')) in ys and str(r.get(v['name'], '')).strip() not in ('', 'NA')]
                return (sum(isnum(x) for x in vals) / len(vals)) if vals else None
            a, b = share(prev), share(['2026'])
            if a is not None and b is not None and abs(a - b) >= 0.5:
                qc['type'] = (f"numbers in {prev[0]}–{prev[-1]} but text in 2026" if a > b else f"text in {prev[0]}–{prev[-1]} but numbers in 2026") + f" ({round(100*a)}% vs {round(100*b)}% numeric values)"
        in25, in26 = code in F25, code in F26
        only26_file = not [y for y in years if y != '2026']
        t26 = (F26.get(code) or {}).get('type', '')
        if v.get('type') == 'id' or not code or (q.get('source') or '').startswith(('Kobo', 'derived', 'Derived')) or only26_file:
            pass   # ids, Kobo fields, derived variables and files that only hold 2026 have nothing earlier to compare with
        elif prev and not has26 and code.startswith('UPD') and 'updates' not in f['name']:
            qc['verdict'], qc['why'] = 'moved in 2026', f'In 2026, {code} is asked for each earlier example and sits in the updates file (analysis_ready_updates_2026), not on the 2026 example rows.'
        elif in25 and in26 and F25[code]['type'] != F26[code]['type'] and F25[code]['type'] and F26[code]['type']:
            qc['verdict'], qc['why'] = 'question changed in 2026', f"{code} changed form: {F25[code]['type']} in 2025, {F26[code]['type']} in 2026, so 2026 values are not comparable one to one."
        elif has26 and not prev:
            if not in25 and in26: qc['verdict'], qc['why'] = 'new question in 2026', f'{code} is in the 2026 form but not in the 2025 form.'
            elif in25 and in26 and q.get('option'):
                o = q['option'].split(':')[0].strip()
                o25 = F25[code]['opts']
                if o and o not in o25 and norm(q['option'].split(':', 1)[-1]) not in {norm(x) for x in o25.values()}:
                    qc['verdict'], qc['why'] = 'new option in 2026', f"Option \"{q['option']}\" of {code} was added in 2026 (not in the 2025 option list)."
                else: qc['verdict'], qc['why'] = 'needs a look', f'{code} and this option exist in the 2025 form, but no 2021–2025 value: check the mapping of earlier years.'
            elif in25: qc['verdict'], qc['why'] = 'needs a look', f'{code} was in the 2025 form but has no 2021–2025 values in this file: check the mapping.'
        elif prev and not has26:
            if code and not in26: qc['verdict'], qc['why'] = 'dropped from the 2026 form', f'{code} is not in the 2026 form.'
            elif in26: qc['verdict'], qc['why'] = 'no answers in 2026', f'{code} is in the 2026 form, but nobody answered it in 2026 (or it was never shown).'
        elif prev and has26 and v.get('values') and len(v['values']) <= 40 and v.get('type') not in ('numeric', 'date', 'free text') and t26 not in ('text', 'select_multiple_from_file', 'select_one_from_file') and not re.search(r'(_other|_A|_specify)$', v['name']):
            only26 = [x['v'] for x in v['values'] if (x.get('by_year') or {}).get('2026') and not any((x.get('by_year') or {}).get(y) for y in prev)]
            if only26:
                o26 = {norm(x) for x in (F26.get(code, {}).get('opts') or {}).values()} | {k for k in (F26.get(code, {}).get('opts') or {})}
                o25 = {norm(x) for x in (F25.get(code, {}).get('opts') or {}).values()} | {k.lstrip('0') for k in (F25.get(code, {}).get('opts') or {})}
                o25 |= {alias.get(x, x) for x in o25}
                new_opt, same, other = [], [], []
                lab25 = sorted({x for x in o25 if x and not x.isdigit()}, key=len, reverse=True)
                lab26 = sorted({x for x in o26 if x and not x.isdigit()}, key=len, reverse=True)
                n25 = {k.lstrip('0') for k in (F25.get(code, {}).get('opts') or {})}; n26 = {k.lstrip('0') for k in (F26.get(code, {}).get('opts') or {})}
                def rest(t, labs):
                    for L in labs: t = re.sub(r'(^| )' + re.escape(L) + r'( |$)', ' ', t)
                    return t.strip()
                for val in only26:
                    if str(val).endswith('\u2026'): continue   # shortened in the summary; cannot be compared reliably
                    toks = norm(val); sv = str(val).strip().lstrip('0')
                    if sv.isdigit():   # a coded answer
                        if sv in n26 and sv not in n25: new_opt.append(val); continue
                        if sv in n25: same.append(val); continue
                        other.append(val); continue
                    if not rest(toks, lab25): continue                     # a new combination of 2025 options: fine
                    if not rest(toks, lab26 + lab25): new_opt.append(val); continue   # uses an option added in 2026
                    # a list value: each token group must be a known option; new if it uses a 2026-only option
                    lab26_new = [x for x in o26 if x and x not in o25 and x in toks]
                    if lab26_new: new_opt.append(val)
                    elif str(val).lstrip('0') in ('8', '9') and any(norm(x) in ("DON T KNOW", "NO RESPONSE") for x in (F26.get(code, {}).get('opts') or {}).values()) and not any(norm(x) == "DON T KNOW" for x in (F25.get(code, {}).get('opts') or {}).values()):
                        new_opt.append(val)
                    elif toks in o25 or all(t in o25 for t in [toks]): same.append(val)
                    else: other.append(val)
                prev_vals = {str(x['v']) for x in v['values'] if any((x.get('by_year') or {}).get(y) for y in prev)}
                if other and set(map(str, other)) == {'1'} and '0' in prev_vals:
                    qc['verdict'], qc['why'] = 'first used in 2026', 'This option existed before (always 0 in earlier years) and was chosen for the first time in 2026.'
                elif other: qc['verdict'], qc['why'] = 'needs a look', 'Values only in 2026 that are not a 2026-only option nor a combination of 2025 options (often a label or spelling change, e.g. a typo fixed in 2026): ' + '; '.join(map(str, other[:6]))
                elif same: qc['verdict'], qc['why'] = 'written differently', 'These codes exist in the 2025 form too, but the 2021–2025 data never uses them (earlier cleaning probably left them blank): ' + '; '.join(map(str, same[:6]))
                elif new_opt: qc['verdict'], qc['why'] = 'new option in 2026', 'Only in 2026 because the 2026 form added the option(s): ' + '; '.join(map(str, new_opt[:6]))
        if qc['type'] and qc['verdict'] in ('ok', 'new option in 2026', 'new question in 2026'):
            qc['verdict'] = 'type differs' if qc['verdict'] == 'ok' else qc['verdict']
        v['qc'] = qc; tally[qc['verdict']] += 1
        if qc['type']: tally['(type flag)'] += 1
d['qc_note'] = 'Differences checked against the 2025 Kobo form (GAIN_2026_Kobo_File.xlsx in 2025/14 Evaluation, the 2025 deployment) and the 2026 Kobo form (v43).'
json.dump(d, open(freq_p, 'w', encoding='utf-8'), ensure_ascii=False)
print(dict(tally))
