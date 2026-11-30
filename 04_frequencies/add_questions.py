"""Attach the question number and readable question text to every variable in freq.json.

usage: python3 add_questions.py <freq.json> <2026 Kobo XLSForm .xlsx> <2025 paper questionnaire as plain text>
Sources, in order:
  1. the 2026 Kobo form (survey + choices sheets): question name = variable code; option columns take their option label
  2. the 2025 paper questionnaire (codes 2026 dropped, e.g. FOL01, PRO14C, UPD02)
Text is cleaned for reading: HTML removed, Kobo placeholders such as ${PRO02A} written as [the example].
Writes the result back into freq.json as var["q"] = {"code", "text", "option", "source"}.
"""
import collections, json, re, sys
import openpyxl

freq_p, form_p, paper_p = sys.argv[1:4]

PH = {'survey_year_next': '2027', 'survey_year': '2026', 'survey_year_prev': '2025', 'survey_iteration': '6',
      'organization': '[your organization]', 'morganization': '[your organization]', 'LOC06_4_label': '[your organization]'}
def clean(t):
    if t is None: return ''
    t = str(t)
    t = re.sub(r'<[^>]+>', ' ', t)
    def ph(m):
        k = m.group(1)
        if k in PH: return PH[k]
        if re.match(r'_?(PRO02A|FPR02|_FPR02|FPR02A|_FPR02_short|PRO02A_short|_PRO02A.*)$', k) or 'FPR02' in k or 'PRO02A' in k: return '[the example]'
        if 'rec' in k.lower(): return '[the Recommendations]'
        if k in ('_project', 'pro_name'): return '[the example]'
        if 'pledge' in k.lower(): return '[the pledge]'
        return '[…]'
    t = re.sub(r'\$\{([^}]+)\}', ph, t)
    t = re.sub(r'\*\*|__', '', t)
    t = re.sub(r'\s+', ' ', t).strip()
    t = re.sub(r'^Section \S+ of \S+\s*', '', t)
    t = re.sub(r'\b[Tt]he \[the example\]', '[the example]', t)
    t = re.sub(r'\s+([?.:,;])', r'\1', t)
    return t

# ---- 2026 Kobo form
wb = openpyxl.load_workbook(form_p, read_only=True)
srows = list(wb['survey'].iter_rows(values_only=True)); h = [str(c) for c in srows[0]]
ti, ni, li = h.index('type'), h.index('name'), h.index('label::English (en)')
crows = list(wb['choices'].iter_rows(values_only=True)); hc = [str(c) for c in crows[0]]
cl, cn, cla = hc.index('list_name'), hc.index('name'), hc.index('label::English (en)')
choices = collections.defaultdict(dict)
for r in crows[1:]:
    if r[cl] and r[cn] is not None: choices[str(r[cl])][str(r[cn])] = clean(r[cla])
form = {}
for r in srows[1:]:
    n = r[ni]
    if not n or not r[li]: continue
    t = str(r[ti] or '')
    if t.startswith(('begin', 'end', 'note', 'calculate')) and not t.startswith('note'): continue
    form[str(n)] = {'text': clean(r[li]), 'list': t.split()[-1] if t.startswith('select') else None}

# ---- 2025 paper questionnaire (pandoc plain text of the .docx): "| CODE | text |" or "| CODE. text |"
paper = {}
for line in open(paper_p, encoding='utf-8'):
    m = re.match(r'\s*\|\s*([A-Z]{3}[0-9]{2}[A-Z_0-9]*)\.?\s*(?:\|\s*)?(.*)', line)
    if not m: continue
    code, rest = m.group(1), m.group(2)
    rest = re.split(r'\s{2,}\||\|', rest)[0] if rest else ''
    rest = clean(rest)
    if len(rest) > 8 and code not in paper: paper[code] = rest

# option letters for the coded variables, where our letter differs from the form's (PRO07.H = host communities = form D)
LETTER_FIX = {('PRO07', 'H'): 'D', ('FPR04', 'H'): 'D'}
# variables whose question has another name in the form
ALIAS = {'phase': 'PRO06', 'gLOC01': 'LOC01', 'PRO03': 'PRO02A', 'project': 'PRO02A', 'UPD25': 'UPD02', 'recommendations': 'PRO10',
         'count_recommendations': 'PRO10', 'PRO18.A': 'PRO18', 'PRO18.B': 'PRO18', 'PRO18.C': 'PRO18', 'PRO22AA': 'PRO22A', 'PRO07a': 'PRO07',
         'UNHCR_Level': 'LOC06A', 'organization': 'LOC06', 'NameFOC01': 'FOC01', 'PRO11_A': 'PRO11A', 'PRO12_A': 'PRO12A',
         'NameFOC04_1': 'FOC04', 'NameFOC04_2': 'FOC04', 'NameFOC04_3': 'FOC04', 'NameFOC04_4': 'FOC04', 'NameFOC04_5': 'FOC04',
         'NameFOC04_6': 'FOC04', 'NameFOC04_7': 'FOC04', 'NameFOC04_8': 'FOC04', 'NameFOC04_9': 'FOC04', 'NameFOC04_10': 'FOC04',
         'FOL02A': 'FOL02', 'FOL02B': 'FOL02', 'FOL02C': 'FOL02', 'FOL02D': 'FOL02'}
# multi-select questions whose option columns are named base + letter without a dot (PRO13CA, PRO11A, PRO12I, PRO22F)
OPT_NODOT = ('PRO13C', 'PRO11', 'PRO12', 'PRO22')
KOBO_META = {'start', 'end', 'today', 'logo', '_id', '_uuid', '_submission_time', '_validation_status', '_notes', '_status', '_submitted_by', '__version__', '_tags', '_index', 'index', 'pindex1', 'pindex2', 'parent_index', 'parent_table_name'}
DERIVED_MORE = {
    'count_ACT04': 'Kobo count: number of EGRISS publications ticked (ACT04)', 'count_FPR02': 'Kobo count: number of future examples listed (FPR02)',
    'count_PRO02A': 'Kobo count: number of examples listed (PRO02A)', 'count_pledges': 'Kobo count: number of GRF pledges of the organization',
    'count_prev_projects': 'Kobo count: number of previously reported examples (UPD01)', 'gPRO04': "Parent example's start date (PRO04)",
    'gPRO05': "Parent example's end date (PRO05)", 'q_next': 'Derived: quarter the future example starts (from FPR07)', 'q2025': 'Derived: quarter the future example starts (from FPR07)',
    'region': 'Region (as in the 2025 file)', 'bAll': 'Merge indicator: country matched to a region', 'organizationGRF': 'Kobo lookup: organization code for the GRF pledge list',
    'pledgesavailable': 'Kobo lookup: GRF pledge codes available for the organization', '_recommendation': 'Which of the Recommendations this component row is about (IRRS, IRIS, IROSS)',
    'A': 'Kobo relevance flag for the components repeat', 'B': 'Kobo relevance flag for the components repeat', 'C': 'Kobo relevance flag for the components repeat',
    'AB': 'Kobo relevance flag for the components repeat', 'AC': 'Kobo relevance flag for the components repeat', 'ABC': 'Kobo relevance flag for the components repeat',
    'BC': 'Kobo relevance flag for the components repeat', 'LOC06_4': 'Kobo lookup: organization code', 'phase_lab': 'Phase label (PRO06) as answered',
    '_FPR02': 'Name of the future example (FPR02)', '_parent_index': 'Kobo record field (not a question)', '_parent_table_name': 'Kobo record field (not a question)',
    'X_blanc': 'Empty column from an earlier round', 'bAll.x': 'Merge column from an earlier round', 'bAll.y': 'Merge column from an earlier round', 'bAlle.y': 'Merge column from an earlier round',
    'FOC02B': 'Hand-coded in earlier rounds: position scope (from FOC02)',
    'PRO14C': 'Please provide a short description of how the results of this example are being used in a strategy/policy document or any other official purpose. (In the 2026 form, but it could never be shown: no answers.)',
    'FOL02A': 'Follow-up focal point: first name (2025 form; dropped in 2026)', 'FOL02B': 'Follow-up focal point: last name (2025 form; dropped in 2026)',
    'FOL02C': 'Follow-up focal point: title (2025 form; dropped in 2026)', 'FOL02D': 'Follow-up focal point: email (2025 form; dropped in 2026)',
    'LOC06C': 'Which country office are you located in? (UNHCR offices)', 'PRO02': 'Number of examples reported (2021-2023 form)',
}
DERIVED = {
    'PRO09': 'Derived (calculated in the form): were the Recommendations used in the example, from PRO10',
    'g_conled': 'Derived: example lead (country-led, institution-led, CSO-led or other), from LOC01 and PRO03D',
    'g_recuse': 'Derived: use of the Recommendations (IRRS, IRIS, IROSS, mixed, none, undetermined), from PRO09 and PRO10',
    'egriss_region': 'Derived: EGRISS region of the country', 'unhcr_region': 'Derived: UNHCR region of the country',
    'mcountry': 'Derived: country (from PRO03C, or the respondent\'s country LOC03)', 'morganization': 'Derived: organization name, harmonised',
    'year': 'Survey year', 'ryear': 'Reporting year', 'PRO18_type_derived': 'Derived: partner types read from PRO18 names',
    'FOC02A': 'Derived: position scope coded from FOC02', 'FOC02A_auto': 'Flag: FOC02A drafted by keyword',
    'g_exclude': 'Data review: excluded from GAIN', 'g_dup': 'Data review: duplicate', 'g_repeat': 'Data review: repeat of an earlier round',
    'g_threshold': 'Data review: below the GAIN threshold', 'g_threshold_reason': 'Data review: reason below threshold', 'g_check': 'Data review: kept, flagged for checking',
}

def option(qb, L):
    lab = choices[form[qb]['list']].get(LETTER_FIX.get((qb, L), L), '')
    return {'code': qb, 'text': form[qb]['text'], 'option': f'{L}: {lab}' if lab else f'option {L}', 'source': '2026 Kobo form'}

def lookup(v):
    if v in ('UPD04_other_cat', 'UPD04_other_en') and 'UPD04_other' in form:
        return {'code': 'UPD04_other', 'text': form['UPD04_other']['text'], 'option': 'theme coded by the Secretariat' if v.endswith('cat') else 'English version of the answer', 'source': '2026 Kobo form; coded in cleaning'}
    UPDX = {'proj_code': 'Code of the earlier example being updated (includes the round it was first reported)', 'pull_phase': 'Phase recorded when the example was last reported (shown to the respondent)',
            'ref_year': 'Derived: round the example was first reported in (from its code)'}
    if v in UPDX: return {'code': '', 'text': UPDX[v], 'option': '', 'source': 'Kobo field / derived in cleaning'}
    if v in ('PRO14B_other_cat', 'PRO14B_other_en') and 'PRO14B_other' in form:
        return {'code': 'PRO14B_other', 'text': form['PRO14B_other']['text'], 'option': 'theme coded by the Secretariat' if v.endswith('cat') else 'English version of the answer', 'source': '2026 Kobo form; coded in cleaning'}
    m = re.fullmatch(r'PRO18_(tech|fin|p)([1-8])', v)
    if m:
        kind, k = m.group(1), m.group(2)
        if kind == 'p' and 'PRO18' in form: return {'code': 'PRO18', 'text': form['PRO18']['text'], 'option': f'partner {k} (the list split at commas, as Kobo shows it)', 'source': '2026 Kobo form'}
        q = form.get('PRO18_support_q') or {'text': 'Did these partners provide technical or financial support to [the example]?'}
        return {'code': 'PRO18_support', 'text': q['text'], 'option': f"partner {k}: {'technical' if kind == 'tech' else 'financial'} support", 'source': '2026 Kobo form (new in 2026)'}
    PD = {'PRO18_n': 'Derived: number of partners listed (up to eight)', 'PRO18_n_tech': 'Derived: number of partners that gave technical support',
          'PRO18_n_fin': 'Derived: number of partners that gave financial support', 'PRO18_any_tech': 'Derived: at least one partner gave technical support',
          'PRO18_any_fin': 'Derived: at least one partner gave financial support'}
    if v in PD: return {'code': 'PRO18_support', 'text': PD[v], 'option': '', 'source': 'derived in cleaning from PRO18_support (new in 2026)'}
    m = re.fullmatch(r'PRO14B_use\.([A-Z])', v)
    if m and 'PRO14B' in form and form['PRO14B']['list']: q = option('PRO14B', m.group(1)); q['source'] += ' (2026 multi-select; new variable)'; return q
    if v == 'PRO14B_use' and 'PRO14B' in form: return {'code': 'PRO14B', 'text': form['PRO14B']['text'], 'option': 'all uses ticked (2026 multi-select)', 'source': '2026 Kobo form'}
    m = re.fullmatch(r'PRO13_(lang|en|fr|es|ru|ar)', v)
    if m and 'PRO13' in form:
        lab = {'lang': 'language of the original answer', 'en': 'English (default reading)', 'fr': 'French translation', 'es': 'Spanish translation', 'ru': 'Russian translation', 'ar': 'Arabic translation'}[m.group(1)]
        return {'code': 'PRO13', 'text': form['PRO13']['text'], 'option': lab, 'source': '2026 Kobo form; translations prepared in cleaning'}
    if v.lstrip().startswith('<span') and '${' in v: return {'code': '', 'text': 'Section note in the form (not a question)', 'option': '', 'source': 'Kobo'}
    if v in DERIVED_MORE: return {'code': v if re.match(r'^[A-Z]{3}[0-9]{2}', v) else '', 'text': DERIVED_MORE[v], 'option': '', 'source': 'derived or Kobo field'}
    m = re.match(r'^([A-Z]{3}[0-9]{2}[A-Z]?(?:_other)?)\.\s*(.+?)(?:/([^/?]+(?:/[^/?]+)?))?$', v, re.S)   # 2025-layout columns named with the question text itself
    if m and len(v) > 25:
        return {'code': m.group(1), 'text': clean(m.group(2)), 'option': (m.group(3) or '').strip(), 'source': 'question text as in the 2025 file'}
    if v in KOBO_META or v.startswith(('submission_', '_submission')): return {'code': '', 'text': 'Kobo record field (not a question)', 'option': '', 'source': 'Kobo'}
    for b in OPT_NODOT:
        if re.fullmatch(b + r'[A-Z]', v) and b in form and form[b]['list'] and v[-1] in choices[form[b]['list']]: return option(b, v[-1])
    if v in ALIAS:
        a = ALIAS[v]
        if a in form: return {'code': a, 'text': form[a]['text'], 'option': '', 'source': '2026 Kobo form'}
        if a in paper: return {'code': a, 'text': paper[a], 'option': '', 'source': '2025 paper questionnaire (not in the 2026 form)'}
    if v in DERIVED: return {'code': v, 'text': DERIVED[v], 'option': '', 'source': 'derived in cleaning'}
    base = re.sub(r'_(year|lab|label|label2|other|A)$', '', v)
    if v.endswith(('_other', '_A')) and v not in form:   # "specify other" boxes: the form's own text question for that block
        oc = [n for n in form if n.startswith(base) and n != base and not form[n]['list'] and re.search(r'other|specify|describe', form[n]['text'], re.I)]
        if oc: return {'code': oc[0], 'text': form[oc[0]]['text'], 'option': '', 'source': '2026 Kobo form'}
    for cand in (v, base):
        if cand in form: return {'code': cand, 'text': form[cand]['text'], 'option': '', 'source': '2026 Kobo form'}
    # option columns: PRO07.A, PRO20.K, ACT04.J, PRO08B.C, PRO13CA, PRO22A, PRO11A, PRO12I, FPR05.B
    m = re.match(r'^([A-Z]{3}[0-9]{2}[A-Z]?)\.?([A-Z])$', v)
    if m:
        b, L = m.group(1), m.group(2)
        for qb in (b, b.rstrip('ABCDEFGH') if b[-1].isalpha() and b not in form else b):
            if qb == 'FPR05': qb = 'FPR05B'
            if qb in form and form[qb]['list'] and LETTER_FIX.get((qb, L), L) in choices[form[qb]['list']]:
                lab = choices[form[qb]['list']].get(LETTER_FIX.get((qb, L), L), '')
                return {'code': qb, 'text': form[qb]['text'], 'option': f'{L}: {lab}' if lab else f'option {L}', 'source': '2026 Kobo form'}
    for cand in (v, base, re.sub(r'\..*$', '', v)):
        if cand in paper: return {'code': cand, 'text': paper[cand], 'option': '', 'source': '2025 paper questionnaire (not in the 2026 form)'}
    return None

d = json.load(open(freq_p, encoding='utf-8'))
n = miss = 0
for f in d['files']:
    for v in f['vars']:
        q = lookup(v['name'])
        if q: v['q'] = q; n += 1
        else: miss += 1
d['questions_note'] = 'Question texts from the 2026 Kobo form (v43) and, for questions dropped in 2026, the 2025 paper questionnaire.'
json.dump(d, open(freq_p, 'w', encoding='utf-8'), ensure_ascii=False)
print(f'question text attached to {n} variables; {miss} without a question (ids, Kobo metadata, merge columns)')
