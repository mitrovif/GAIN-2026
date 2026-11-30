"""First-pass review items for GAIN 2026 cleaning: duplicates, repeats of earlier rounds and examples below the GAIN threshold.
usage: python3 build_review_items.py <examples.json> <duplicate check xlsx> <out_dir>
Writes one JSON per db doc (collection 'cleaning') in out_dir. Claude's first-pass call is `proposal`; Filip confirms in the desk."""
import json, sys, os, openpyxl

ex_path, dup_path, out = sys.argv[1:4]
EX = {e['g']: e for e in json.load(open(ex_path))}

# Below the GAIN threshold: reason code -> label, then example group _index -> (reason, proposal, note)
REASONS = {
    'T1': 'Programme or service delivery, not statistics',
    'T2': "Organisation's own operational data, no statistics office involved",
    'T3': 'Not about forced displacement or statelessness',
    'T4': 'Policy, planning or coordination document, not statistics',
    'T5': 'Research or event outside official statistics',
    'T6': 'No 2026 work (completed before 2026)',
    'T7': 'Too little information to assess',
}
X, C = 'Exclude', 'Check'
SCOPE = {
    11: ('T1', X, 'Explosive ordnance risk awareness'), 12: ('T1', X, 'Cash assistance and medical referral'),
    24: ('T1', X, 'Child protection services and cash'), 29: ('T1', X, 'GBV response'), 30: ('T1', X, 'FGM and child-marriage programme'),
    48: ('T1', X, 'Childcare services'), 57: ('T1', X, 'Return and cash project'), 58: ('T1', X, 'Multipurpose cash assistance'),
    59: ('T1', X, 'Reception of deported nationals'), 105: ('T1', X, 'Socio-labour insertion strategy'), 117: ('T1', X, 'Climate adaptation project'),
    139: ('T1', X, 'Life-saving response'), 177: ('T1', X, 'Voluntary repatriation operations'), 202: ('T1', X, 'Vocational skills programme'),
    203: ('T1', X, 'Skills development project'), 36: ('T1', X, 'Human security programme proposal'), 43: ('T1', X, 'Safe house project on trafficking'),
    147: ('T1', C, 'Government refugee and host development project (World Bank financed): statistics only if it produced data'),
    10: ('T2', X, 'Took part in a UNHCR participatory assessment'), 19: ('T2', X, 'Multi-sector needs assessment'),
    20: ('T2', C, 'Vulnerability index for prioritisation; check for any government or NSO role'), 46: ('T2', X, 'Programme reintegration monitoring'),
    50: ('T2', X, 'Protection monitoring'), 52: ('T2', X, "Profiling of the organisation's own programme participants"), 110: ('T2', X, 'Multi-sector needs assessment'),
    111: ('T2', C, 'Protection survey with the Ombudsperson: check whether it is official statistics'), 112: ('T2', X, 'IDP registration for assistance'),
    142: ('T2', X, "Organisation's own administrative database"), 143: ('T2', X, 'Programme survey of participants'), 164: ('T2', X, 'Intention survey'),
    181: ('T2', X, 'Programme evaluation'), 192: ('T2', C, 'Multisector findings for one municipality'), 204: ('T2', C, 'Programme impact evaluation'),
    206: ('T2', X, 'Multi-sector needs assessment'), 207: ('T2', X, 'Rapid vulnerability assessment for targeting'), 219: ('T2', C, 'Socio-economic survey for programming; check NSO involvement'),
    220: ('T2', X, 'Entrepreneurship assessment'), 221: ('T2', X, 'Post-return monitoring'),
    178: ('T3', X, 'Supervision of foreign offenders'), 179: ('T3', X, 'Survey on non-custodial measures'), 208: ('T3', X, 'Gender mainstreaming platform'),
    209: ('T3', C, 'Gender statistics database: check for displacement breakdowns'), 210: ('T3', X, 'Gender-based violence evidence'),
    211: ('T3', C, 'Labour migration guide: general migration, check displacement content'), 212: ('T3', C, 'Labour migration guide'), 213: ('T3', C, 'Labour migration guide'),
    214: ('T3', C, 'Labour migration guide'), 215: ('T3', C, 'Labour migration modular kit'), 160: ('T3', C, 'Border passenger movements: general migration'),
    161: ('T4', X, 'UN Cooperation Framework'), 162: ('T4', X, 'Common Country Analysis'), 146: ('T4', X, 'Support to a migration policy'),
    106: ('T4', X, 'Local migration governance toolkit'), 70: ('T4', X, 'Contributed to reference guides for migrants'),
    54: ('T5', X, 'Academic conference'), 55: ('T5', X, 'Academic working-paper series'), 191: ('T5', X, 'Private survey company, no specific example'),
    200: ('T5', X, 'Research publication on private-sector interventions (2025)'), 197: ('T5', C, 'Research on legal frameworks'), 141: ('T5', C, 'Academic study using IROSS'),
    72: ('T6', X, 'Workshop held in 2024'), 131: ('T6', C, 'Census of 2023'), 132: ('T6', C, 'Nutrition survey of 2025'), 173: ('T6', C, 'Census completed in 2025'),
    199: ('T6', C, 'Completed in 2024'), 53: ('T6', C, 'Guide published in 2023 (its 2026 presentation is reported separately)'),
    169: ('T7', X, 'No title or description'), 194: ('T7', X, 'Only a definition of refugees'), 195: ('T7', X, 'Only a definition of IDPs'), 120: ('T7', X, 'Title is only "WORKSHOPS"'),
}
# duplicate examples found by reading (titles in different languages or wording); keep the second
EXTRA_DUPS = [(49, 151, 'Same STATAFRIC guidelines, English and French forms', 'Delete 151 (keep the English form)'),
              (193, 229, 'Same UNHCR alignment of statelessness statistics to IROSS, two forms', 'Delete 193 (keep the later, fuller one)'),
              (161, 163, 'UNSDCF listed twice in one form (also below threshold)', 'Delete 163'),
              (65, 182, 'Same CES Task Force reported by UNECE and UNHCR', 'Keep both as joint work, or count once under UNECE')]

items = []
def ex_fields(g):
    e = EX.get(g, {})
    return dict(org=e.get('org', ''), country=e.get('cty', ''), title=e.get('title', ''), desc=e.get('desc', '')[:300], otype=e.get('otype', ''), recs=e.get('recs', ''), phase=e.get('phase', ''), start=e.get('start', ''))
for g, (code, prop, note) in SCOPE.items():
    items.append(dict(id='scope-%d' % g, kind='threshold', ref='group_roster %d' % g, gindex=g, reason=code, reason_label=REASONS[code], proposal=prop, why=note, **ex_fields(g)))
wb = openpyxl.load_workbook(dup_path, data_only=True)
for r in list(wb['Submissions'].iter_rows(values_only=True))[1:]:
    cl, rule, action, _, why, idx, kid, t, org, cty, person, email, n, anyx, fut, typ = r[:16]
    if action in ('Delete (proposed)', 'Check'):
        items.append(dict(id='sub-%s' % idx, kind='dup_submission', ref='main _index %s' % idx, index=idx, cluster=cl, reason=str(rule).split(' ')[0], reason_label=rule,
                          proposal='Exclude' if action.startswith('Delete') else 'Check', why=why, org=org or '', country=cty or '', title='Form of %s, %s examples' % (str(t)[:16], n), desc='', otype=typ or ''))
for r in list(wb['Duplicate examples'].iter_rows(values_only=True))[1:]:
    kind, score, cty, oa, ga, ata, ta, ob, gb, atb, tb, prop = r[:12]
    same = kind.startswith('same')
    items.append(dict(id='dupex-%s-%s' % (ga, gb), kind='dup_example', ref='group_roster %s vs %s' % (ga, gb), gindex=ga, other=gb, reason='D', reason_label=kind,
                      proposal='Exclude' if same else 'Check', why=prop, org=oa, country=cty or '', title=ta, other_title=tb, other_org=ob, desc=''))
for a, b, why, prop in EXTRA_DUPS:
    items.append(dict(id='dupex-%s-%s' % (a, b), kind='dup_example', ref='group_roster %s vs %s' % (a, b), gindex=b if 'Delete %d' % b in prop else a, other=a, reason='D',
                      reason_label='found by reading', proposal='Check' if prop.startswith('Keep both') else 'Exclude', why=why + '. ' + prop,
                      org=EX[a]['org'], country=EX[a]['cty'], title=EX[a]['title'], other_title=EX[b]['title'], other_org=EX[b]['org'], desc=''))
for r in list(wb['Repeats of earlier rounds'].iter_rows(values_only=True))[1:]:
    g, at, cty, org, title, sugg, why, before = r[:8]
    prop = 'Exclude' if sugg == 'repeat' else 'Keep'
    items.append(dict(id='rep-%s' % g, kind='repeat', ref='group_roster %s' % g, gindex=g, reason=sugg or 'match', reason_label={'repeat': 'Same work as an earlier round', 'update': 'Update of earlier work', 'new_round': 'New round of an earlier operation'}.get(sugg, 'Looks like earlier work'),
                      proposal=prop, why=(why or '') + (' · Earlier: ' + before if before else ''), org=org or '', country=cty or '', title=title or '', desc=''))
os.makedirs(out, exist_ok=True)
for f in os.listdir(out):
    os.remove(os.path.join(out, f))
for it in items:
    it.update(decision=None, by='Claude (first pass, 29 Nov)')
    json.dump({k: v for k, v in it.items() if v is not None or k == 'decision'}, open(os.path.join(out, it['id'] + '.json'), 'w'), ensure_ascii=False)
import collections
print(len(items), collections.Counter((i['kind'], i['proposal']) for i in items))
