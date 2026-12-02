"""Side-by-side comparison (1 Dec 2026): each Legacy table next to a proposal (merge, lead as columns), plus where the
"Undetermined" / "Don't know" rows and columns are. Both sides are drawn with the same simple renderer so only the
layout differs. usage: python3 compare_legacy.py <legacy tables dir> <alternative A tables dir> <out.html>
"""
import html as H, json, os, re, sys
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", "unify"))
from grid import grid  # noqa: E402

LEG, ALT, OUT = sys.argv[1], sys.argv[2], sys.argv[3]
NOW = sys.argv[4] if len(sys.argv) > 4 else None   # current Legacy (after the applied choices)
E = lambda s: H.escape(str(s))
NUM = re.compile(r"^[\d,]+%?$|^[-–]$|^$")
UNK = re.compile(r"(?i)undetermined|don.t know|no answer|no response|not reported|no information|not identified")


def load(d, tid):
    cap, hd, bd, ft = grid(os.path.join(d, f"ar.{tid}.html"))
    return dict(cap=cap, hd=hd, bd=bd, foot=" ".join(dict.fromkeys(c for r in ft for c in r if c)))


def nlab_of(t):
    head = t["hd"][-1]
    n = 0
    for j, h in enumerate(head):
        col = [r[j] for r in t["bd"] if len(r) == len(head) and len(set(r)) > 1]
        if col and sum(1 for c in col if NUM.match(c)) / len(col) > 0.8:
            break
        n = j + 1
    return max(1, n)


def render(t, nlab=None, note=""):
    """flextable-like: teal header, pink 2026 column, blue Total column and Total rows, grey sub-heading rows,
    repeated label cells merged; Undetermined-type labels in orange so they stand out."""
    hd, bd = t["hd"], t["bd"]
    ncol = len(hd[-1])
    nlab = nlab or nlab_of(t)
    head = hd[-1]
    y26 = {j for j, h in enumerate(head) if h.strip().startswith("2026")}
    tot = {j for j, h in enumerate(head) if re.match(r"(?i)^(total|all years|cumulative|all examples$)", h.strip())}
    o = ['<table class="ct"><thead>']
    for r in hd:
        o.append("<tr>")
        j = 0
        while j < len(r):
            k = j
            while k + 1 < len(r) and r[k + 1] == r[j] and len(hd) > 1 and r is not hd[-1]:
                k += 1
            cls = "y26" if j in y26 else "tot" if j in tot else ""
            o.append(f'<th colspan="{k - j + 1}" class="{cls}">{E(r[j])}</th>')
            j = k + 1
        o.append("</tr>")
    o.append("</thead><tbody>")
    # rowspans for label columns
    span = [[1] * ncol for _ in bd]
    for j in range(nlab):
        i = 0
        while i < len(bd):
            k = i
            while (k + 1 < len(bd) and len(bd[k + 1]) == ncol and len(bd[i]) == ncol and bd[k + 1][j] == bd[i][j] and bd[i][j]
                   and all(bd[k + 1][q] == bd[i][q] for q in range(j)) and len(set(bd[i])) > 1 and len(set(bd[k + 1])) > 1):
                k += 1
            span[i][j] = k - i + 1
            for q in range(i + 1, k + 1):
                span[q][j] = 0
            i = k + 1
    for i, r in enumerate(bd):
        if len(set(r)) == 1:   # sub-heading row
            o.append(f'<tr class="sub"><td colspan="{ncol}">{E(r[0])}</td></tr>')
            continue
        is_tot = any(re.match(r"(?i)^(total|all examples|examples with|examples naming)", c) for c in r[:nlab])
        o.append(f'<tr class="{"trow" if is_tot else ""}">')
        for j, c in enumerate(r):
            if j < nlab:
                if span[i][j] == 0:
                    continue
                u = " unk" if UNK.search(c) else ""
                o.append(f'<td class="lab{u}" rowspan="{span[i][j]}">{E(c)}</td>')
            else:
                cls = "y26" if j in y26 else "tot" if j in tot else ""
                o.append(f'<td class="n {cls}">{E(c)}</td>')
        o.append("</tr>")
    o.append("</tbody></table>")
    cap = f'<div class="cap">{E(t["cap"])}</div>'
    foot = f'<div class="ft">{E(note or t.get("foot", ""))[:600]}</div>' if (note or t.get("foot")) else ""
    return cap + "".join(o) + foot


def size(*ts):
    return sum(len(t["bd"]) for t in ts), max(len(t["hd"][-1]) for t in ts)


# ---------------------------------------------------------------- proposals built here
LEADS = [("Country-led examples", "Country-led"), ("Institution-led examples", "Institution-led"),
         ("CSO-led or other examples", "CSO-led or other"), ("Overall", "All examples")]


def pivot(t, keep_cols, title):
    """rows: the label column (sub-heading rows kept); columns: lead x keep_cols. Lead in column 0."""
    head = t["hd"][-1]
    idx = [head.index(c) for c in keep_cols]
    labs, data, subs = [], {}, {}
    cur_sub = None
    for r in t["bd"]:
        if len(set(r)) == 1:
            cur_sub = r[0]
            continue
        lead, lab = r[0], r[1]
        key = (cur_sub, lab)
        if key not in labs:
            labs.append(key)
        data[(key, lead)] = [r[j] for j in idx]
    leads = [(l, s) for l, s in LEADS if any(k[1] == l for k in data)]
    hd = [[s for l, s in leads for _ in keep_cols], [c for _ in leads for c in keep_cols]]
    hd = [[""] + hd[0], [head[1]] + hd[1]]
    bd, last = [], None
    for sub, lab in labs:
        if sub != last and sub:
            bd.append([sub] * len(hd[1]))
            last = sub
        bd.append([lab] + [v for l, s in leads for v in data.get(((sub, lab), l), ["–"] * len(keep_cols))])
    return dict(cap=title, hd=hd, bd=bd, foot="")


def m_2_3(a, b):
    """2.3 (by Recommendations) and 2.4 (by main source) in one table, leads as column groups."""
    cols = ["Yes", "No", "No answer"]
    hd = [[""] + [s for l, s in LEADS for _ in (cols if l != "Overall" else cols + ["Total"])],
          ["Recommendations used or main data source"] + [("Don't know or no response" if c == "No answer" else c) for l, s in LEADS for c in (cols if l != "Overall" else cols + ["Total"])]]
    bd = []
    for name, t in (("By Recommendations used", a), ("By main data source or tool", b)):
        head = t["hd"][-1]
        bd.append([name] * len(hd[1]))
        labs = list(dict.fromkeys(r[1] for r in t["bd"] if len(set(r)) > 1))
        for lab in labs:
            row = [lab]
            for l, s in LEADS:
                r = next((r for r in t["bd"] if r[0] == l and r[1] == lab), None)
                cc = cols if l != "Overall" else cols + ["Total"]
                row += [r[head.index(c)] if r else "0" for c in cc]
            bd.append(row)
    return dict(cap="Proposal: Table 2.3: Policy use awareness by Recommendations used and by main data source or tool, by example lead, 2026", hd=hd, bd=bd,
                foot="Former Tables 2.3 and 2.4. Each block counts every 2026 example once. 'No answer' renamed 'Don't know or no response'.")


def m_2_14(b, c):
    """2.14.b (financial) and 2.14.c (technical) side by side."""
    def rows(t):
        return {r[0]: r[1:] for r in t["bd"]}
    fb, tc = rows(b), rows(c)
    named = [k for k in list(dict.fromkeys(list(tc) + list(fb))) if not re.match(r"(?i)other partners|examples with", k)]
    tot = lambda d, k: int(d[k][-1]) if k in d and d[k][-1].isdigit() else 0
    named.sort(key=lambda k: -(tot(fb, k) + tot(tc, k)))
    sub = ["Country-led", "Institution-led", "CSO-led or other", "Total"]
    hd = [[""] + ["Financial support"] * 4 + ["Technical support"] * 4, ["Partner organization named"] + sub + sub]
    bd = [[k] + (fb.get(k) or ["0"] * 4) + (tc.get(k) or ["0"] * 4) for k in named]
    of = next(k for k in fb if k.startswith("Other partners")); ot = next(k for k in tc if k.startswith("Other partners"))
    bd.append(["Other partners"] + fb[of] + tc[ot])
    ef = next(k for k in fb if k.startswith("Examples with")); et = next(k for k in tc if k.startswith("Examples with"))
    bd.append(["Examples with support from at least one partner"] + fb[ef] + tc[et])
    return dict(cap="Proposal: Table 2.14.b: Partners most often named as giving financial or technical support, 2026", hd=hd, bd=bd,
                foot=f"Former Tables 2.14.b and 2.14.c. The top ten of each list are shown, so a partner can be in one list only ({len(named)} partners). "
                     f"Other partners: {of[15:].strip('() ')} names under financial support, {ot[15:].strip('() ')} under technical support.")


L = {t: load(LEG, t) for t in ["1.4.a", "1.4.b", "1.5", "1.7.a", "2.3", "2.4", "2.6", "2.7", "2.8", "2.14.a", "2.9", "2.11", "2.12.a", "2.12.b",
                                "2.14.b", "2.14.c", "6.1", "4.1", "4.2", "1.1", "2.1"]}
A = {t: load(ALT, t) for t in ["1.4.a", "1.5", "2.8", "2.9", "2.12"]}

P = []   # (no, title, legacy tables, proposal table, kind, what changes, open question, recommendation)
P.append(("1", "1.4.a + 1.4.b: all data sources and main data source", ["1.4.a", "1.4.b"], A["1.4.a"], "merge",
          "1.4.b (main source, 2026 only) becomes one extra column, 'Main source, 2026', on the right of 1.4.a. Same row structure (lead, use of the Recommendations, source).",
          "1.4.a counts all sources (an example can have several); the new column counts each example once. Both in one table can be read as the same thing: the footnote must say it.",
          "Merge. 1.4.b disappears; one table instead of two (1 page saved)."))
P.append(("2", "1.5 + 1.7.a: countries by region and cumulative countries", ["1.5", "1.7.a"], A["1.5"], "merge",
          "The Total column of 1.5 adds countries over years (a country reporting every year counts six times: 169). The proposal replaces it with distinct countries 2021–2026 per region, and adds the 1.7.a rows (countries that year, cumulative countries, examples) at the bottom.",
          "None on the data; the 1.5 'Total' of 169 is misleading today.",
          "Merge. Fixes the double count in 1.5 and removes the 3-row 1.7.a."))
P.append(("3", "2.3 + 2.4: policy use awareness by Recommendations and by main source", ["2.3", "2.4"], m_2_3(L["2.3"], L["2.4"]), "merge + lead as columns",
          "One table with two blocks (by Recommendations used, by main data source), leads as column groups. 34 rows become 11.",
          "13 number columns: fits a landscape page or the print at 7 pt. Alternative: only the All examples group in the print and the full table in the annex.",
          "Merge with leads as columns."))
P.append(("4", "2.6: challenges in implementation, lead as columns", ["2.6"], pivot(load(sys.argv[4], "2.7") if len(sys.argv) > 4 else L["2.6"], ["2024", "2025", "2026", "Total"], "Proposal: Table 2.6 with lead as columns"), "lead as columns",
          "Same numbers; the leads become column groups (Country-led, Institution-led, CSO-led or other, All examples), years under each. 44 rows become about 16; two pages become one.",
          "16 number columns at 7 pt. Option: show only 2026 and Total under each lead (8 columns) and keep years in the annex.",
          "Lead as columns."))
P.append(("5", "2.7: challenges in applying the Recommendations, lead as columns", ["2.7"], pivot(L["2.7"], ["2024", "2025", "2026", "Total"], "Proposal: Table 2.7 with lead as columns"), "lead as columns",
          "As 2.6. The rows 'Challenges faced / No challenges / No response' exist only for country-led examples in the R table: their cells for other leads show –.",
          "Fix in AR.2.7 if kept: count those three rows for institution-led examples too.",
          "Lead as columns, after the AR.2.7 fix."))
P.append(("6", "2.8 + 2.14.a: partnerships", ["2.8", "2.14.a"], A["2.8"], "merge",
          "The 2026 support rows of 2.14.a (technical and financial support, by lead) are added as a block under 2.8. 2.14.a's columns on partner mentions and use of the Recommendations are dropped.",
          "2.8 is about country-led examples (2021–2026); 2.14.a covers all leads in 2026 only, so the merged table mixes two populations and most year cells of the new block are –.",
          "Keep separate (merge adds 17 rows of mostly empty years)."))
P.append(("7", "2.14.b + 2.14.c: partners giving financial or technical support", ["2.14.b", "2.14.c"], m_2_14(L["2.14.b"], L["2.14.c"]), "merge",
          "Same rows (partners), two column groups: financial support and technical support. Two tables of 12 rows become one of about 17.",
          "A partner in one top-10 but not the other shows 0 in the other group although it may be under Other partners there: footnote needed, or show the full counts for every listed partner (needs R).",
          "Merge, with full counts per listed partner from R."))
P.append(("8", "2.9 + 2.14.b + 2.14.c: partner mentions with the support columns", ["2.9", "2.14.b", "2.14.c"], A["2.9"], "merge (alternative to 7)",
          "Three columns are added to 2.9: named as a partner, as giving financial support, as giving technical support (2026).",
          "2.9 counts mentions by keyword search over years; the new columns use cleaned names (UNHCR 33 vs 35 in 2026): two different counts side by side (data cleaning issue 10).",
          "Prefer proposal 7 and keep 2.9 as is."))
P.append(("9", "2.11 + 2.12.a + 2.12.b: uses of the results", ["2.11", "2.12.a", "2.12.b"], A["2.12"], "merge",
          "2.12.b already contains the totals of 2.11 (new examples) and 2.12.a (updates). The proposal keeps one table: new examples split by use of the Recommendations, updates split by round first reported, then all.",
          "32 rows and 11 number columns: still a long table. Option: keep only 2.12.b (15 rows) in the print and put 2.11 and 2.12.a in the annex.",
          "Merge into one Table 2.12, or 2.12.b only with the other two in the annex."))
P.append(("10", "6.1: future examples, lead as columns", ["6.1"], pivot(L["6.1"], ["Future examples (2026/2027)"], "Proposal: Table 6.1 with lead as columns"), "lead as columns",
          "Sources as rows, leads as columns: 19 rows become 9.",
          "The 'All examples' column is missing because R has no overall block in 6.1; it would be the row sum (R change).",
          "Lead as columns, with an All examples column from R."))

UND = []
for tid in ["1.1", "1.2", "2.1", "2.2", "2.3", "2.4", "2.5", "2.6", "2.7", "2.8", "2.10", "2.11", "2.12.a", "2.12.b", "2.12.c", "2.13", "2.15", "4.1", "4.2", "5.1", "5.2"]:
    t = load(LEG, tid)
    head = t["hd"][-1]
    j26 = next((j for j, h in enumerate(head) if h.startswith("2026")), None)
    for j, h in enumerate(head):
        if UNK.search(h):
            tot = sum(int(r[j]) for r in t["bd"] if len(r) == len(head) and r[j].isdigit() and not any(re.match(r"(?i)^total", c) for c in r[:2]) and not re.match(r"(?i)^overall", r[0]))
            UND.append((tid, "column", h, tot))
    for r in t["bd"]:
        if len(set(r)) == 1:
            continue
        labs = [c for c in r if not NUM.match(c)]
        hit = [c for c in labs if UNK.search(c)]
        if hit:
            v = r[j26] if j26 is not None and j26 < len(r) else next((c for c in reversed(r) if c.isdigit()), "")
            UND.append((tid, "row", " / ".join(dict.fromkeys(labs)), v))

PROPOSE_UND = {
    "1.1": "One row 'Don't know or not reported' per lead (now two rows). Note: many 2026 'Don't know' answers are under Secretariat review (deadline 11 Dec) and move to 'using' at close (cleaning issue 5).",
    "1.2": "'Undetermined' = used the Recommendations but the set was not identified. Rename 'Set not identified'; drop the row when 0 in all years for a lead.",
    "2.1": "Two kinds in one table: 'Undetermined' level (row) and 'Don't know or not reported' use (block). Rename the level row 'Level not reported'.",
    "2.3": "Column 'No answer' renamed 'Don't know or no response'.",
    "2.4": "As 2.3.",
    "2.6": "'No response on challenges or don't know' (example level) and 'Don't know' (type of challenge) look like the same thing. Keep the first, drop the type-level 'Don't know' row into 'Other or don't know'.",
    "2.7": "As 2.6.",
    "2.8": "Block 'Don't know or no response' by region: keep, one wording.",
    "2.10": "Column 'Undetermined' = no planned end given: rename 'Don't know or no response'.",
    "4.1": "'No response or don't know' (seen publications) and 'Don't know' (which publication): merge the second into 'Other or don't know' (as you asked for 4.2).",
    "4.2": "As 4.1: 'Other' + 'Don't know' become 'Other or don't know'.",
    "5.1": "'Region or country not reported': keep, it is a fact about the pledge.",
    "5.2": "'Don't know or no response': keep (already the standard wording).",
}

CSS = """
body{font-family:Arial,Helvetica,sans-serif;margin:0;background:#f4f6fa;color:#1d2433}
header{background:#1d2c5b;color:#fff;padding:14px 22px}header h1{margin:0;font-size:19px}header p{margin:4px 0 0;font-size:12.5px;opacity:.85}
nav{padding:8px 22px;background:#fff;border-bottom:1px solid #dde3ec;font-size:12px;position:sticky;top:0;z-index:5}nav a{margin-right:10px;color:#1d4fa0;text-decoration:none}
section{background:#fff;margin:16px 18px;border:1px solid #dde3ec;border-radius:6px;padding:14px 16px}
h2{margin:0 0 6px;font-size:16px;color:#1d2c5b}h2 .no{display:inline-block;background:#e15b62;color:#fff;border-radius:10px;padding:1px 8px;font-size:12px;margin-right:6px;vertical-align:2px}
.kind{font-size:11px;color:#0f7f86;font-weight:700;text-transform:uppercase;letter-spacing:.05em}
.meta{display:grid;grid-template-columns:repeat(3,1fr);gap:10px;font-size:12px;margin:8px 0 12px}.meta div{background:#f6f8fb;border-radius:4px;padding:7px 9px}.meta b{display:block;color:#1d2c5b;margin-bottom:2px}
.rec{background:#eef8f0 !important}
.sbs{display:grid;grid-template-columns:1fr 1fr;gap:14px;align-items:start}.side h3{font-size:12px;margin:0 0 4px;color:#555;text-transform:uppercase;letter-spacing:.04em}
.side .sz{font-size:11px;color:#777;margin-bottom:4px}.scroll{overflow-x:auto}
.cap{font-size:11px;font-weight:700;margin:8px 0 3px}
table.ct{border-collapse:collapse;font-size:10px;border:1.5px solid #000;width:100%}
table.ct th{background:#4cc3c9;font-weight:700;padding:3px 4px;border-bottom:1px solid #000;text-align:center;border-left:1px solid #fff}
table.ct td{padding:2px 4px;border-bottom:.5px solid #c8c8c8}table.ct td.n{text-align:right}table.ct td.lab{text-align:left;vertical-align:top}
table.ct .y26{background:#f4cccc}table.ct .tot{background:#c9daf8}table.ct tr.trow td{font-weight:700;background:#3b71b3;color:#fff}
table.ct tr.sub td{background:#d9d9d9;font-weight:700}table.ct td.unk{color:#b45309;font-weight:700}
.ft{font-size:9px;color:#666;margin-top:3px}
table.und{border-collapse:collapse;font-size:12px;width:100%}table.und th{background:#1d2c5b;color:#fff;text-align:left;padding:4px 6px}table.und td{border-bottom:1px solid #e3e7ee;padding:4px 6px;vertical-align:top}
.small{font-size:11.5px;color:#555}
"""

o = [f"<!doctype html><html lang='en'><head><meta charset='utf-8'><meta name='viewport' content='width=device-width,initial-scale=1'><title>GAIN 2026 Legacy tables: side-by-side proposals</title><style>{CSS}</style></head><body>",
     "<header><h1>GAIN 2026 Legacy tables: side by side with the proposals</h1><p>Left: the Legacy table as R makes it. Right: the proposal (merge or lead as columns). Same drawing on both sides, so only the layout differs. "
     "Undetermined and don't-know labels are in orange. Nothing is applied yet.</p></header><nav>"]
o += [f'<a href="#p{p[0]}">{p[0]}. {E(p[1].split(":")[0])}</a>' for p in P] + ['<a href="#und">Undetermined rows</a></nav>']
for no, title, legs, prop, kind, what, issue, rec in P:
    lr, lc = size(*[L[t] for t in legs])
    pr, pc = size(prop)
    left = "".join(render(L[t]) for t in legs)
    o.append(f'<section id="p{no}"><div class="kind">{E(kind)}</div><h2><span class="no">{no}</span>{E(title)}</h2>'
             f'<div class="meta"><div><b>What changes</b>{E(what)}</div><div><b>Open point</b>{E(issue)}</div><div class="rec"><b>My recommendation</b>{E(rec)}</div></div>'
             f'<div class="sbs"><div class="side"><h3>Legacy ({len(legs)} table{"s" if len(legs) > 1 else ""})</h3><div class="sz">{lr} rows, up to {lc} columns</div><div class="scroll">{left}</div></div>'
             f'<div class="side"><h3>Proposal</h3><div class="sz">{pr} rows, {pc} columns</div><div class="scroll">{render(prop, nlab=1 if prop.get("hd") and prop["hd"][-1][0] != "Example lead" else None)}</div></div></div></section>')
o.append('<section id="und"><div class="kind">labels</div><h2><span class="no">U</span>Undetermined, don\'t know and no-response rows and columns</h2>'
         '<p class="small">Seven different wordings are used today: Undetermined, Don\'t know, No answer, No response or don\'t know, Don\'t know or no response, Not reported, No information. '
         'Proposal: one wording, <b>Don\'t know or no response</b>, always the last row or column of its block, and a specific label only where it means something else (set of Recommendations not identified, region not reported). '
         'Value = the 2026 figure (or the column total for columns).</p><table class="und"><tr><th>Table</th><th>Row or column</th><th>Label now</th><th>2026</th><th>Proposal</th></tr>')
seen = set()
for tid, kind, lab, v in UND:
    p = PROPOSE_UND.get(tid, "Keep; one wording ('Don't know or no response').") if tid not in seen else ""
    seen.add(tid)
    o.append(f"<tr><td>{E(tid)}</td><td>{kind}</td><td>{E(lab)}</td><td>{E(v)}</td><td>{E(p)}</td></tr>")
o.append("</table></section></body></html>")
open(OUT, "w", encoding="utf-8").write("".join(o))
# one page per proposal for the portal's review panel (tables/review/vN.html, vU.html)
rdir = os.path.join(os.path.dirname(OUT), "review"); os.makedirs(rdir, exist_ok=True)
page = "".join(o)
head_ = page[:page.index("<header>")]
for m in re.finditer(r'<section id="(p\d+|und)">.*?</section>', page, flags=re.S):
    k = m.group(1)
    fn = "vU.html" if k == "und" else "v" + k[1:] + ".html"
    open(os.path.join(rdir, fn), "w", encoding="utf-8").write(head_ + "<style>section{margin:6px}</style>" + m.group(0) + "</body></html>")
print("wrote", OUT, len(P), "proposals,", len(UND), "undetermined entries")

# ---------------------------------------------------------------- one page per item and version (portal drop-downs)
VERS = {"leg0": "Legacy (30 Nov)", "now": "Latest version", "v2": "Proposed change", "altA": "Alternative A (merged, house style)"}
NOW_IDS = {"1": ["1.4.a"], "2": ["1.5"], "3": ["2.3"], "4": ["2.7"], "5": ["2.8"], "6": ["2.9"], "7": ["2.10"], "8": ["2.10"], "9": ["2.4"], "10": ["6.1"]}   # 2 Dec 2026: 2.5-2.10 renumbered 2.6-2.11
ALT_IDS = {"1": ["1.4.a"], "2": ["1.5"], "3": ["2.3"], "4": ["2.6"], "5": ["2.7"], "6": ["2.8"], "7": ["2.9"], "8": ["2.9"], "9": ["2.12"], "10": ["6.1"]}
def vpage(title, body):
    return (f"<!doctype html><html lang='en'><head><meta charset='utf-8'><title>{E(title)}</title><style>{CSS} body{{background:#fff}} .vh{{font:700 12px Arial;color:#555;margin:6px 8px}}</style></head>"
            f"<body><div class='vh'>{E(title)}</div><div style='padding:0 8px 10px'>{body}</div></body></html>")
avail = {}
for no, title, legs, prop, kind, what, issue, rec in P:
    vid = "v" + no; avail[vid] = []
    pages = {"leg0": "".join(render(L[t]) for t in legs), "v2": render(prop, nlab=1 if prop.get("hd") and prop["hd"][-1][0] != "Example lead" else None)}
    if NOW:
        ids = [t for t in NOW_IDS[no] if os.path.exists(os.path.join(NOW, f"ar.{t}.html"))]
        if ids: pages["now"] = "".join(render(load(NOW, t)) for t in ids)
    ids = [t for t in ALT_IDS[no] if os.path.exists(os.path.join(ALT, f"ar.{t}.html"))]
    if ids: pages["altA"] = "".join(render(load(ALT, t)) for t in ids)
    for k, body in pages.items():
        open(os.path.join(rdir, f"{vid}_{k}.html"), "w", encoding="utf-8").write(vpage(f"{VERS[k]}: {title}", body))
        avail[vid].append(k)
# print pages per item: Legacy as on 30 Nov (first Legacy print), version 2 (actual once applied, else estimate)
# print pages per item: Legacy (first Legacy print, 30 Nov), latest version (current print, actual), proposed change (actual when applied, else estimate)
PAGES = {"v1": [3, 2, 2, False], "v2": [2, 1, 1, False], "v3": [2, 1, 1, False], "v4": [2, 1, 1, False], "v5": [2, 1, 1, False], "v6": [2, 1, 2, False],
         "v7": [2, 0, 0, False], "v8": [1, 1, 1, False], "v9": [6, 1, 1, False], "v10": [1, 1, 1, False], "vu": [0, 0, 0, True]}   # v7: 2.14.b/c now inside 2.9 (V8)
json.dump({"versions": VERS, "avail": avail, "pages": {k: {"leg0": a, "now": n, "v2": b, "estimate": e} for k, (a, n, b, e) in PAGES.items()},
           "pages_total": {"leg0": 58, "now": 43, "if_all_v2": 43, "note": "Legacy print as on 30 Nov: 58 pages; GAIN Tables 2025: 38 pages"}},
          open(os.path.join(rdir, "versions.json"), "w"), indent=1)
print("version pages:", sum(len(v) for v in avail.values()))
