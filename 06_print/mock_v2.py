"""Mock-ups (1 Dec 2026): a regional profile restyled with Annual Report and tracker visuals, and long tables with lead as columns.

usage: python3 mock_v2.py <tables dir> <analysis_ready_group_roster.csv> [region code, default AU]
Writes <tables dir>/mockups_v2.html. Reuses build_print2026.py for data, maps, charts and CSS.
"""
import csv, json, math, os, re, sys
import importlib.util

HERE = os.path.dirname(os.path.abspath(__file__))
spec = importlib.util.spec_from_file_location("bp", os.path.join(HERE, "build_print2026.py"))
bp = importlib.util.module_from_spec(spec); spec.loader.exec_module(bp)
esc, FONT = bp.esc, bp.FONT
C_DARK, I_DARK, CSO = bp.C_DARK, bp.I_DARK, "#f2b36b"

tdir, csvp = sys.argv[1], sys.argv[2]
CODE = sys.argv[3] if len(sys.argv) > 3 else "AU"
roster = [r for r in csv.DictReader(open(csvp, encoding="utf-8-sig")) if r.get("g_exclude", "0") != "1"]
yrs = sorted({int(r["year"]) for r in roster if r.get("year", "").isdigit()})
F, L = yrs[0], yrs[-1]
bp.G.update(L=L, F=F, csv=csvp, all=roster, rows=[r for r in roster if r["year"] == str(L)])


# ---------------------------------------------------------------- tracker-style dot units
def svg_dots(rows_, cats, W=128, per=None, d=3.4):
    """One dot per example (tracker style): filled blue country-led, teal institution-led, amber CSO/other;
    a hollow dot = not using the Recommendations. cats: [(label, predicate)]."""
    per = per or 16
    lead_col = {"country": C_DARK, "institution": I_DARK, "cso": CSO}
    lines = []
    for lab_, pred in cats:
        ex = [r for r in rows_ if pred(r)]
        ex.sort(key=lambda r: (["country", "institution", "cso"].index(bp._lead(r)) if bp._lead(r) in ("country", "institution", "cso") else 3, not bp._is1(r, "PRO09")))
        lines.append((lab_, ex))
    lw, gap = 50, 0.5
    per = per if d == 3.4 else int((W - lw - 8) / (d + gap))
    nrows = sum(max(1, math.ceil(len(ex) / per)) for _, ex in lines)
    H = nrows * (d + gap) + len(lines) * 2.2 + 2
    o = [f'<svg viewBox="0 0 {W} {H:.1f}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>']
    y = 1
    for lab_, ex in lines:
        o.append(f'<text x="{lw - 2}" y="{y + d - 0.6:.1f}" font-size="4.6" fill="#333" text-anchor="end">{esc(lab_)}</text>')
        for k, r in enumerate(ex):
            cx = lw + (k % per) * (d + gap) + d / 2
            cy = y + (k // per) * (d + gap) + d / 2
            col = lead_col.get(bp._lead(r), "#9aa3b2")
            if bp._is1(r, "PRO09"):
                o.append(f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{d / 2 - 0.15:.2f}" fill="{col}"/>')
            else:
                o.append(f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{d / 2 - 0.45:.2f}" fill="#fff" stroke="{col}" stroke-width="0.6"/>')
        last = lw + min(len(ex), per) * (d + gap) + 1.2
        o.append(f'<text x="{last:.1f}" y="{y + d - 0.6:.1f}" font-size="4.6" font-weight="700" fill="#1d2c5b">{len(ex)}</text>')
        y += max(1, math.ceil(len(ex) / per)) * (d + gap) + 2.2
    o.append("</svg>")
    return "".join(o)


DOT_KEY = ('<div class="pflg dotkey" style="font-size:6pt;line-height:1.5"><span class="d" style="background:%s"></span>Country-led<span class="d" style="background:%s"></span>Institution-led'
           '<span class="d" style="background:%s"></span>CSO-led or other<span class="d hol"></span>Not using the Recommendations</div>') % (C_DARK, I_DARK, CSO)


def donut_recs(r26):
    """Annual Report Figure 3: outer ring = which Recommendations, inner ring = lead of the examples using them."""
    use = [r for r in r26 if bp._is1(r, "PRO09")]
    cols = {"IRRS": ("IRRS", "#1d2c5b"), "IRIS": ("IRIS", "#0f4fae"), "IROSS": ("IROSS", "#5a7cf2"),
            "Mixed": ("Mixed", "#b9bec7"), "Undetermined": ("Undetermined*", "#9a9ea6")}
    from collections import Counter
    rc = Counter(bp._rec_cat(r) for r in use)
    outer = [(cols[k][0], rc.get(k, 0), cols[k][1]) for k in cols]
    lc = Counter(bp._lead(r) for r in use)
    inner = [("Country-led", lc.get("country", 0), "#ee6b6b"), ("Institution-led", lc.get("institution", 0), "#62c9cf")]
    if lc.get("cso"):
        inner.append(("CSO-led or other", lc["cso"], CSO))
    svg, _ = bp.svg_donut(outer, inner, W=300, H=170)
    return svg, len(use)


# ---------------------------------------------------------------- profile page v2
def profile_v2(code):
    p, mem = bp.load_bodies()
    body = next(b for b in bp.BODIES if b[0] == code)
    _, name, short, grp = body
    members = mem[code]
    f = bp.profile_figures(members, roster, F, L)
    html = bp.profile_page(code, name, short, grp, members, f, F, L, 1, True)
    ms = set(members)
    r26 = [r for r in roster if bp._cty(r) in ms and r["year"] == str(L)]
    ch = f["ch"]
    trend, _ = bp.svg_pills([(str(y), [(a, c, bp.C_LIGHT, C_DARK)]) for y, a, c in f["trend"]],
                            [("All examples", C_DARK, "ring"), ("Country-led", C_DARK, "dot")], W=170, H=100)
    dn, nuse = donut_recs(r26)
    src = [(k, (lambda k: (lambda r: bp._src_name(r) == k))(k)) for k in bp.SRC_ORDER if any(bp._src_name(r) == k for r in r26)]
    pops = [(lab_, (lambda k: (lambda r: bp._is1(r, f"PRO07.{k}")))(k)) for k, lab_ in bp.POPS]
    wa = lambda k: "examples with an answer" if ch[k][0] != f["n"] else ""
    cells = [
        f'<div class="pfc"><h3>Examples per year, {F}–{L}</h3><div class="pfn">all examples and country-led examples</div>{trend}</div>',
        f'<div class="pfc"><h3>Use of the Recommendations, {L}</h3><span class="dtag abs">P1 · choose in portal</span><div class="pfn">{nuse} of {f["n"]} examples used them · outer ring: which ones; inner ring: who led</div>{dn}</div>',
        f'<div class="pfc"><h3>Main data source or tool, {L}</h3><span class="dtag abs">P2 · choose in portal</span><div class="pfn">n = {f["n"]} · each dot is an example</div>{svg_dots(r26, src)}{DOT_KEY}</div>',
        f'<div class="pfc"><h3>Populations covered, {L}</h3><span class="dtag abs">P2 · choose in portal</span><div class="pfn">n = {f["n"]} · each dot is an example; several answers possible</div>{svg_dots(r26, pops, d=2.5)}</div>',
        bp._mini("Phase of the example", *ch["phase"], wa("phase"), L),
        bp._mini("Uses of the results (top uses)", *ch["uses"], wa("uses"), L, multi=True),
        bp._cell(("Partnerships", *ch["part"], wa("part"), L),
                 ("", *ch["support"], "examples answering on support", L, dict(sub="Support from partners", multi=True))),
        bp._mini("Sources of financing", *ch["fin"], wa("fin"), L, multi=True),
        bp._cell(("Challenges faced", *ch["chal_any"], wa("chal_any"), L),
                 ("", *ch["chal"], "examples naming them", L, dict(sub="Main challenges (top 3)", multi=True))),
    ]
    html = re.sub(r'<div class="pfgrid3">.*?</div><div class="foot">', lambda m: f'<div class="pfgrid3">{"".join(cells)}</div><div class="foot">', html, count=1, flags=re.S)
    return html


# ---------------------------------------------------------------- tables with lead as columns
def load_table(tid):
    idx = {m["id"]: m for m in json.load(open(os.path.join(tdir, "index.json"), encoding="utf-8"))["tables"]}
    m = idx[tid]
    bp.B.CUR_TABLE[0] = tid
    return m, bp.B.Table(m, os.path.join(tdir, os.path.basename(m["file"])))


LEADS = [("country", "Country-led"), ("institution", "Institution-led"), ("cso", "CSO-led or other"), ("overall", "All examples")]   # order asked 1 Dec 2026


def pivot(tid, cols=None, note=""):
    m, t = load_table(tid)
    cols = cols or list(t.cols)
    data = [r for r in t.rows if r.kind == "data"]
    lead_of = lambda g: next((k for k, _ in LEADS if k in (g or "").lower()), None)
    present = [k for k, _ in LEADS if any(lead_of(r.group) == k for r in data)]
    labels = list(dict.fromkeys(bp.lab(r) for r in data if lead_of(r.group) in present))
    labels = [x for x in labels if x.lower().strip() != "total"] + [x for x in labels if x.lower().strip() == "total"]
    val = {(lead_of(r.group), bp.lab(r)): r for r in data}
    head1 = '<th rowspan="2" class="lab">' + esc({"2.6": "Challenge", "2.7": "Challenge with the Recommendations", "6.1": "Main data source or tool"}.get(tid, "")) + "</th>"
    head1 += "".join(f'<th colspan="{len(cols)}" class="grp">{esc(dict(LEADS)[k])}</th>' for k in present)
    head2 = "".join("".join(f'<th class="{"y26" if str(c) == str(L) else "tot" if str(c).lower().startswith("total") else ""}">{esc(bp.B.disp(c) if hasattr(bp.B, "disp") else c)}</th>' for c in cols) for _ in present)
    body = []
    for lb in labels:
        tds = []
        for k in present:
            r = val.get((k, lb))
            for c in cols:
                v = t.v(r, c) if r is not None else None
                cls = "y26" if str(c) == str(L) else "tot" if str(c).lower().startswith("total") else ""
                tds.append(f'<td class="{cls}">{"–" if v is None else int(v) if float(v).is_integer() else v}</td>')
        strong = ' class="sum"' if re.match(r"(total|challenges faced|no challenges|no response)", lb.lower()) else ""
        body.append(f"<tr{strong}><td class=\"lab\">{esc(bp.B.disp(lb) if hasattr(bp.B, 'disp') else lb)}</td>{''.join(tds)}</tr>")
    title = bp.clean_title(t) if hasattr(bp, "clean_title") else m["title"]
    before = len(data)
    return (f'<div class="mk"><div class="mkh"><b>Table {esc(tid)}</b> {esc(m["title"])}</div>'
            f'<div class="mkn"><span class="dtag">Table {esc(tid)} · choose Keep, Keep with lead as columns, Move to annex or Cut in the portal</span><br>Now: {before} rows in {len(present)} stacked blocks by lead. Mock-up: {len(labels)} rows, lead as column groups. {esc(note)}</div>'
            f'<table class="piv"><thead><tr>{head1}</tr><tr>{head2}</tr></thead><tbody>{"".join(body)}</tbody></table></div>')


PIV_CSS = """
.mk { margin: 0 0 7mm; }
.mkh { font-size: 10pt; color: var(--navy); font-weight: 800; margin-bottom: 1mm; }
.mkn { font-size: 7.4pt; color: #6a7486; margin-bottom: 2mm; }
table.piv { border-collapse: collapse; width: 100%; font-size: 7.2pt; }
table.piv th { background: #68cdd1; color: #0d1b3e; font-weight: 800; padding: 1.2mm 1mm; text-align: center; border: .2mm solid #fff; }
table.piv th.lab { text-align: left; width: 34%; }
table.piv th.grp { background: #1d2c5b; color: #fff; }
table.piv th.y26 { background: #f4c9c9; } table.piv th.tot { background: #d5e2f6; }
table.piv td { padding: .9mm 1mm; text-align: center; border-bottom: .2mm solid #e3e7ee; }
table.piv td.lab { text-align: left; }
table.piv td.y26 { background: #fbe9e9; } table.piv td.tot { background: #edf3fc; }
table.piv tr.sum td { font-weight: 700; }
.dtag { display: inline-block; background: #e15b62; color: #fff; font-size: 6.4pt; font-weight: 800; border-radius: 1.2mm; padding: .2mm 1.4mm; margin: 0 0 .6mm 1mm; vertical-align: .3mm; letter-spacing: .02em; }
.pfc { position: relative; } .dtag.abs { position: absolute; right: 0; top: -3.3mm; margin: 0; }
.mkintro { font-size: 9pt; line-height: 1.45; margin: 0 0 5mm; }
.mkintro li { margin-bottom: 1mm; }
.dotkey .d { display: inline-block; width: 2.2mm; height: 2.2mm; border-radius: 50%; margin: 0 1mm 0 2.5mm; vertical-align: -0.3mm; }
.dotkey .d.hol { background: #fff; border: .25mm solid #3d6cc0; }
"""

intro = ('<div class="bandwrap pfband">' + bp.waves() + '<div class="sech cond">Mock-ups for discussion</div>'
         '<h2 class="ttl">Long tables: lead as columns</h2></div>'
         '<div class="mkintro"><p>Checked all 34 tables for blocks repeated by lead (all, country-led, institution-led, CSO-led or other):</p><ul>'
         '<li><b>Fit as columns:</b> 2.6 and 2.7 (2024, 2025, 2026 and Total under each lead: 12 numeric columns; both drop from two pages to one) and 6.1 (one count per lead).</li>'
         '<li><b>Fit, small gain:</b> 2.2, 2.3, 2.4 and 5.2 (already one page; columns save half the rows).</li>'
         '<li><b>Where to choose:</b> in the portal, GAIN tables tab: every table has a selection bar under its title (Keep, Move to annex, Cut, and Keep with lead as columns for the seven tables above); '
         'the mock-up decisions P1 (ring chart), P2 (one dot per example) and P3 (profiles in the publication) are at the bottom of the table list. Red tags in these pages mark each decision.</li>'
         '<li><b>Too wide:</b> 1.1–1.3, 1.6, 3.1 (seven year columns: 21 or 28 columns under three or four leads), 2.10 (long headers), '
         '2.12.a/b, 2.13, 2.14.a and 2.15 (already eight to eleven columns).</li></ul></div>')
pages = [profile_v2(CODE).replace("Draft text: check before publication", "Mock-up: Annual Report and tracker visuals"),
         bp.sheet(intro + pivot("2.6", note="Totals of all examples include CSO-led and other examples."), page=2, cls="", draft="Mock-up"),
         bp.sheet(pivot("2.7", note="In the R table, the rows Challenges faced / No challenges / No response exist only for country-led examples: to fix in AR.2.7 if this layout is kept.") + pivot("6.1", note="One count per lead: the year column is the same for all."), page=3, cls="", draft="Mock-up")]
doc = f"""<!doctype html><html lang="en" class="show-dm"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>GAIN {L} mock-ups: profiles and tables</title><style>{bp.CSS}{PIV_CSS}</style></head><body>
<label class="toolbar"><input type="checkbox" id="dmtoggle" checked> Show draft marks</label>
{''.join(pages)}
{bp.JS}
</body></html>"""
open(os.path.join(tdir, "mockups_v2.html"), "w", encoding="utf-8").write(doc)
print("wrote", os.path.join(tdir, "mockups_v2.html"))
