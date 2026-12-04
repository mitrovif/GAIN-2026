#!/usr/bin/env python3
"""Build the print version of GAIN Tables 2026 in the look of the published GAIN Tables 2025.

Usage:  python3 build_print2026.py <tables dir> <analysis_ready_group_roster.csv>

Reads <tables dir>/index.json and the flextable files ar.<id>.html, and writes
<tables dir>/print.html: one self-contained A4 page set (cover, inside cover, contents,
introduction, Sections 1-6 with one table per page, maps, annexes, back cover).
Each table page carries a drafted key message and body generated from the table's own
figures. Draft marks are shown on screen behind a "Show draft marks" toggle and are never printed.

Standard library only. Table parsing and the wording map come from build_print.py
(same folder), which is imported but not changed. No external requests: all graphics
are inline SVG; the world map is drawn from vendor/countries-110m.json at build time.
"""
import csv, html, json, math, os, re, sys

HERE = os.path.dirname(os.path.abspath(__file__))
sys.path.insert(0, HERE)
import build_print as B  # noqa: E402  (table parser, wording map)

# Keep the row order of the exported tables: they are already ordered, and 1.4.b / 2.2
# have sub-totals that must not be moved.
B.Table._reorder_rows = lambda self: None
B.EXACT.update({
    "populations of interest only": "Refugees, IDPs or stateless persons only",
    "stateless only": "Stateless persons only", "stateless": "Stateless persons",
    "cso led examples": "CSO-led or other examples",
    "cso-led or other examples": "CSO-led or other examples",
    "overall": "All examples", "overall examples": "All examples",
    "overall country-led examples using the recommendations": "Country-led examples using the Recommendations",
    "united nations high commissioner for refugees (unhcr)": "United Nations High Commissioner for Refugees (UNHCR)",
    "international organization for migration (iom)": "International Organization for Migration (IOM)",
    "united nations population fund (unfpa)": "United Nations Population Fund (UNFPA)",
    "joint data center on forced displacement (jdc)": "World Bank–UNHCR Joint Data Center on Forced Displacement (JDC)",
    "egriss annual report": "EGRISS Annual Report", "revised compilers' manual": "Revised Compilers' Manual",
    "gain tables": "GAIN Tables", "gain survey data": "GAIN Survey data",
    "progress of global refugee forum (grf) pledges": "Progress of Global Refugee Forum (GRF) pledges",
    "relation of the example to the organization's grf pledges": "Relation of the example to the organization's GRF pledges",
})

NAVY, TEAL, BLUE, ROYAL = "#1d2c5b", "#62c9cf", "#3b6fc0", "#3a67b8"
LBLUE, PINK, BAND = "#dde8f8", "#f3cccc", "#f3f7fd"
QA = []
FAILED = []


def qa(tid, msg):
    QA.append((tid, msg))


def esc(s):
    return html.escape(str(s), quote=True)


# ============================================================================
# 1. Numbers in words (UN Editorial Manual)
# ============================================================================
ONES = ("zero one two three four five six seven eight nine ten eleven twelve thirteen fourteen "
        "fifteen sixteen seventeen eighteen nineteen").split()
TENS = "_ _ twenty thirty forty fifty sixty seventy eighty ninety".split()


def words(n):
    n = int(n)
    if n < 20:
        return ONES[n]
    if n < 100:
        return TENS[n // 10] + ("-" + ONES[n % 10] if n % 10 else "")
    if n < 1000:
        return ONES[n // 100] + " hundred" + (" and " + words(n % 100) if n % 100 else "")
    return f"{n:,}"


def N(x):
    """A count. Rendered in words (1-9) or figures by fin(), using the series rule."""
    if x is None:
        raise ValueError("missing value")
    return "\x01%d\x02" % int(round(x))


def pc(a, b):
    if not b:
        raise ValueError("share of zero")
    return f"{int(100 * a / b + 0.5)} per cent"


def of(a, b, noun=""):
    return f"{N(a)} of {N(b)}{' ' + noun if noun else ''} ({pc(a, b)})"


def cap(s):
    for i, ch in enumerate(s):
        if ch.isalpha():
            return s[:i] + ch.upper() + s[i + 1:]
        if ch == "\x01":
            return s
    return s


def fin(s):
    """Apply the number rules to one sentence."""
    nums = [int(m) for m in re.findall(r"\x01(\d+)\x02", s)]
    big = any(v >= 10 for v in nums)
    s = re.sub(r"\x01(\d+)\x02", lambda m: f"{int(m.group(1)):,}" if (big or int(m.group(1)) >= 10) else words(m.group(1)), s)
    m = re.match(r"^(\d[\d,]*)\b(.*)$", s, re.S)
    if m:  # never start a sentence with a figure
        s = words(int(m.group(1).replace(",", ""))) + m.group(2)
    s = cap(s.strip())
    s = re.sub(r"\s+", " ", s).replace(" ,", ",")
    if not s.endswith((".", "?", "!")):
        s += "."
    return s


def para(*sents):
    return " ".join(fin(x) for x in sents if x)


def join(xs):
    xs = [x for x in xs if x]
    if not xs:
        return ""
    return xs[0] if len(xs) == 1 else ", ".join(xs[:-1]) + " and " + xs[-1]


def chg(cur, prev, py=None, ly=None):
    """'rose from 22 in 2025 to 29 in 2026' and similar (2025 sentence patterns)."""
    yrs = py is not None
    fr = (lambda a, b: f"from {N(a)} in {py} to {N(b)} in {ly}") if yrs else (lambda a, b: f"from {N(a)} to {N(b)}")
    if prev is None:
        return f"stood at {N(cur)}" + (f" in {ly}" if yrs else "")
    if cur == prev:
        return f"remained stable at {N(cur)}"
    if prev > 0 and cur > 2 * prev and cur - prev >= 5:
        return "more than doubled, " + fr(prev, cur)
    if prev >= 3 and cur == 2 * prev:
        return "doubled, " + fr(prev, cur)
    if prev >= 6 and cur * 2 <= prev:
        return "fell sharply, " + fr(prev, cur)
    return ("rose " if cur > prev else "declined ") + fr(prev, cur)


def rank(pairs, drop_zero=True):
    ps = [(a, b) for a, b in pairs if b is not None and (b > 0 or not drop_zero)]
    return sorted(ps, key=lambda x: -x[1])


def groups_of(pairs):
    out = []
    for name, v in rank(pairs):
        if out and out[-1][1] == v:
            out[-1][0].append(name)
        else:
            out.append(([name], v))
    return out


def gphr(g, fmt="({v})"):
    names, v = g
    if len(names) == 1:
        return f"{names[0]} " + fmt.format(v=N(v))
    return f"{join(names)} " + fmt.format(v=N(v) + " each")


def ranked(pairs, k=3, fmt="({v})"):
    """'A (n), followed by B (m) and C (k)', grouping ties."""
    gs = groups_of(pairs)[:k]
    if not gs:
        raise ValueError("nothing to rank")
    s = gphr(gs[0], fmt)
    if len(gs) > 1:
        s += ", followed by " + join([gphr(g, fmt) for g in gs[1:]])
    return s


def lead(pairs, sing, plur, k=3):
    """'the most common X was A (n), followed by ...' or 'the most common Xs were A and B (n each), ...'."""
    gs = groups_of(pairs)[:k]
    if not gs:
        raise ValueError("nothing to rank")
    head = (f"{sing} was " if len(gs[0][0]) == 1 else f"{plur} were ") + gphr(gs[0])
    if len(gs) > 1:
        head += ", followed by " + join([gphr(g) for g in gs[1:]])
    return head


def top1(pairs):
    r = rank(pairs)
    if not r:
        raise ValueError("nothing to rank")
    return r[0]


# ============================================================================
# 2. Table access (loose, keyword based)
# ============================================================================
def _match(text, spec):
    text = text.lower().replace("’", "'")
    if isinstance(spec, str):
        return re.search(spec, text) is not None
    inc, exc = spec if isinstance(spec, tuple) else (spec, [])
    return all(k in text for k in inc) and not any(e in text for e in exc)


def rows(t, grp=None):
    out = []
    for r in t.rows:
        if r.kind != "data":
            continue
        if grp is not None and not _match(r.group or "", grp):
            continue
        out.append(r)
    return out


def lab(r):
    return (r.labs[-1] or r.label).strip()


def find(t, spec, grp=None):
    for r in rows(t, grp):
        if _match(lab(r), spec):
            return r
    raise LookupError(f"row {spec!r} in group {grp!r} not found")


def V(t, r, col):
    v = t.v(r, col)
    return 0 if v is None else v


def Vn(t, r, col):
    return t.v(r, col)


def is_total(r):
    return re.fullmatch(r"(sub)?total", lab(r).lower().strip("* ")) is not None


def named(t, rs, col, namer, skip=r"^(total|other|don't know|not labelled|undetermined)"):
    return [(namer(lab(r)), V(t, r, col)) for r in rs if not re.search(skip, lab(r).lower().strip("* "))]


# label -> phrase in running text
TX = {
    "survey": "surveys", "census": "censuses", "administrative data": "administrative data",
    "data integration": "data integration", "non-traditional": "non-traditional data sources",
    "tools and other": "Tools and Other", "workshop/training": "workshops and trainings",
    "guidance/toolkit": "guidance and toolkits", "strategy": "strategies", "other": "other sources",
    "africa": "Africa", "americas": "the Americas", "asia and oceania": "Asia and Oceania", "europe": "Europe",
    "middle east": "the Middle East", "north america": "North America", "south america": "South America",
    "asia": "Asia", "oceania": "Oceania", "region or country not reported": "an unreported region",
    "statistical framework/population group": "the statistical framework or population group",
    "recommendations on data sources": "recommendations on data sources",
    "institutional or sectoral strategy": "institutional or sectoral strategy",
    "lack of further guidance (not sufficient methodological information)": "lack of further guidance",
    "lack of clarity (on how to implement)": "lack of clarity on how to implement",
    "lack of training and capacity building opportunities": "lack of training and capacity-building opportunities",
    "global": "global", "regional": "regional", "national": "national", "country": "national",
    "irrs": "the IRRS", "iris": "the IRIS", "iross": "the IROSS", "egriss annual report": "the EGRISS Annual Report",
    "revised compilers' manual": "the revised Compilers' Manual", "gain tables": "GAIN Tables",
    "webinars, recordings and e-learning": "webinars, recordings and e-learning",
    "external publications showcasing the recommendations": "external publications showcasing the Recommendations",
    "forced to flee": "“forced to flee”", "habitual residency": "habitual residency",
    "crossing a border": "crossing a border", "citizenship": "citizenship",
    "international protection": "international protection",
    "united nations high commissioner for refugees (unhcr)": "UNHCR",
    "international organization for migration (iom)": "the International Organization for Migration (IOM)",
    "world bank": "the World Bank",
    "united nations population fund (unfpa)": "the United Nations Population Fund (UNFPA)",
    "joint data center on forced displacement (jdc)": "the World Bank–UNHCR Joint Data Center on Forced Displacement (JDC)",
    "increased general knowledge of statistics on refugees, idps and stateless persons":
        "increased general knowledge of statistics on refugees, IDPs and stateless persons",
    "supported training or capacity-building initiatives": "support to training or capacity-building initiatives",
    "aided in effective dissemination of information": "aided dissemination of information",
    "states": "States", "international organizations": "international organizations",
    "civil society organizations": "civil society organizations",
}


def tx(s):
    k = s.replace("’", "'").strip().strip("*").strip().lower()
    if k in TX:
        return TX[k]
    return B.lc(B.disp(s.strip("* "))).rstrip("*")


def short_org(s):
    k = s.lower()
    for a in ("UNHCR", "IOM", "UNFPA", "JDC"):
        if a.lower() in k:
            return a if a in ("UNHCR", "IOM", "UNFPA") else "the JDC"
    return tx(s)


def years(t):
    L = max(t.years) if t.years else G["L"]
    ys = [y for y in t.years if y < L]
    P = (L - 1) if (L - 1) in t.years else (max(ys) if ys else None)
    return L, P


XREF = lambda s: f"[[{s}]]"  # cross-reference marker, rendered in teal
DASH = "[[the interactive GAIN dashboard]]"
REC1 = "the International Statistical Recommendations developed by EGRISS"


# ============================================================================
# 3. Drafted text, one function per table: returns (key message, [paragraphs])
# ============================================================================
def t_1_1(t):
    L, P = years(t)
    ca = find(t, (["overall", "country-led"], ["using"]))
    cu = find(t, ["overall", "country-led", "using"])
    ia = find(t, (["overall", "institution-led"], ["using"]))
    iu = find(t, ["institution-led", "using"], ["overall"])
    dk = find(t, ["know"], ["country"])
    c, cp, i, ip = V(t, ca, L), V(t, ca, P), V(t, ia, L), V(t, ia, P)
    u, up, w, wp = V(t, cu, L), V(t, cu, P), V(t, iu, L), V(t, iu, P)
    key = (f"In {L}, {pc(u, c)} of country-led and {pc(w, i)} of institution-led examples applied {REC1}, "
           f"compared with {pc(up, cp).replace(' per cent', '')} and {pc(wp, ip)} in {P}, while the total number of examples reported "
           f"{chg(c + i, cp + ip, P, L)}.")
    conj = "while" if (c - cp) * (i - ip) < 0 else "and"
    p1 = para(f"A total of {N(c + i)} examples were reported in {L}: {N(c)} were led by countries (country-led) and {N(i)} by institutions "
              f"(institution-led, including international, regional and national organizations and CSO-led or other examples)",
              f"Country-led examples {chg(c, cp, P, L)}, {conj} institution-led examples {chg(i, ip, P, L)}",
              f"Of {N(c)} country-led examples reported, {N(u)} ({pc(u, c)}) used the Recommendations, compared with {of(up, cp)} in {P}",
              f"Institution-led examples using the Recommendations {chg(w, wp, P, L)}",
              f"Additionally, “don't know” responses on use of the Recommendations in country-led examples {chg(V(t, dk, L), V(t, dk, P))}",
              f"These trends can also be observed on {DASH}")
    return key, [p1]


RECNAME = {"irrs": "IRRS-only examples", "iris": "IRIS-only examples", "iross": "IROSS-only examples",
           "mixed": "examples combining more than one set of the Recommendations (mixed use)"}
RECSHORT = {"irrs": "IRRS", "iris": "IRIS", "iross": "IROSS", "mixed": "mixed use of the Recommendations"}


def _rec(t, grp, col):
    out = {}
    for r in rows(t, grp):
        k = lab(r).lower()
        if k in ("irrs", "iris", "iross", "mixed", "undetermined"):
            out[k] = V(t, r, col)
    return out


def t_1_2(t):
    L, P = years(t)
    ov, ovp = _rec(t, ["overall"], L), _rec(t, ["overall"], P)
    tot = sum(ov.values())
    rk = rank([(k, ov[k]) for k in ("irrs", "iris", "iross", "mixed") if k in ov])
    rkp = rank([(k, ovp[k]) for k in ("irrs", "iris", "iross", "mixed") if k in ovp])
    same = rk[0][0] == rkp[0][0]
    key = (f"Of the {N(tot)} examples using {REC1} in {L}, {RECNAME[rk[0][0]]} were the most numerous ({N(rk[0][1])}), "
           f"followed by {RECSHORT[rk[1][0]] + '-only' if rk[1][0] != 'mixed' else 'mixed-use'} ({N(rk[1][1])}) and "
           f"{RECSHORT[rk[2][0]] + '-only' if rk[2][0] != 'mixed' else 'mixed-use'} examples ({N(rk[2][1])})"
           + (f", the same leading pattern as in {P}." if same else f", replacing {RECNAME[rkp[0][0]].split(' (')[0]} as the most common pattern of {P}."))
    c, cp = _rec(t, ["country"], L), _rec(t, ["country"], P)
    cu = sum(c.values())
    und = c.get("undetermined", 0)
    p1 = para(f"Of {N(cu)} country-led examples using the Recommendations in {L}, {N(c['irrs'])} applied IRRS, {N(c['iris'])} IRIS, "
              f"{N(c['iross'])} IROSS and {N(c['mixed'])} a combination of the Recommendations (mixed)"
              + (f", with {N(und)} undetermined" if und else ""),
              f"Compared with {P}, country-led IRRS examples {chg(c['irrs'], cp['irrs'])}, mixed-use examples {chg(c['mixed'], cp['mixed'])} "
              f"and IRIS examples {chg(c['iris'], cp['iris'])}",
              f"For a breakdown of mixed use of the Recommendations, see {XREF('Table 1.3')}")
    i, ip = _rec(t, ["institution"], L), _rec(t, ["institution"], P)
    nm = lambda k: RECSHORT[k]
    ri, rip = rank([(nm(k), v) for k, v in i.items() if k != 'undetermined']), rank([(nm(k), v) for k, v in ip.items() if k != 'undetermined'])
    p2 = [f"Among institution-led examples, {ri[0][0]} led with {N(ri[0][1])} examples, followed by " + join([f"{a} ({N(b)})" for a, b in ri[1:3]]),
          (f"In {P}, {rip[0][0]} had led ({N(rip[0][1])}), followed by " + join([f"{a} ({N(b)})" for a, b in rip[1:3]])) if rip[0][0] != ri[0][0]
          else f"{cap(ri[0][0])} also led in {P} ({N(rip[0][1])})"]
    cso = rows(t, ["cso"])
    if cso:
        s = {lab(r).lower(): V(t, r, L) for r in cso}
        sp = sum(V(t, r, P) for r in cso)
        first = sp == 0 and not any(V(t, r, y) for r in cso for y in t.years if y < L)
        tops = top1([(nm(k), v) for k, v in s.items() if k != "undetermined"])
        p2.append(f"CSO-led or other examples{', shown separately for the first time,' if first else ''} numbered {N(sum(s.values()))}, "
                  f"most often using {tops[0].replace('mixed use', 'a mix')} ({N(tops[1])})")
    return key, [p1, para(*p2)]


COMBO = {"irrs + iris": "IRRS and IRIS combined", "irrs + iross": "IRRS and IROSS combined",
         "iris + iross": "IRIS and IROSS combined", "irrs + iris + iross": "all three Recommendations combined",
         "all 3 combined": "all three Recommendations combined"}


def _combos(t, grp, col):
    return [(COMBO.get(lab(r).lower(), tx(lab(r))), V(t, r, col)) for r in rows(t, grp) if not is_total(r)]


def t_1_3(t):
    L, P = years(t)
    tt = find(t, r"^total$", ["overall"]); ct = find(t, r"^total$", ["country"]); it = find(t, r"^total$", ["institution"])
    T, Tp = V(t, tt, L), V(t, tt, P)
    c, cp, i, ip = V(t, ct, L), V(t, ct, P), V(t, it, L), V(t, it, P)
    best = top1(_combos(t, ["overall"], L))
    key = (f"Use of {REC1} in combination with each other {'rose' if T > Tp else 'declined' if T < Tp else 'remained stable'} in {L}, "
           f"as country-led mixed-use examples {chg(c, cp)} and institution-led ones {chg(i, ip)}. "
           f"Overall, {best[0]} was the most common mixed-use combination ({N(best[1])}).")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    p1 = para(f"A total of {N(T)} examples incorporated more than one set of the Recommendations in {L}, compared with {N(Tp)} in {P}",
              f"Among country-led mixed-use examples, the most common combinations were {ranked(_combos(t, ['country'], L), 3)}",
              f"Among institution-led examples, the most common were {ranked(_combos(t, ['institution'], L), 3)}")
    ov, ovp = dict(_combos(t, ["overall"], L)), dict(_combos(t, ["overall"], P))
    cmp = [f"{k} {chg(v, ovp.get(k))}" for k, v in ov.items() if ovp.get(k) is not None and v != ovp.get(k)][:2]
    p2 = para(f"Compared with {P}, examples using {join(cmp)}" if cmp else "")
    return key, [p1] + ([p2] if p2 else [])


def _src(t, grp, use, col):
    """{source label: value} for one lead and use-of-Recommendations block (nlab 3 tables)."""
    out = {}
    for r in rows(t, grp):
        u = (r.labs[0] if len(r.labs) > 1 else "").lower()
        if (use and u.startswith("using")) or (not use and u.startswith("not")):
            if not is_total(r):
                out[lab(r)] = V(t, r, col)
    return out


def t_1_4_a(t):
    L, P = years(t)
    blocks = {}
    for g, gk in (("c", ["country"]), ("i", ["institution"])):
        u, n, up = _src(t, gk, True, L), _src(t, gk, False, L), _src(t, gk, True, P)
        upp = _src(t, gk, True, P - 1) if P - 1 in t.years else {}
        blocks[g] = (u, n, up, upp)
    cu, cn, cup, _ = blocks["c"]
    iu, inn, iup, _ = blocks["i"]
    c1, i1 = top1(cu.items()), top1(iu.items())
    cp1 = top1(cup.items())
    key = (f"Reflecting all data sources and tools cited in reported examples, {tx(c1[0])} "
           f"{'remained' if cp1[0] == c1[0] else 'became'} the most frequently reported source for country-led examples using "
           f"{REC1} ({N(c1[1])}), while {tx(i1[0])} ranked first among institution-led examples ({N(i1[1])}).")
    rk = rank(cu.items())
    s = [f"For country-led examples, {tx(rk[0][0])} ranked first, reported in {N(rk[0][1] + cn.get(rk[0][0], 0))} examples, of which "
         f"{N(rk[0][1])} used the Recommendations, compared with {N(cup.get(rk[0][0], 0))} in {P}"]
    if len(rk) > 1:
        s.append(f"{cap(tx(rk[1][0]))} followed with {N(rk[1][1] + cn.get(rk[1][0], 0))} examples, {N(rk[1][1])} of which used the Recommendations "
                 f"(compared with {N(cup.get(rk[1][0], 0))} in {P})")
    if len(rk) > 2:
        s.append(f"{cap(tx(rk[2][0]))} accounted for {N(rk[2][1] + cn.get(rk[2][0], 0))} examples, with {N(rk[2][1])} using the Recommendations")
    if len(rk) > 3:
        s.append("The remaining examples using the Recommendations involved " + join([f"{tx(a)} ({N(b)})" for a, b in rk[3:]]))
    p1 = para(*s)
    ri = rank(iu.items())
    s2 = [f"Among institution-led examples using the Recommendations, {tx(ri[0][0])} ranked first ({N(ri[0][1])}), followed by "
          + join([f"{tx(a)} ({N(b)})" for a, b in ri[1:3]]),
          f"Institution-led examples using the Recommendations and reporting {tx(ri[0][0])} {chg(ri[0][1], iup.get(ri[0][0]), P, L)}"]
    p2 = para(*s2)
    # 1 Dec 2026: Table 1.4.b (main data source, one answer) is now the column "Main source, {L}" of this table
    ms = f"Main source, {L}"
    mc, mi = _src(t, ["country"], True, ms), _src(t, ["institution"], True, ms)
    rmc, rmi = rank(mc.items()), rank(mi.items())
    p3 = para(f"Counting each example once, under its main data source or tool, {tx(rmc[0][0])} was the main source of {N(rmc[0][1])} of the "
              f"{N(sum(mc.values()))} country-led examples using the Recommendations in {L}, followed by " + join([f"{tx(a)} ({N(b)})" for a, b in rmc[1:3]]),
              f"Among institution-led examples using the Recommendations, {tx(rmi[0][0])} was most often the main source ({N(rmi[0][1])} of {N(sum(mi.values()))})",
              "An example can report more than one data source or tool, so the yearly figures add up to more than the number of examples; the main source is a single answer")
    return key, [p1, p2, p3]


def _regions(t, grp, col):
    return [(lab(r), V(t, r, col)) for r in rows(t, grp) if not is_total(r)]


def consecutive_top(t, grp, name):
    n = 0
    for y in sorted(t.years, reverse=True):
        rs = dict(_regions(t, grp, y))
        if rs and rs.get(name, -1) == max(rs.values()):
            n += 1
        else:
            break
    return n


ORD = {2: "second", 3: "third", 4: "fourth", 5: "fifth", 6: "sixth", 7: "seventh", 8: "eighth"}


def _blocks(t):
    """{sub-heading (lower case): [data rows]} for tables with heading rows (Table 1.5 since 1 Dec 2026)."""
    out, cur = {}, None
    for r in t.rows:
        if r.kind == "sub":
            cur = (r.labs[0] or "").lower()
            out[cur] = []
        elif cur is not None:
            out[cur].append(r)
    return out


def t_1_5(t):
    # 1 Dec 2026: Tables 1.5 and 1.7.a merged (countries by region and year, new countries, cumulative)
    L, P = years(t)
    F = min(t.years)
    bl = _blocks(t)
    yr = next(v for k, v in bl.items() if k.startswith("countries reporting"))
    nw = next(v for k, v in bl.items() if k.startswith("new countries"))
    al = next(v for k, v in bl.items() if k.startswith("all regions"))
    reg = lambda rs, y: [(lab(r), V(t, r, y)) for r in rs if not is_total(r)]
    tot = lambda rs: next(r for r in rs if is_total(r))
    T, Tp = V(t, tot(yr), L), V(t, tot(yr), P)
    rg, rgp = reg(yr, L), dict(reg(yr, P))
    rk = rank(rg)
    k = 0
    for y in sorted(t.years, reverse=True):
        d = dict(reg(yr, y))
        if d and d.get(rk[0][0], -1) == max(d.values()):
            k += 1
        else:
            break
    cu = next(r for r in al if "cumulative" in lab(r).lower())
    ex = next(r for r in al if lab(r).lower().startswith("examples"))
    c, cp = V(t, cu, L), V(t, cu, P)
    key = (f"{tx(rk[0][0])} {'maintained' if k > 1 else 'had'} the highest count of countries reporting examples using {REC1}"
           + (f" for the {ORD.get(k, str(k) + 'th')} consecutive year" if k > 1 else "") + f" ({N(rk[0][1])} of {N(T)} countries in {L}). "
           f"By {L}, {N(c)} countries had reported at least one such country-led example since {F}, {N(c - cp)} more than in {P}.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    p1 = para(f"In {L}, {N(T)} countries reported {N(V(t, ex, L))} country-led examples using the Recommendations; the number of countries {chg(T, Tp, P, L)}",
              f"Most countries were located in {tx(rk[0][0])} ({N(rk[0][1])} of {N(T)}), followed by " + join([f"{tx(a)} ({N(b)})" for a, b in rk[1:]]),
              f"Compared with {P}, {tx(rk[0][0])} {chg(rk[0][1], rgp.get(rk[0][0]))}, while {tx(rk[1][0])} {chg(rk[1][1], rgp.get(rk[1][0]))}")
    nl = V(t, tot(nw), L)
    nreg = rank(reg(nw, L))
    inc = [(y, V(t, tot(nw), y)) for y in t.years if y > F]
    by = max(inc, key=lambda x: x[1]) if inc else None
    p2 = para(f"{N(nl)} countries reported such an example for the first time in {L}" + (": " + join([f"{N(b)} in {tx(a)}" for a, b in nreg]) if nreg else ""),
              f"The cumulative count of countries grew from {N(V(t, cu, F))} in {F} to {N(c)} in {L}"
              + (f", with the largest annual increase in {by[0]} ({N(by[1])} countries reporting for the first time)" if by else ""))
    p3 = para(f"A country is counted once a year, however many examples it reported, so the country counts in this table differ from the example counts in {XREF('Table 1.6')}",
              f"For a visual representation of country coverage, see {XREF('Map 7.2')} and {DASH}")
    return key, [p1, p2, p3]


def moves(cur, prev):
    up = [f"{tx(k)} (from {N(prev[k])} to {N(v)})" for k, v in cur if prev.get(k) is not None and v > prev[k]]
    dn = [f"{tx(k)} (from {N(prev[k])} to {N(v)})" for k, v in cur if prev.get(k) is not None and v < prev[k]]
    out = []
    if up:
        out.append("rose in " + join(up))
    if dn:
        out.append("declined in " + join(dn))
    return " and ".join(out) if out else "were unchanged in every region"


def t_1_6(t):
    L, P = years(t)
    gu, go = ["using"], (["overall"], ["using"])
    us, ov = _regions(t, gu, L), _regions(t, go, L)
    su, so = sum(b for _, b in us), sum(b for _, b in ov)
    r1, ru = top1(ov), top1(us)
    key = f"{tx(r1[0])} reported the highest number of country-led examples in {L} overall ({N(r1[1])} of {N(so)}). "
    if ru[0] == r1[0]:
        key += f"Among those using {REC1}, the region accounted for {pc(ru[1], su)} of all country-led examples ({N(ru[1])} of {N(su)})."
    else:
        key += f"Among those using {REC1}, {tx(ru[0])} led ({N(ru[1])} of {N(su)})."
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    rk = rank(us)
    p1 = para(f"Of {N(su)} country-led examples using the Recommendations in {L}, {N(rk[0][1])} were reported in {tx(rk[0][0])}, followed by "
              + join([f"{tx(a)} with {N(b)}" for a, b in rk[1:]]),
              f"Compared with {P}, these numbers {moves(us, dict(_regions(t, gu, P)))}")
    rko = rank(ov)
    p2 = para(f"Considering all country-led examples, including those not using the Recommendations, {tx(rko[0][0])} led with {N(rko[0][1])} examples, followed by "
              + join([f"{tx(a)} ({N(b)})" for a, b in rko[1:]]),
              f"In total, country-led examples {chg(so, sum(b for _, b in _regions(t, go, P)), P, L)} (see {XREF('Table 1.1')})")
    return key, [p1, p2]


def t_1_7_b(t):
    L, P = years(t)
    ex, cy, cu = find(t, ["example"]), find(t, ["that year"]), find(t, ["cumulative"])
    srcs = [("administrative data", find(t, ["of which", "administrative"])), ("a national survey", find(t, ["of which", "survey"])),
            ("a census", find(t, ["of which", "census"]))]
    F = min(t.years)
    key = (f"By {L}, {N(V(t, cu, L))} countries had used {REC1} in a census, national survey or administrative data source since {F}; "
           f"in {L} alone, {N(V(t, cy, L))} countries did so through {N(V(t, ex, L))} examples.")
    rk = sorted(srcs, key=lambda x: -V(t, x[1], L))
    p1 = para(f"In {L}, " + join([f"{N(V(t, r, L))} countries used the Recommendations through {n}" if k == 0 else f"{N(V(t, r, L))} through {n}"
                                  for k, (n, r) in enumerate(rk)]),
              f"Compared with {P}, countries using administrative data {chg(V(t, srcs[0][1], L), V(t, srcs[0][1], P))}, those using a national survey "
              f"{chg(V(t, srcs[1][1], L), V(t, srcs[1][1], P))} and those using a census {chg(V(t, srcs[2][1], L), V(t, srcs[2][1], P))}",
              "A country can use more than one source, so these figures add up to more than the number of countries",
              "Examples that are only workshops, trainings, guidance or strategies are left out. This table is new in the 2026 edition")
    return key, [p1]


LVL = {"global": "global", "regional": "regional", "national": "national", "country": "national"}


def t_2_1(t):
    L, P = years(t)
    gu = (["using"], ["not using"])
    lv = [(LVL.get(lab(r).lower(), tx(lab(r))), V(t, r, L)) for r in rows(t, gu) if lab(r).lower() in LVL]
    lvp = {LVL.get(lab(r).lower()): V(t, r, P) for r in rows(t, gu) if lab(r).lower() in LVL}
    ut = V(t, find(t, r"^total$", gu), L)
    nt = V(t, find(t, r"^total$", ["not using"]), L)
    dk = V(t, find(t, r"^total$", ["know"]), L)
    rk = rank(lv)
    key = (f"Institution-led examples using {REC1} were implemented mostly at the {rk[0][0]} level ({N(rk[0][1])} of {N(ut)}) in {L}, "
           f"followed by the {rk[1][0]} ({N(rk[1][1])}) and {rk[2][0]} level ({N(rk[2][1])}).")
    und = next((V(t, r, L) for r in rows(t, gu) if "undetermined" in lab(r).lower()), 0)
    p1 = para(f"Of {N(ut + nt + dk)} institution-led examples reported in {L}, {N(ut)} used the Recommendations, {N(nt)} did not and for {N(dk)} the respondent did not know or did not report it (see {XREF('Table 1.1')})",
              f"Compared with {P}, the number of examples using the Recommendations " + join([f"{chg(v, lvp.get(n))} at the {n} level" for n, v in lv]),
              (lambda nl: f"Of the {N(nt)} institution-led examples not using the Recommendations, most were implemented at the {nl[0][0]} level ({N(nl[0][1])})" if nl and nl[0][1] > nt / 2
               else (f"Of the {N(nt)} institution-led examples not using the Recommendations, {N(nl[0][1])} were implemented at the {nl[0][0]} level" if nl else ""))(
                  rank([(LVL.get(lab(r).lower()), V(t, r, L)) for r in rows(t, ["not using"]) if lab(r).lower() in LVL])),
              (f"For {N(und)} examples using the Recommendations, the level of implementation was not reported" if und else ""))
    return key, [p1]


def _pop(t, grp, use, col):
    d = _src(t, grp, use, col)
    only = next((v for k, v in d.items() if "only" in k.lower()), 0)
    nat = next((v for k, v in d.items() if "national" in k.lower()), 0)
    dk = next((v for k, v in d.items() if "know" in k.lower()), 0)
    return only, nat, dk


def t_2_2(t):
    L, P = years(t)
    co, cn, cd = _pop(t, ["country"], True, L)
    io, inn, idk = _pop(t, ["institution"], True, L)
    no, nn, nd = _pop(t, ["country"], False, L)
    jo, jn, jd = _pop(t, ["institution"], False, L)
    A, Y = co + cn + cd + io + inn + idk, cn + inn
    share = Y / A
    q = [_pop(t, [g], True, P) for g in ("country", "institution")]
    Ap, Yp = sum(sum(x) for x in q), q[0][1] + q[1][1]
    key = (f"The national population was included alongside refugees, IDPs and stateless persons in {N(Y)} of {N(A)} "
           f"country- and institution-led census, survey and administrative data examples using {REC1} in {L} ({pc(Y, A)}), "
           f"compared with {N(Yp)} of {N(Ap)} ({pc(Yp, Ap)}) in {P}.")
    p1 = para("As censuses cover the national population by definition, census examples are counted as including the national population, "
              "while respondents reporting survey and administrative data examples were asked for this information explicitly",
              f"For country-led examples using the Recommendations, {N(cn)} included the national population alongside refugees, IDPs or stateless persons, while {N(co)} covered these groups only",
              f"For country-led examples not using the Recommendations, {N(nn)} included the national population and {N(no)} covered refugees, IDPs or stateless persons only",
              f"Among country-led examples using the Recommendations, those including the national population {chg(cn, _pop(t, ['country'], True, P)[1], P, L)}")
    p2 = para(f"Institution-led examples using the Recommendations showed a {'similar' if (inn > io) == (cn > co) else 'different'} pattern: {N(inn)} included the national population and {N(io)} covered refugees, IDPs or stateless persons only",
              f"For institution-led examples not using the Recommendations, {N(jn)} included the national population, while {N(jo)} covered these groups only",
              (f"Respondents did not know the coverage for {N(cd + idk + nd + jd)} examples" if cd + idk + nd + jd else ""))
    return key, [p1, p2]


def _yes(t, grp, namer):
    rs = [r for r in rows(t, grp) if not is_total(r)]
    return [(namer(lab(r)), V(t, r, "Yes"), V(t, r, "Total"), V(t, r, "No answer")) for r in rs]


def t_2_3(t):
    # 1 Dec 2026: two heading blocks (by set of the Recommendations, by main data source or tool), each by lead; former Table 2.4 merged in
    L = G["L"]
    bl = _blocks(t)
    rec = next(v for k, v in bl.items() if "recommendations" in k)
    src = next(v for k, v in bl.items() if "source" in k)
    nm = lambda s: {"mixed": "mixed use of the Recommendations"}.get(s.lower(), s + "-only examples" if s.upper() in ("IRRS", "IRIS", "IROSS") else s)
    yes = lambda rs, g, namer: [(namer(lab(r)), V(t, r, "Yes"), V(t, r, "Total"), V(t, r, "No answer")) for r in rs if _match(r.group or "", g) and not is_total(r)]
    ov, cl, il, cs = (yes(rec, g, nm) for g in (["overall"], ["country"], ["institution"], ["cso"]))
    Y, T, NA = sum(x[1] for x in ov), sum(x[2] for x in ov), sum(x[3] for x in ov)
    cy, ct, iy, it = sum(x[1] for x in cl), sum(x[2] for x in cl), sum(x[1] for x in il), sum(x[2] for x in il)
    key = (f"Respondents for {of(Y, T, 'examples')} using {REC1} were aware that the data informed a policy, strategy or programme in {L}, "
           f"with country-led examples accounting for {N(cy)} of these confirmations ({pc(cy, Y)}).")
    c1, i1 = top1([(a, b) for a, b, _, _ in cl]), top1([(a, b) for a, b, _, _ in il])
    p1 = para(f"Among country-led examples, awareness of policy use was confirmed for {of(cy, ct)}, with {c1[0]} recording the most confirmations ({N(c1[1])})",
              f"Among institution-led examples, it was confirmed for {of(iy, it)}, led by {i1[0]} ({N(i1[1])})",
              (f"CSO-led or other examples confirmed policy use in {N(sum(x[1] for x in cs))} of {N(sum(x[2] for x in cs))} cases" if cs else ""),
              f"No answer was given for {N(NA)} examples")
    so = yes(src, ["overall"], tx)
    rk = sorted([x for x in so if x[2] >= 5], key=lambda x: -x[1])
    hs = max(rk, key=lambda x: x[1] / x[2]) if rk else None
    sc = rank([(a, b) for a, b, _, _ in yes(src, ["country"], tx)])
    si = rank([(a, b) for a, b, _, _ in yes(src, ["institution"], tx)])
    p2 = para(f"By main data source or tool, policy use was confirmed most often for {rk[0][0]} ({N(rk[0][1])} of {N(rk[0][2])}), followed by "
              + join([f"{a} ({N(b)} of {N(c)})" for a, b, c, _ in rk[1:3]]),
              (f"Among sources with at least five examples, the share was highest for {hs[0]} ({pc(hs[1], hs[2])})" if hs else ""),
              f"{cap(sc[0][0])} led among country-led examples ({N(sc[0][1])}) and {si[0][0]} among institution-led examples ({N(si[0][1])})")
    p2 = p2.replace("administrative data led", "administrative data led")
    return key, [p1, p2]

def t_2_4(t):
    L = G["L"]
    cl, il = _yes(t, ["country"], tx), _yes(t, ["institution"], tx)
    c1, i1 = top1([(a, b) for a, b, _, _ in cl]), top1([(a, b) for a, b, _, _ in il])
    ct = dict((a, c) for a, _, c, _ in cl); it_ = dict((a, c) for a, _, c, _ in il)
    key = (f"Among country-led examples using {REC1}, {c1[0]} recorded the most confirmed awareness of policy use ({N(c1[1])} of {N(ct[c1[0]])}) in {L}, "
           f"while {i1[0]} ranked highest among institution-led examples ({N(i1[1])} of {N(it_[i1[0]])}).")
    rc = rank([(a, b) for a, b, _, _ in cl])
    shares = [(a, b / c, b, c) for a, b, c, _ in cl if c >= 5]
    hs = max(shares, key=lambda x: x[1]) if shares else None
    p1 = para(f"For country-led examples using the Recommendations, {rc[0][0]} led with {N(rc[0][1])} confirmed responses out of {N(ct[rc[0][0]])}, followed by "
              + join([f"{a} ({N(b)})" for a, b in rc[1:4]]),
              (f"Among sources with at least five examples, {hs[0]} showed the highest share of confirmed awareness ({pc(hs[2], hs[3])}, {N(hs[2])} of {N(hs[3])})" if hs else ""))
    ri = rank([(a, b) for a, b, _, _ in il])
    p2 = para(f"For institution-led examples using the Recommendations, {ri[0][0]} recorded {N(ri[0][1])} confirmed responses out of {N(it_[ri[0][0]])}, followed by "
              + join([f"{a} ({N(b)})" for a, b in ri[1:4]]))
    return key, [p1, p2]


def t_2_5(t):
    L = G["L"]
    ix = [i for i, c in enumerate(t.cols) if c.lower() == "total"]
    if len(ix) < 2:
        raise LookupError("two Total columns (country-led, institution-led) expected")
    comp = [r for r in rows(t) if not re.search(r"^(other|don't know)", lab(r).lower())]
    c = [(tx(lab(r)), B.num(r.vals[ix[0]]) or 0) for r in comp]
    i = [(tx(lab(r)), B.num(r.vals[ix[1]]) or 0) for r in comp]
    c1, i1 = top1(c), top1(i)
    if c1[0] == i1[0]:
        key = (f"{cap(c1[0])} was the most frequently used element of {REC1} for both country-led and institution-led examples in {L}, "
               f"selected {N(c1[1])} and {N(i1[1])} times respectively.")
    else:
        key = (f"{cap(c1[0])} was the element of {REC1} used most often in country-led examples in {L} ({N(c1[1])}), "
               f"while {i1[0]} ranked first among institution-led examples ({N(i1[1])}).")
    rc, ri = rank(c), rank(i)
    p1 = para(f"For country-led examples, {rc[0][0]} element was selected {N(rc[0][1])} times, followed by {rc[1][0]} ({N(rc[1][1])}) and {rc[2][0]} ({N(rc[2][1])})",
              f"{cap(rc[3][0])} was reported {N(rc[3][1])} times, {rc[4][0]} {N(rc[4][1])} times and {rc[5][0]} {N(rc[5][1])} times")
    p2 = para(f"For institution-led examples, {ri[0][0]} element was again selected most often ({N(ri[0][1])})" if ri[0][0] == rc[0][0]
              else f"For institution-led examples, {ri[0][0]} element was selected most often ({N(ri[0][1])})",
              f"It was followed by {ri[1][0]} ({N(ri[1][1])}) and {ri[2][0]} ({N(ri[2][1])})",
              "An example can use several components of several sets of the Recommendations, so the counts are selections, not examples")
    p1 = p1.replace("the statistical framework or population group element", "the statistical framework or population group element")
    p1 = re.sub(r"For country-led examples, (?!the statistical)([a-z])", lambda m: "For country-led examples, the " + m.group(1), p1)
    p2 = re.sub(r"examples, (?!the statistical)([a-z][^,]*?) element", lambda m: f"examples, the {m.group(1)} element", p2)
    return key, [p1, p2]


CH_SKIP = r"^(other|don't know|not labelled|no response|challenges faced|no challenges)"


def _types(t, grp, col):
    return [(tx(lab(r)), V(t, r, col)) for r in rows(t, grp) if not re.search(CH_SKIP, lab(r).lower())]


def _counts(t, L):
    f = find(t, r"^challenges faced"); n = find(t, ["no challenges"]); r = find(t, ["no response"])
    return V(t, f, L), V(t, f, L) + V(t, n, L) + V(t, r, L)


def t_2_6(t):
    L, P = years(t)
    f, a = _counts(t, L); fp, ap = _counts(t, P)
    ov, ovp = _types(t, ["overall"], L), dict(_types(t, ["overall"], P))
    o1 = top1(ov)
    same = top1(list(ovp.items()))[0] == o1[0]
    key = (("While most examples did not report challenges, " if f / a < 0.5 else "")
           + f"{o1[0]} {'remained' if same else 'were' if o1[0].endswith('s') else 'was'} the top challenge reported across the examples that did ({N(o1[1])}). "
           f"Overall, {of(f, a, 'examples')} reported challenges in {L}, compared with {of(fp, ap)} in {P}.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    c, i = _types(t, ["country"], L), _types(t, ["institution"], L)
    newc = [(a, b) for a, b in ov if b and not any(dict(_types(t, ["overall"], y)).get(a) for y in t.years if y < L)]
    p1 = para(f"For country-led examples, {lead(c, 'the most common challenge', 'the most common challenges')}",
              f"{cap(top1(c)[0])} {chg(top1(c)[1], dict(_types(t, ['country'], P)).get(top1(c)[0]), P, L)}")
    p2 = para(f"For institution-led examples, {lead(i, 'the most common challenge', 'the most common challenges')}",
              (f"{cap(join([a for a, _ in newc]))}, a type of challenge first recorded in {L}, was reported {N(sum(b for _, b in newc))} times" if newc else ""),
              "An example can report more than one challenge")
    return key, [p1, p2]


def t_2_7(t):
    L, P = years(t)
    f, a = _counts(t, L); fp, ap = _counts(t, P)
    ov = rank(_types(t, ["overall"], L))
    key = (f"Challenges related to the application of {REC1} were reported in {of(f, a, 'country-led examples')} using them in {L}, "
           f"compared with {of(fp, ap)} in {P}. {cap(ov[0][0])} and {ov[1][0]} were the two most common challenges reported in {L}.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    c, i = _types(t, ["country"], L), _types(t, ["institution"], L)
    p1 = para(f"For country-led examples, {lead(c, 'the most reported challenge', 'the most reported challenges', 2)}",
              f"For institution-led examples, {lead(i, 'the most reported challenge', 'the most reported challenges', 3)}",
              "Free-text answers were grouped into the listed types, and an example can report more than one challenge")
    p1 = re.sub(r"For institution-led examples, (.*?) were the most reported challenges", r"For institution-led examples, the most reported challenge was \1", p1)
    return key, [p1]


def t_2_8(t):
    L, P = years(t)
    a = find(t, ["all", "country-led"]); w = find(t, ["with partnerships"])
    io, no, ac = find(t, ["international"]), find(t, ["national"], None), find(t, ["academia"])
    no = next(r for r in rows(t) if "national" in lab(r).lower() and "international" not in lab(r).lower())
    A, W, Ap, Wp = V(t, a, L), V(t, w, L), V(t, a, P), V(t, w, P)
    typ = [("international organizations", V(t, io, L)), ("other national organizations", V(t, no, L))]
    rt = rank(typ)
    key = (f"Partnerships were reported in {of(W, A, 'country-led examples')} in {L}, compared with {of(Wp, Ap)} in {P}. "
           f"Partnerships with {rt[0][0]} were the most frequently reported ({N(rt[0][1])}), followed by those with {rt[1][0]} ({N(rt[1][1])}).")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    wg = (["with partnerships"], ["without"])
    reg = {}
    for r in rows(t):
        g = (r.group or "").lower()
        if r.group and lab(r) and not is_total(r) and any(k in g for k in ("partnership", "know", "response")):
            d = reg.setdefault(lab(r), [0, 0, 0])
            d[1] += V(t, r, L)
            if _match(g, wg):
                d[0] += V(t, r, L); d[2] += V(t, r, P)
    rk = sorted(reg.items(), key=lambda x: -x[1][0])
    s = [f"Analysing country-led examples using the Recommendations by region, {tx(rk[0][0])} recorded the highest number with partnerships "
         f"({N(rk[0][1][0])} of {N(rk[0][1][1])} country-led examples in the region), followed by "
         + join([f"{tx(k)} ({N(v[0])} of {N(v[1])})" for k, v in rk[1:4] if v[0]])]
    s.append(f"Compared with {P}, examples with partnerships in {tx(rk[0][0])} {chg(rk[0][1][0], rk[0][1][2])}")
    if V(t, ac, L) < 10:
        s.append(f"Partnerships with academia remained rare ({N(V(t, ac, L))})")
    out = [para(*s)]
    sup = next((v for k, v in _blocks(t).items() if "type of support" in k), None)
    if sup:   # 1 Dec 2026: type of support given by partners, all example leads (former Table 2.14.a)
        g = lambda grp, k: next(V(t, r, L) for r in sup if _match(r.group or "", grp) and _match(lab(r), k))
        wp, te, fi = g(["overall"], r"^examples with partners"), g(["overall"], ["technical"]), g(["overall"], ["financial"])
        s2 = [f"Taking all example leads together, {N(wp)} of {N(g(['overall'], r'^examples$'))} examples reported in {L} named at least one partner; "
              f"{N(te)} of them had technical support and {N(fi)} financial support from at least one partner",
              f"For country-led examples, the figures were {N(g(['country'], ['technical']))} and {N(g(['country'], ['financial']))} of {N(g(['country'], r'^examples with partners'))}, "
              f"and for institution-led examples {N(g(['institution'], ['technical']))} and {N(g(['institution'], ['financial']))} of {N(g(['institution'], r'^examples with partners'))}",
              "The type of support was asked for the first time in this edition, and a partner can give both types"]
        out.append(para(*s2))
    return key, out



DUR = [("less than 1", "in less than one year"), ("1 year and up to 3", "in one to three years"),
       ("3 years and up to 5", "in three to five years"), ("more than 5", "in more than five years"),
       ("no end", "with no planned end date"), ("undetermined", "with an undetermined duration")]


def dur_name(c):
    for k, v in DUR:
        if k in c.lower():
            return v
    return c.lower()


def t_2_10(t):
    dcols = [c for c in t.cols if c.lower() != "total"]
    def block(grp, use):
        rs = [r for r in rows(t, grp) if (r.labs[0].lower().startswith("using") == use) and not is_total(r)]
        return rs
    def dsum(rs, c):
        return sum(V(t, r, c) for r in rs)
    cl = [r for r in rows(t, ["country"]) if not is_total(r)]
    il = [r for r in rows(t, ["institution"]) if not is_total(r)]
    dc = top1([(c, dsum(cl, c)) for c in dcols]); di = top1([(c, dsum(il, c)) for c in dcols])
    allr = cl + il
    src = {}
    for r in allr:
        src[lab(r)] = src.get(lab(r), 0) + V(t, r, dc[0])
    s1 = top1(src.items())
    both = dc[0] == di[0]
    key = (f"Most examples are expected to be completed {dur_name(dc[0])}"
           + (", for both country-led and institution-led examples" if both else f" for country-led examples and {dur_name(di[0])} for institution-led examples")
           + f". {cap(tx(s1[0]))} account for the largest number of examples with this duration ({N(s1[1])} source mentions).")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    cu = block(["country"], True); iu = block(["institution"], True)
    d1 = dc[0]
    rc = rank([(tx(lab(r)), V(t, r, d1)) for r in cu])
    rcn = rank([(tx(lab(r)), V(t, r, dcols[1])) for r in cu]) if len(dcols) > 1 else []
    ne = next((c for c in dcols if "no end" in c.lower()), None)
    rne = rank([(tx(lab(r)), V(t, r, ne)) for r in cu]) if ne else []
    p1 = para(f"Among country-led examples using the Recommendations and expected to be completed {dur_name(d1)}, {rc[0][0]} were the most common source ({N(rc[0][1])}), followed by "
              + join([f"{a} ({N(b)})" for a, b in rc[1:3]]),
              (f"For those expected to take {dur_name(dcols[1]).replace('in ', '')}, {rcn[0][0]} again led ({N(rcn[0][1])})" if rcn else ""),
              (f"Where no end date was planned, {rne[0][0]} were the most frequent ({N(rne[0][1])})" if rne else ""))
    p1 = p1.replace("administrative data were", "administrative data was").replace("Tools and Other were", "Tools and Other were")
    ri = rank([(tx(lab(r)), V(t, r, d1)) for r in iu])
    p2 = para(f"For institution-led examples using the Recommendations and expected to finish {dur_name(d1)}, {ri[0][0]} accounted for the highest number ({N(ri[0][1])}), followed by "
              + join([f"{a} ({N(b)})" for a, b in ri[1:3]]),
              "Counts are source mentions for all examples reported from 2021 to 2026: an example can report more than one data source")
    return key, [p1, p2]


POS = [("migration and displacement in position", "positions covering both migration and displacement"),
       ("displacement and statelessness only", "positions covering displacement and statelessness only"),
       ("head or deputy", "heads or deputy heads of organizations whose mandate covers migration and displacement"),
       ("generic focal point", "generic focal-point positions whose scope could not be determined"),
       ("no data", "respondents with no data on their position")]


def pos_name(s):
    for k, v in POS:
        if k in s.lower():
            return v
    return tx(s)


def t_3_1(t):
    L, P = years(t)
    ov = [(pos_name(lab(r)), V(t, r, L)) for r in rows(t, ["overall"])]
    ovp = [(pos_name(lab(r)), V(t, r, P)) for r in rows(t, ["overall"])]
    T = sum(b for _, b in ov)
    o1, p1_ = top1(ov), top1(ovp)
    key = (f"In {L}, {o1[0]} accounted for the largest group of GAIN Survey examples, with {N(o1[1])} of {N(T)} ({pc(o1[1], T)})"
           + (f", as in {P}." if o1[0] == p1_[0] else f", replacing {p1_[0]}, the largest group in {P}."))
    c = [(pos_name(lab(r)), V(t, r, L)) for r in rows(t, ["country"])]
    i = [(pos_name(lab(r)), V(t, r, L)) for r in rows(t, ["institution"])]
    p = para(f"For country-led examples, {lead(c, 'the largest group was', 'the largest groups were', 2).replace(' was was ', ' was ').replace(' were were ', ' were ')}",
             f"For institution-led examples, {lead(i, 'the largest group was', 'the largest groups were', 2).replace(' was was ', ' was ').replace(' were were ', ' were ')}",
             "Position categories are inferred from the job title given by the respondent")
    return key, [p]


def t_3_2(t):
    L, P = years(t)
    src, idq = find(t, r"^survey and census sources$"), find(t, ["identification"])
    S, I, Sp, Ip = V(t, src, L), V(t, idq, L), V(t, src, P), V(t, idq, P)
    q = [(tx(lab(r)), V(t, r, L)) for r in rows(t, ["overall"]) if r not in (src, idq) and not re.search(r"^other", lab(r).lower())]
    key = (f"Specific questions to identify displaced or stateless populations were used in {of(I, S, 'survey and census sources')} in {L}, "
           f"compared with {of(Ip, Sp)} in {P}. Taking country- and institution-led examples together, the most used were {ranked(q, 3)}.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) (?=[A-Z])", key))
    c = [(tx(lab(r)), V(t, r, L)) for r in rows(t, ["country"]) if not re.search(r"^other", lab(r).lower())]
    i = [(tx(lab(r)), V(t, r, L)) for r in rows(t, ["institution"]) if not re.search(r"^other", lab(r).lower())]
    p1 = para(f"For country-led examples, {lead(c, 'the most common identification question', 'the most common identification questions')}",
              f"For institution-led examples, {lead(i, 'the most common question', 'the most common questions')}",
              f"Compared with {P}, the number of survey and census sources using identification questions {chg(I, Ip)}",
              f"Data sources follow {XREF('Table 1.4.a')}; a source can use more than one identification question")
    return key, [p1]


PUB_SKIP = r"^(other|don't know|act0|no response|no publications|publications seen)"


def t_4_1(t):
    L, P = years(t)
    seen, no, nr = find(t, (["seen"], ["no "])), find(t, ["no publications"]), find(t, ["no response"])
    S, Sp, T = V(t, seen, L), V(t, seen, P), V(t, seen, L) + V(t, no, L) + V(t, nr, L)
    pubs = [(tx(lab(r)), V(t, r, L)) for r in rows(t) if not re.search(PUB_SKIP, lab(r).lower())]
    rk = rank(pubs)
    verb = "continued to rise in visibility" if S > Sp else "were seen by fewer respondents"
    key = (f"EGRISS publications {verb}, with {of(S, T, 'respondents')} reporting seeing or receiving them in {L}, compared with {N(Sp)} in {P}. "
           f"{cap(rk[0][0])} and {rk[1][0]} were the most visible, at {N(rk[0][1])} and {N(rk[1][1])} mentions respectively.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) (?=[A-Z])", key))
    new = [(tx(lab(r)), V(t, r, L)) for r in rows(t) if not re.search(PUB_SKIP, lab(r).lower())
           and V(t, r, L) and not any(V(t, r, y) for y in t.years if y < L)]
    rest = [x for x in rk[2:] if x[0] not in [a for a, _ in new]]
    p = para(f"Next came {join([f'{a} ({N(b)})' for a, b in rest[:3]])}",
             (f"Options added in {L} were also cited: " + join([f"{a} ({N(b)})" for a, b in rank(new)]) if new else ""),
             f"Respondents who had not seen or received any EGRISS publication {chg(V(t, no, L), V(t, no, P))}")
    return key, [p]


def t_4_2(t):
    L, P = years(t)
    y, n, nr = find(t, ["had an impact"]), find(t, ["not have"]), find(t, ["no response"])
    Y, Tt, Yp, Tp = V(t, y, L), V(t, y, L) + V(t, n, L) + V(t, nr, L), V(t, y, P), V(t, y, P) + V(t, n, P) + V(t, nr, P)
    imp = [(tx(lab(r)), V(t, r, L)) for r in rows(t) if r not in (y, n, nr) and not re.search(r"^(other|don't know|act0)", lab(r).lower())]
    key = (f"The positive impact of EGRISS publications {'continued to grow' if Y > Yp else 'was reported less often'}, "
           f"now reported by {N(Y)} of {N(Tt)} respondents ({pc(Y, Tt)}), compared with {N(Yp)} of {N(Tp)} in {P}.")
    rk = rank(imp)
    gone = [(tx(lab(r)), V(t, r, P)) for r in rows(t) if r not in (y, n, nr) and V(t, r, P) and not V(t, r, L)
            and not re.search(r"^(other|don't know)", lab(r).lower())]
    pv = {tx(lab(r)): V(t, r, P) for r in rows(t)}
    gr = max(rk[:4], key=lambda x: (x[1] - pv.get(x[0], 0)) / max(pv.get(x[0], 0), 1))
    p = para(f"{cap(rk[0][0])} was the most frequently cited impact ({N(rk[0][1])}), followed by {join([f'{a} ({N(b)})' for a, b in rk[1:3]])}",
             f"Compared with {P}, the fastest growth among the main types was for {gr[0]}, which {chg(gr[1], pv.get(gr[0]))}",
             (f"Respondents saying that the publications had no impact {chg(V(t, n, L), V(t, n, P), P, L)}, and those giving no response or not knowing {chg(V(t, nr, L), V(t, nr, P))}" if V(t, n, L) else ""),
             (f"No respondent cited {join([a for a, _ in gone])} in {L}" if gone else ""),
             "A respondent can report more than one type of impact")
    return key, [p]



def t_5_2(t):
    L, P = years(t)
    py = sorted(int(c.rstrip("*")) for c in t.cols if c.rstrip("*").isdigit() and int(c.rstrip("*")) < L)
    Pp, Fp = (str(py[-1]), str(py[0])) if py else (None, None)
    def tri(grp, col):
        l, n, d = find(t, (["linked"], ["not"]), grp), find(t, ["not linked"], grp), find(t, ["know"], grp)
        return V(t, l, col), V(t, n, col), V(t, d, col)
    l, n, d = tri(["overall"], L)
    lp, np_, dp = tri(["overall"], Pp)
    strong = l / (l + n + d) >= 0.6
    key = (f"Links between examples reported in GAIN and GRF pledges {'remain strong' if strong else 'are mixed'}. Of {N(l + n + d)} GAIN {L} examples submitted by "
           f"organizations that also hold GRF pledges on statistical inclusion, {N(l)} ({pc(l, l + n + d)}) are directly linked to those pledges, compared with {N(lp)} of {N(lp + np_ + dp)} in {Pp} ({pc(lp, lp + np_ + dp)}).")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) (?=[A-Z])", key))
    cl, il = tri(["country"], L), tri(["institution"], L)
    clp, ilp = tri(["country"], Pp), tri(["institution"], Pp)
    lf, nf, df = tri(["overall"], Fp)
    p = para(f"Of the linked examples, {N(cl[0])} were country-led and {N(il[0])} institution-led, compared with {N(clp[0])} and {N(ilp[0])} in {Pp}",
             (f"In {Fp}, {N(lf)} of {N(lf + nf + df)} examples were linked ({pc(lf, lf + nf + df)})" if Fp != Pp else ""),
             f"Examples not linked to a pledge {chg(n, np_, Pp, L)}, and for {N(d)} examples the link was not known or not reported",
             f"The figures for {Fp} and {Pp} are those published in GAIN Tables {Pp}")
    return key, [p]


def _future(t, grp, col):
    return [(tx(lab(r)), V(t, r, col)) for r in rows(t, grp) if not is_total(r)]


def t_6_1(t):
    col = t.cols[0]
    c, i, s = _future(t, ["country"], col), _future(t, ["institution"], col), _future(t, ["cso"], col)
    C, I, S = sum(b for _, b in c), sum(b for _, b in i), sum(b for _, b in s)
    c1, i1 = top1(c), top1(i)
    if c1[0] == i1[0]:
        key = (f"A total of {N(C + I + S)} future examples were reported in {G['L']}, with {c1[0]} expected to remain the most common main source "
               f"for both country-led ({N(c1[1])}) and institution-led examples ({N(i1[1])}) (see {XREF('Table 1.4.a')}).")
    else:
        key = (f"A total of {N(C + I + S)} future examples were reported in {G['L']}, with {c1[0]} expected to be the most common main source for country-led examples "
               f"({N(c1[1])}) and {i1[0]} for institution-led examples ({N(i1[1])}).")
    p = para(f"Country-led future examples numbered {N(C)}, most often based on {ranked(c, 3)}",
             f"Institution-led examples numbered {N(I)}, led by {ranked(i, 3)}",
             (f"CSO-led or other examples added {N(S)}" if S else ""))
    p = p.replace("most often based on ", "most often based on ")
    out = [p]
    try:   # 1 Dec 2026: planned (future examples listed a year before) against reported, all sources (chart above the table)
        (y1, y2, bf, br, it1), (z1, z2, cf, cr, it2) = _planned()
        d = [(tx(a), 100 * r / cr - 100 * f / cf, 100 * f / cf, 100 * r / cr) for a, f, r in it2]
        up, dn = max(d, key=lambda x: x[1]), min(d, key=lambda x: x[1])
        sv = next(x for x in it1 if x[0] == "Survey")
        out.append(para(f"The chart compares the future examples listed in one round with the examples reported a year later: GAIN {y1} listed {N(bf)} future examples for {y2}, "
                        f"and {N(br)} examples were reported in GAIN {y2}; GAIN {z1} listed {N(cf)} for {z2}, and {N(cr)} were reported in GAIN {z2}",
                        f"Surveys were named in {int(100 * sv[1] / bf + .5)} per cent of the examples listed in GAIN {y1} and in {pc(sv[2], br)} of those reported in GAIN {y2}",
                        f"In {z2}, {up[0]} were named for a larger share of reported examples than of planned ones ({int(up[3] + .5)} against {pc(up[2], 100)}), "
                        f"while {dn[0]} were named for a smaller share ({int(dn[3] + .5)} against {pc(dn[2], 100)})"))
    except Exception as e:
        qa(t.id, f"planned-versus-reported sentences left out ({type(e).__name__}: {e})")
    return key, out


def t_6_2(t):
    col = "Total"
    pop = [(lab(r), V(t, r, col)) for r in rows(t, ["population"])]
    reg = [(lab(r), V(t, r, col)) for r in rows(t, ["region"])]
    lead = [(lab(r), V(t, r, col)) for r in rows(t, ["lead"])]
    T = sum(b for _, b in pop)
    cl = next(b for a, b in lead if "country" in a.lower()); il = next(b for a, b in lead if "institution" in a.lower() or "international" in a.lower())
    mixed = next(b for a, b in pop if "more than one" in a.lower() or a.lower() == "mixed")
    near = abs(cl - il) <= 0.15 * T
    key = ((f"Future examples are nearly equally split between country-led ({N(cl)}) and institution-led examples ({N(il)}). " if near else
            f"{'Institution-led' if il > cl else 'Country-led'} examples account for most future examples ({N(max(il, cl))} of {N(T)}), with {'country-led' if il > cl else 'institution-led'} examples making up {N(min(il, cl))}. ")
           + (f"Most cover more than one population group" if mixed > T / 2 else "Examples covering more than one population group are the most common")
           + f" ({N(mixed)} examples, {pc(mixed, T)} of all future examples).")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) (?=[A-Z])", key))
    named_reg = [(tx(a), b) for a, b in reg if a.lower() != "other"]
    oth = next((b for a, b in reg if a.lower() == "other"), 0)
    rr = rank(named_reg)
    single = rank([(tx(a).replace("only", "only"), b) for a, b in pop if "only" in a.lower()])
    p = para(f"{tx(rr[0][0])} ({N(rr[0][1])}) and {tx(rr[1][0])} ({N(rr[1][1])}) account for the two largest regional concentrations"
             + (f", while for {N(oth)} future examples the region is recorded as \u201cOther\u201d [to confirm]" if oth else ""),
             f"{cap(single[0][0])} examples ({N(single[0][1])}) and {single[1][0]} examples ({N(single[1][1])}) follow those covering more than one group",
             (lambda srcs: "Across all leads, the most common planned main sources are " + join([f"{x} ({N(y)})" for x, y in rank(srcs)[:3]]))(
                 [(tx(c), sum(V(t, r, c) for r in rows(t, ["lead"]))) for c in t.cols if c.lower() not in ("total", "other")]))
    try:   # 1 Dec 2026: comparison with the future examples listed in GAIN 2025 (chart above the table)
        a = aux("aux_6.2_compare.csv")
        tt = lambda c, l, k: next(int(r[k]) for r in a if r["category"] == c and r["label"] == l and r["source"] == "Total")
        f25 = sum(int(r["future_listed_gain2025"]) for r in a if r["category"] == "Example lead" and r["source"] == "Total")
        f26 = sum(int(r["future_listed_gain2026"]) for r in a if r["category"] == "Example lead" and r["source"] == "Total")
        k25, k26 = "future_listed_gain2025", "future_listed_gain2026"
        gr = max([r for r in a if r["source"] == "Total" and r["category"] == "Population group" and "only" in r["label"].lower()],
                 key=lambda r: int(r[k26]) - int(r[k25]))
        p += " " + para(f"Compared with GAIN 2025, the number of future examples {chg(f26, f25)}",
                        f"Institution-led future examples {chg(tt('Example lead', 'Institution-led examples', k26), tt('Example lead', 'Institution-led examples', k25))}, "
                        f"and country-led ones {chg(tt('Example lead', 'Country-led examples', k26), tt('Example lead', 'Country-led examples', k25))}",
                        f"Future examples in Africa {chg(tt('Region', 'Africa', k26), tt('Region', 'Africa', k25))}, and {tx(gr['label'])} examples {chg(int(gr[k26]), int(gr[k25]))} (see the chart)")
    except Exception as e:
        qa(t.id, f"comparison with 2025 left out ({type(e).__name__}: {e})")
    p = p.replace("only examples", "-only examples").replace("refugees -only", "refugee-only").replace("iDPs -only", "IDP-only").replace("IDPs -only", "IDP-only").replace("Refugees -only", "Refugee-only").replace("stateless persons -only", "stateless-only")
    return key, [p]


USES = [("A", "a national or sub-national strategy, plan or policy"), ("B", "a law or regulation"), ("C", "decisions on budget or funding"),
        ("D", "reporting to international bodies"), ("E", "a humanitarian or development response plan or programme"), ("X", "another official purpose")]


# ---- New in 2026 (30 Nov 2026): Tables 2.12.a-2.15, built from the data (2.14.b/c from the table); 2.11 merged into 2.12.b on 1 Dec 2026 ---------------------------
def _is1(r, col):
    return str(r.get(col, "")).strip() in ("1", "1.0")


def _num(r, col):
    v = str(r.get(col, "")).strip()
    try:
        return float(v)
    except ValueError:
        return None


def _lead(r):
    return {"1": "country", "2": "institution", "3": "institution"}.get(str(r.get("g_conled", "")).strip().split(".")[0], "")


LEADS = (("country", "country-led"), ("institution", "institution-led"), ("cso", "CSO-led or other"))


def _updates():
    """Rows of analysis_ready_updates_2026.xlsx (same folder as the roster CSV), as dicts of strings."""
    if "updates" in G:
        return G["updates"]
    import openpyxl
    p = os.path.join(os.path.dirname(G["csv"]), "analysis_ready_updates_2026.xlsx")
    wb = openpyxl.load_workbook(p, read_only=True)
    ws = wb.active
    ws.reset_dimensions()  # files written by openxlsx carry no usable sheet dimensions
    it = ws.iter_rows(values_only=True)
    head = [str(h) for h in next(it)]
    out = []
    for vals in it:
        if not any(v is not None for v in vals):
            continue
        d = {}
        for h, v in zip(head, vals):
            if v is None:
                d[h] = ""
            elif isinstance(v, float) and v.is_integer():
                d[h] = str(int(v))
            else:
                d[h] = str(v)
        out.append(d)
    wb.close()
    G["updates"] = out
    return out


def _used(r, pre):
    return any(_is1(r, f"{pre}.{k}") for k, _ in USES)


def _new_rows():
    return [r for r in G.get("rows", []) if any(str(r.get(f"PRO14B_use.{k}", "")).strip() not in ("", "NA") for k in "ABCDEXYZ")]


def _upd_rows():
    return [r for r in _updates() if any(str(r.get(f"UPD04.{k}", "")).strip() not in ("", "NA") for k in "ABCDEXYZ")]


def _rank_uses(rs, pre):
    return sorted([(lab_, sum(1 for r in rs if _is1(r, f"{pre}.{k}"))) for k, lab_ in USES], key=lambda x: -x[1])


def t_2_12_a(t):
    L = G["L"]
    upd = _upd_rows()
    if not upd:
        raise LookupError("no UPD04 answers")
    U = len(upd)
    v = lambda r, c: str(r.get(c, "")).strip()
    ys = sorted({int(v(r, "ref_year")) for r in upd if v(r, "ref_year").isdigit()})
    uu = [r for r in upd if _used(r, "UPD04")]
    ru = _rank_uses(upd, "UPD04")
    key = (f"Of the {N(U)} updates given in {L} on examples first reported from {ys[0]} to {ys[-1]}, {N(len(uu))} ({pc(len(uu), U)}) "
           f"reported at least one official use of the results, most often {ru[0][0]} ({N(ru[0][1])}), "
           f"followed by {ru[1][0]} ({N(ru[1][1])}).")
    # by round
    by, tops = [], []
    for i, y in enumerate(ys):
        rs = [r for r in upd if v(r, "ref_year") == str(y)]
        u = [r for r in rs if _used(r, "UPD04")]
        by.append(f"{N(len(u))} of {N(len(rs))} " + ("updates on examples" if i == 0 else "on those") + f" from {y} ({pc(len(u), len(rs))})")
        tops.append((y, _rank_uses(rs, "UPD04")[0]))
    s1 = [f"By the round in which the example was first reported, an official use was reported in {join(by)}",
          f"Most updates concerned examples first reported in {ys[-1]}, and for these {tops[-1][1][0]} was the leading use ({N(tops[-1][1][1])})"]
    # by lead
    s2, sh = [], {}
    for ld, name in LEADS:
        rs = [r for r in upd if _lead(r) == ld]
        if not rs:
            continue
        u = [r for r in rs if _used(r, "UPD04")]
        rr = _rank_uses(rs, "UPD04")
        sh[ld] = (rs, u)
        s2.append(f"Of the {N(len(rs))} updates on {name} examples, {N(len(u))} ({pc(len(u), len(rs))}) reported an official use, led by {rr[0][0]} ({N(rr[0][1])})")
    if "country" in sh and "institution" in sh:
        dc = sum(1 for r in sh["country"][0] if _is1(r, "UPD04.D"))
        di = sum(1 for r in sh["institution"][0] if _is1(r, "UPD04.D"))
        s2.append(f"Reporting to international bodies was more common for country-led examples ({pc(dc, len(sh['country'][0]))}) than for institution-led examples ({pc(di, len(sh['institution'][0]))})"
                  if dc / len(sh["country"][0]) > di / len(sh["institution"][0]) else
                  f"Reporting to international bodies was cited for {pc(dc, len(sh['country'][0]))} of updates on country-led examples and {pc(di, len(sh['institution'][0]))} on institution-led examples")
    y_, z_ = sum(1 for r in upd if _is1(r, "UPD04.Y")), sum(1 for r in upd if _is1(r, "UPD04.Z"))
    n_ex = len({v(r, "proj_code") for r in upd})
    s3 = [f"No official use was reported in {N(y_)} updates, and in {N(z_)} the respondent did not know how the results were used",
          f"The {N(U)} updates cover {N(n_ex)} distinct examples, as more than one respondent can update the same example, and several uses can be selected"]
    return key, [para(*s1), para(*s2), para(*s3)]


def t_2_12_b(t):
    # 1 Dec 2026: includes the key points of the former Table 2.11 (examples reported in the year, by lead and use of the Recommendations)
    L = G["L"]
    new, upd = _new_rows(), _upd_rows()
    if not new or not upd:
        raise LookupError("no PRO14B_use or UPD04 answers")
    T, U = len(new), len(upd)
    A = T + U
    v = lambda r, c: str(r.get(c, "")).strip()
    ys = sorted({int(v(r, "ref_year")) for r in upd if v(r, "ref_year").isdigit()})
    un = [r for r in new if _used(r, "PRO14B_use")]
    uu = [r for r in upd if _used(r, "UPD04")]
    cnt = {k: (sum(1 for r in new if _is1(r, f"PRO14B_use.{k}")), sum(1 for r in upd if _is1(r, f"UPD04.{k}"))) for k in "ABCDEXYZ"}
    rn, ru = _rank_uses(new, "PRO14B_use"), _rank_uses(upd, "UPD04")
    key = (f"Results of {of(len(un), T, 'examples')} reported in {L} were used, or are planned to be used, for at least one official purpose, "
           f"most often for {rn[0][0]} ({N(rn[0][1])}), as were those of {N(len(uu))} of the {N(U)} updates on examples from {ys[0]} to {ys[-1]} ({pc(len(uu), U)}).")
    # examples reported in the year (former Table 2.11)
    rec = [r for r in new if _is1(r, "PRO09")]
    nrec = [r for r in new if not _is1(r, "PRO09")]
    urec, unrec = [r for r in rec if _used(r, "PRO14B_use")], [r for r in nrec if _used(r, "PRO14B_use")]
    bl = []
    for ld, name in LEADS:
        rs = [r for r in new if _lead(r) == ld]
        if rs:
            bl.append(f"{N(sum(1 for r in rs if _used(r, 'PRO14B_use')))} of {N(len(rs))} {name} examples")
    s1 = [f"For examples reported in {L}, {rn[1][0]} ({N(rn[1][1])}) and {rn[2][0]} ({N(rn[2][1])}) followed",
          f"An official use was reported for {pc(len(urec), len(rec))} of examples using the Recommendations ({N(len(urec))} of {N(len(rec))}) "
          f"and {pc(len(unrec), len(nrec))} of the others ({N(len(unrec))} of {N(len(nrec))}), and for " + join(bl),
          f"Respondents reported no official use for {N(cnt['Y'][0])} examples and did not know how the results were used for {N(cnt['Z'][0])}; "
          f"the question was asked in this form for the first time in {L}"]
    # new examples and updates together
    s2 = [f"Taking together the {N(T)} new examples and the {N(U)} updates, {N(len(un) + len(uu))} of {N(A)} ({pc(len(un) + len(uu), A)}) had at least one official use",
          f"{cap(rn[0][0])} was the leading use for both new examples ({N(rn[0][1])}) and updates ({N(ru[0][1])})" if rn[0][0] == ru[0][0] else
          f"The leading use was {rn[0][0]} for new examples ({N(rn[0][1])}) and {ru[0][0]} for updates ({N(ru[0][1])})"]
    sh = [(lab_, cnt[k][0] / T, cnt[k][1] / U, cnt[k][0], cnt[k][1]) for k, lab_ in USES]
    d = max(sh, key=lambda x: abs(x[2] - x[1]))
    s2.append(f"The largest difference concerns {d[0]}, reported for {pc(d[4], U)} of updates and {pc(d[3], T)} of new examples")
    return key, [para(*s1), para(*s2)]


# ---- New in 2026 (30 Nov 2026): Tables 2.12.c-d, the "other official purpose" answers coded into themes -----------------------------
OTH = [("Policy, strategy and planning", "policy, strategy and planning"), ("Law and regulation", "law and regulation"),
       ("Programmes, operations and humanitarian response", "programmes, operations and humanitarian response"),
       ("Official statistics and publications", "official statistics and publications"), ("Reporting", "reporting"),
       ("Methodological guidance and capacity development", "methodological guidance and capacity development"),
       ("Research and education", "research and education")]
OTH_NONE = "Not a use or no information"


def _oth(rs, col):
    """[(lead, theme)] for the coded answers in column col ('' and NA are not coded)."""
    out = []
    for r in rs:
        c = str(r.get(col, "")).strip()
        if c and c != "NA":
            out.append((_lead(r), c))
    bad = {c for _, c in out} - {k for k, _ in OTH} - {OTH_NONE}
    if bad:
        raise LookupError(f"unknown theme(s) {sorted(bad)}")
    return out


def _oth_new():
    return _oth(G.get("rows", []), "PRO14B_other_cat")


def _oth_upd():
    return _oth(_updates(), "UPD04_other_cat")


def _oth_count(ans, ld=None):
    return [(txt, sum(1 for l, c in ans if c == k and (ld is None or l == ld))) for k, txt in OTH]


def _ojoin(xs):
    """Join theme names; a serial comma when a name itself contains 'and'."""
    xs = [x for x in xs if x]
    if len(xs) < 2:
        return xs[0] if xs else ""
    sep = ", and " if len(xs) > 2 or any(" and " in x for x in xs) else " and "
    return ", ".join(xs[:-1]) + sep + xs[-1]


def _og(g, base=None):
    """'A (n)', 'A (n of m)' or 'A, and B (n each)' for one group of tied themes."""
    names, v = g
    return f"{_ojoin(names)} ({N(v)}{' of ' + N(base) if base else ''}{' each' if len(names) > 1 else ''})"


# Text listings: B.Table reads every row without a figure as a sub-heading, so rebuild the rows from the
# HTML grid: first column = group (rowspan in print), second = label, the rest = text value columns.
LISTING = {"2.12.d"}
LISTING_W = {"2.12.d": (36.0, 19.0, [21.0])}   # group, label and text-column widths (mm); the last text column takes the rest
B.TABLE_EXACT.setdefault("2.12.d", {}).update({"answer (english)": "Answer (English)", "source": "Source", "example lead": "Example lead"})


def as_listing(t, path):
    p = B.FT()
    p.feed(open(path, encoding="utf-8").read())
    tb = p.tables[0]
    hgrid, body = B.expand(tb["thead"]), B.expand(tb["tbody"])
    cols = [c.strip() for c in hgrid[-1]]
    t.nlab, t.lab_heads, t.cols, t.top, t.years = 2, cols[:2], cols[2:], None, []
    t.rows = [B.Row("data", r[0].strip(), [r[1].strip()], [x.strip() for x in r[2:]]) for r in body if any(x.strip() for x in r)]
    B.QA[:] = [q for q in B.QA if not (q[0] == t.id and "label text repeated" in q[1])]
    return t


def t_2_12_c(t):
    L = G["L"]
    new, upd = _oth_new(), _oth_upd()
    if not new or not upd:
        raise LookupError("no PRO14B_other_cat or UPD04_other_cat answers")
    T, U = len(new), len(upd)
    nn, nu = sum(1 for _, c in new if c == OTH_NONE), sum(1 for _, c in upd if c == OTH_NONE)
    v = lambda r, c: str(r.get(c, "")).strip()
    ys = sorted({int(v(r, "ref_year")) for r in _updates() if v(r, "ref_year").isdigit()})
    cn, cu = _oth_count(new), _oth_count(upd)
    gs = groups_of([(a, b + d) for (a, b), (_, d) in zip(cn, cu)])
    if len(gs) < 3:
        raise LookupError("fewer than three themes")
    key = (f"Of the {N(T + U)} other official purposes described in {L}, {N(T + U - nn - nu)} named a use of the results, "
           f"most often {_og(gs[0])}, followed by {_og(gs[1])} and {_og(gs[2])}.")
    # new examples versus updates
    g_n, g_u = groups_of(cn), groups_of(cu)
    s1 = [f"For the {N(T)} new examples, the leading themes were {_og(g_n[0])} and {_og(g_n[1])}",
          f"Among the {N(U)} updates on examples first reported from {ys[0]} to {ys[-1]}, "
          + (f"the leading themes were {_og(g_u[0])}" if len(g_u[0][0]) > 1 else f"the leading theme was {_og(g_u[0])}")]
    sh = [(a, b / T, d / U, b, d) for (a, b), (_, d) in zip(cn, cu)]
    up = max(sh, key=lambda x: x[2] - x[1])
    if up[2] > up[1]:
        s1.append(f"{cap(up[0])} was relatively more frequent among updates ({N(up[4])} of {N(U)}) than among new examples ({N(up[3])} of {N(T)})")
    # by lead (new examples)
    bl = []
    for ld, name in LEADS:
        n_ld = sum(1 for l, _ in new if l == ld)
        if n_ld:
            g = groups_of(_oth_count(new, ld))[0]
            bl.append((_ojoin(g[0]), len(g[0]) > 1, name, g[1], n_ld))
    s2 = []
    if False and bl:
        a0 = bl[0]
        first = (f"Among new examples, {a0[0]} {'were the most frequent themes' if a0[1] else 'was the most frequent theme'} "
                 f"for {a0[2]} examples ({N(a0[3])} of {N(a0[4])} answers{' each' if a0[1] else ''})")
        s2.append(first + "".join(f", and {b[0]} for {b[2]} examples ({N(b[3])} of {N(b[4])}{' each' if b[1] else ''})" for b in bl[1:]))
    s2.append(f"{N(nn)} answers on new examples and {N(nu)} on updates described no use yet or gave no information")
    s2.append("Each answer was coded into one theme by the EGRISS Secretariat; examples of the answers are quoted in the box")
    return key, [para(*s1), para(*s2)]


def t_2_12_d(t):
    L = G["L"]
    new, upd = _oth_new(), _oth_upd()
    if not new or not upd:
        raise LookupError("no PRO14B_other_cat or UPD04_other_cat answers")
    ln = sum(1 for _, c in new if c != OTH_NONE)
    lu = sum(1 for _, c in upd if c != OTH_NONE)
    none = len(new) + len(upd) - ln - lu
    g = groups_of([(a, b + d) for (a, b), (_, d) in zip(_oth_count(new), _oth_count(upd))])[0]
    key = (f"Respondents described {N(ln + lu)} other official uses of the results in {L}, "
           f"{N(ln)} for new examples and {N(lu)} in updates.")
    s = [f"The answers are listed by theme, as counted in Table 2.12.c; the largest theme was {_og(g)}",
         "They are shown as given, in English, and cut at 300 characters",
         f"The {N(none)} answers that describe no use yet or give no information are not listed"]
    return key, [para(*s)]


STATUS = [("1", "in design or planning"), ("2", "in implementation"), ("3", "completed"), ("4", "ongoing or recurring"), ("6", "other"), ("8", "don't know")]


def t_2_13(t):
    L = G["L"]
    upd = _updates()
    if not upd:
        raise LookupError("no updates")
    U = len(upd)
    ys = sorted({int(r["ref_year"]) for r in upd if r.get("ref_year", "").isdigit()})
    v = lambda r, c: str(r.get(c, "")).strip()
    prog = [r for r in upd if v(r, "UPD01A") == "1"]
    st = {k: sum(1 for r in prog if v(r, "UPD02") == k) for k, _ in STATUS}
    key = (f"Of the {N(U)} updates given in {L} on examples first reported from {ys[0]} to {ys[-1]}, {N(len(prog))} ({pc(len(prog), U)}) reported progress since the last report. "
           f"Among these, {N(st['3'])} reported the example as completed, {N(st['4'])} as ongoing or recurring and {N(st['2'])} as in implementation.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    s1 = []
    by = []
    for i, y in enumerate(ys):
        rs = [r for r in upd if v(r, "ref_year") == str(y)]
        p = [r for r in rs if v(r, "UPD01A") == "1"]
        by.append(f"{N(len(p))} of {N(len(rs))} updates on examples first reported in {y}" if i == 0 else f"{N(len(p))} of {N(len(rs))} on those from {y}")
    s1.append(f"By round, progress was reported in {join(by)}")
    for ld, name in LEADS[:2]:
        rs = [r for r in upd if _lead(r) == ld]
        if rs:
            p = [r for r in rs if v(r, "UPD01A") == "1"]
            c = sum(1 for r in p if v(r, "UPD02") == "3")
            s1.append(f"For {name} examples, {N(len(p))} of {N(len(rs))} updates ({pc(len(p), len(rs))}) reported progress, and {N(c)} of these reported the example as completed")
    no = sum(1 for r in upd if v(r, "UPD01A") == "2")
    dk = U - len(prog) - no
    asked = [r for r in upd if v(r, "UPD03") != ""]
    chg_ = sum(1 for r in asked if v(r, "UPD03") == "1")
    later = sorted({v(r, "UPD03A") for r in asked if v(r, "UPD03") == "1" and v(r, "UPD03A")})
    s2 = [f"No progress was reported in {N(no)} updates, and in {N(dk)} the respondent did not know or did not answer",
          f"Of the {N(len(asked))} updates on examples not yet completed, {N(chg_)} ({pc(chg_, len(asked))}) reported a change of end year"
          + (f", most often to {max(later, key=lambda y: sum(1 for r in asked if v(r, 'UPD03A') == y))}" if later else ""),
          f"The updates cover {N(len({v(r, 'proj_code') for r in upd}))} distinct examples, as more than one respondent can update the same example"]
    return key, [para(*s1), para(*s2)]


def t_2_14_a(t):
    L = G["L"]
    rs = G.get("rows", [])
    if not rs or not any(str(r.get("PRO17", "")).strip() for r in rs):
        raise LookupError("no PRO17 answers")
    T = len(rs)
    wp = [r for r in rs if _is1(r, "PRO17")]
    named_ = int(sum(_num(r, "PRO18_n") or 0 for r in rs))
    ans = [r for r in rs if str(r.get("PRO18_any_tech", "")).strip() not in ("", "NA") or str(r.get("PRO18_any_fin", "")).strip() not in ("", "NA")]
    tech = sum(1 for r in ans if _is1(r, "PRO18_any_tech"))
    finn = sum(1 for r in ans if _is1(r, "PRO18_any_fin"))
    nt = int(sum(_num(r, "PRO18_n_tech") or 0 for r in rs))
    nf = int(sum(_num(r, "PRO18_n_fin") or 0 for r in rs))
    key = (f"Partners were involved in {of(len(wp), T, 'examples')} reported in {L}, which named {N(named_)} partners in all. "
           f"Of the {N(len(ans))} examples that described the support received, {of(tech, len(ans))} had technical support and {of(finn, len(ans))} had financial support from at least one partner.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) ", key))
    s1 = []
    parts = []
    for ld, name in LEADS:
        g = [r for r in rs if _lead(r) == ld]
        if g:
            parts.append(f"{of(sum(1 for r in g if _is1(r, 'PRO17')), len(g), name + ' examples')}")
    s1.append("Partnerships were reported in " + join(parts))
    us = [r for r in rs if _is1(r, "PRO09")]
    nu = [r for r in rs if not _is1(r, "PRO09")]
    s1.append(f"Examples using the Recommendations reported partners more often ({pc(sum(1 for r in us if _is1(r, 'PRO17')), len(us))}) than other examples ({pc(sum(1 for r in nu if _is1(r, 'PRO17')), len(nu))})"
              if sum(1 for r in us if _is1(r, 'PRO17')) / len(us) > sum(1 for r in nu if _is1(r, 'PRO17')) / len(nu)
              else f"Examples using the Recommendations reported partners in {pc(sum(1 for r in us if _is1(r, 'PRO17')), len(us))} of cases, compared with {pc(sum(1 for r in nu if _is1(r, 'PRO17')), len(nu))} for other examples")
    avg = named_ / len(wp)
    s2 = [f"Examples with partners named {avg:.1f} partners on average",
          f"Technical support was by far the most common type: {N(nt)} partner mentions included technical support and {N(nf)} included financial support",
          f"A partner can give both types of support, so an example can be counted under both",
          f"The remaining {N(len(wp) - len(ans))} examples with partners did not describe the type of support"]
    return key, [para(*s1), para(*s2)]


def _org(s):
    k = s.lower().strip()
    if k in TX:
        return TX[k]
    if re.search(r"\([A-Z]+\)$", s) and re.match(r"(United|European|International|World|Joint|Economic|Deutsche|Expert|Food|Office|African)", s):
        return "the " + s
    return s


def t_2_14_b(t):
    L = G["L"]
    rs = [r for r in rows(t) if not re.match(r"(other partners|examples with)", lab(r).lower())]
    base = find(t, ["examples with financial support"])
    cur = [(lab(r), V(t, r, "Total")) for r in rs]
    if len(cur) < 3:
        raise LookupError("fewer than three partners")
    gs = groups_of([(_org(a), b) for a, b in cur])
    head = gs[0]
    verb = "was the partner" if len(head[0]) == 1 else "were the partners"
    key = (f"{cap(join(head[0]))} {verb} most often named as providing financial support to examples in {L} "
           f"({N(head[1])} examples{' each' if len(head[0]) > 1 else ''}), followed by {gphr(gs[1])}" + (f", and by {gphr(gs[2])}." if len(gs) > 2 else "."))
    cl = next(c for c in t.cols if "country" in c.lower())
    il = next(c for c in t.cols if "institution" in c.lower())
    top = rs[0]
    s = [f"Of the {N(V(t, base, 'Total'))} examples with financial support from at least one partner, {N(V(t, base, cl))} were country-led and {N(V(t, base, il))} institution-led",
         f"Support from {_org(lab(top))} went mostly to country-led examples ({N(V(t, top, cl))} of {N(V(t, top, 'Total'))})"
         if V(t, top, cl) > V(t, top, il) else
         f"Support from {_org(lab(top))} went mostly to institution-led examples ({N(V(t, top, il))} of {N(V(t, top, 'Total'))})",
         "Partner names were harmonised across languages and acronyms"]
    return key, [para(*s)]


def t_2_14_c(t):
    L = G["L"]
    rs = [r for r in rows(t) if not re.match(r"(other partners|examples with)", lab(r).lower())]
    base = find(t, ["examples with technical support"])
    cur = [(lab(r), V(t, r, "Total")) for r in rs]
    if len(cur) < 3:
        raise LookupError("fewer than three partners")
    gs = groups_of([(_org(a), b) for a, b in cur])
    head = gs[0]
    verb = "was the partner" if len(head[0]) == 1 else "were the partners"
    cl = next(c for c in t.cols if "country" in c.lower())
    il = next(c for c in t.cols if "institution" in c.lower())
    key = (f"{cap(join(head[0]))} {verb} most often named as providing technical support to examples in {L} "
           f"({N(head[1])} examples{' each' if len(head[0]) > 1 else ''}), followed by {gphr(gs[1])}"
           + (f", and by {gphr(gs[2])}." if len(gs) > 2 else "."))
    ol = next((c for c in t.cols if "cso" in c.lower()), None)
    top = rs[0]
    s = [f"Of the {N(V(t, base, 'Total'))} examples with technical support from at least one partner, {N(V(t, base, cl))} were country-led"
         + (f", {N(V(t, base, il))} institution-led and {N(V(t, base, ol))} CSO-led or other" if ol else f" and {N(V(t, base, il))} institution-led"),
         f"Support from {_org(lab(top))} went mostly to " + ("country-led" if V(t, top, cl) > V(t, top, il) else "institution-led")
         + f" examples ({N(max(V(t, top, cl), V(t, top, il)))} of {N(V(t, top, 'Total'))})"]
    if len(gs) > 3:
        s.insert(1, "After the partners above, the most often named were " + join([gphr(g) for g in gs[3:5]]))
    oth = next((r for r in rows(t) if lab(r).lower().startswith("other partners")), None)
    m = re.search(r"\((\d+)\)", lab(oth)) if oth is not None else None
    if m:
        s.append(f"A further {N(int(m.group(1)))} partner names were given, in {N(V(t, oth, 'Total'))} examples")
    return key, [para(*s)]


FIN = [("A", "national government budgets"), ("B", "organizations' own core budgets"), ("C", "international donors or organizations"),
       ("D", "private, NGO or foundation funding"), ("E", "in-kind contributions"), ("X", "other sources")]


def t_2_15(t):
    L = G["L"]
    rs = [r for r in G.get("rows", []) if any(str(r.get(f"PRO16A.{k}", "")).strip() not in ("", "NA") for k in "ABCDEXZ")]
    if not rs:
        raise LookupError("no PRO16A answers")
    T = len(rs)
    cnt = lambda g, k: sum(1 for r in g if _is1(r, f"PRO16A.{k}"))
    rk = sorted([(lab_, cnt(rs, k)) for k, lab_ in FIN], key=lambda x: -x[1])
    key = (f"{cap(rk[0][0])} were the most frequently reported source of financing for examples in {L}, cited for {of(rk[0][1], T, 'examples')}, "
           f"followed by {rk[1][0]} ({N(rk[1][1])}) and {rk[2][0]} ({N(rk[2][1])}).")
    s1 = []
    for ld, name in LEADS:
        g = [r for r in rs if _lead(r) == ld]
        if not g:
            continue
        r2 = sorted([(lab_, cnt(g, k)) for k, lab_ in FIN], key=lambda x: -x[1])
        s1.append(f"For {name} examples, the most common source was {r2[0][0]}, cited for {of(r2[0][1], len(g))}, followed by {r2[1][0]} ({N(r2[1][1])})")
    multi = sum(1 for r in rs if sum(1 for k, _ in FIN if _is1(r, f"PRO16A.{k}")) > 1)
    us = [r for r in rs if _is1(r, "PRO09")]
    donors = sum(1 for r in G.get("rows", []) if str(r.get("PRO18B", "")).strip() not in ("", "NA"))
    s2 = [f"{of(multi, T, 'examples')} reported more than one source, so the sources add up to more than the number of examples",
          f"Among examples using the Recommendations, {of(cnt(us, 'C'), len(us))} were financed by international donors or organizations",
          f"Respondents did not know the source of financing for {N(cnt(rs, 'Z'))} examples, and {N(donors)} examples answered the open question on the donors or funding institutions involved"]
    return key, [para(*s1), para(*s2)]


# ---- 1 Dec 2026 (stage 3): restructured Tables 2.9, 2.12 and 5.1; aux files from the R scripts --------------------------------
def aux(name):
    """Rows of an aux CSV written by the R scripts next to the tables (tables/aux_*.csv)."""
    p = os.path.join(G.get("tdir", ""), name)
    if not os.path.exists(p):
        raise LookupError(f"{name} not found")
    return list(csv.DictReader(open(p, encoding="utf-8-sig")))


FORCE_NLAB = {"2.9": 1}
B.TABLE_EXACT.setdefault("2.9", {}).update({k.lower(): k for k in (
    "United Nations Children's Fund (UNICEF)", "Expert Group on Refugee, IDP and Statelessness Statistics (EGRISS)", "European Union (EU)",
    "Joint IDP Profiling Service (JIPS)", "United Nations Development Programme (UNDP)", "International Labour Organization (ILO)",
    "Statistics Sweden", "Deutsche Gesellschaft für Internationale Zusammenarbeit (GIZ)")})   # year columns full of "–" are read as label columns by the parser


def relabel(t, path, nlab):
    p = B.FT()
    p.feed(open(path, encoding="utf-8").read())
    tb = p.tables[0]
    hgrid, body = B.expand(tb["thead"]), B.expand(tb["tbody"])
    cols = [c.strip() for c in hgrid[-1]]
    t.nlab, t.lab_heads, t.cols, t.top = nlab, cols[:nlab], cols[nlab:], None
    t.years = sorted(int(c) for c in t.cols if re.fullmatch(r"20\d\d", c))
    t.rows = [B.Row("data", None, [x.strip() for x in r[:nlab]], [x.strip() for x in r[nlab:]]) for r in body if any(x.strip() for x in r)]
    B.QA[:] = [q for q in B.QA if q[0] != t.id]
    return t


def _col(t, rx):
    c = next((c for c in t.cols if re.search(rx, c.lower())), None)
    if c is None:
        raise KeyError(f"{t.id}: column /{rx}/")
    return c


def _orgnames():
    """Full name at first mention, the short form after."""
    seen = set()
    def f(s):
        k = short_org(s)
        if k in seen:
            return k
        seen.add(k)
        return _org(s)
    return f


def t_2_9(t):
    L, P = years(t)
    F = min(t.years)
    rs = [r for r in rows(t) if not re.match(r"(other partners|examples naming)", lab(r).lower())]
    yr = [r for r in rs if Vn(t, r, L) is not None]
    cn, cf, ct = _col(t, r"^named as a partner"), _col(t, r"financial"), _col(t, r"technical")
    cur = rank([(lab(r), V(t, r, L)) for r in yr])
    prv = rank([(lab(r), V(t, r, P)) for r in yr])
    pv = dict(prv)
    base = find(t, ["examples naming"])
    E, EF, ET = V(t, base, cn), V(t, base, cf), V(t, base, ct)
    nm = _orgnames()
    wn = lambda nm_, v: f"{nm_}, with {N(v)}" if nm_.endswith(")") else f"{nm_} ({N(v)})"
    key = (f"{nm(cur[0][0])} {'remained' if cur[0][0] == prv[0][0] else 'became'} the partner mentioned most often in examples with partnerships in {L} ({N(cur[0][1])}), "
           f"followed by {wn(nm(cur[1][0]), cur[1][1])}, and {wn(nm(cur[2][0]), cur[2][1])}. "
           f"Of the {N(E)} examples reported in {L} that named at least one partner, {N(ET)} named a partner giving technical support and {N(EF)} a partner giving financial support.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) (?=[A-Z])", key))
    s1 = [f"Compared with {P}, mentions of {nm(cur[0][0])} {chg(cur[0][1], pv.get(cur[0][0]))}, " + join([f"those of {nm(k)} {chg(v, pv.get(k))}" for k, v in cur[1:3]])]
    named_ = [r for r in rs if not lab(r).lower().startswith("other")]
    gf = groups_of([(nm(lab(r)), V(t, r, cf)) for r in named_])
    gt = groups_of([(nm(lab(r)), V(t, r, ct)) for r in named_])
    s2 = [f"{cap(join(gf[0][0]))} {'was' if len(gf[0][0]) == 1 else 'were'} named most often as giving financial support in {L} ({N(gf[0][1])} examples{' each' if len(gf[0][0]) > 1 else ''}), followed by "
          + join([gphr(g) for g in gf[1:3]]),
          f"For technical support, {join(gt[0][0])} led ({N(gt[0][1])}), followed by " + join([gphr(g) for g in gt[1:3]])]
    return key, [para(*s1), para(*s2)]


# 1 Dec 2026: the Table 2.12 headers were shortened in R ("Strategy, plan or policy" etc.); both wordings are matched
USE_COLS = [(r"^(national or sub-national|strategy, plan)", "a national or sub-national strategy, plan or policy"), (r"^law", "a law or regulation"),
            (r"^(decisions on budget|budget or funding)", "decisions on budget or funding"), (r"^(reporting to international|international reporting)", "reporting to international bodies"),
            (r"^(humanitarian|response plan)", "a humanitarian or development response plan or programme"), (r"^other official", "another official purpose")]

STATUS13 = [("Completed", "Completed", NAVY), ("Ongoing or recurring", "Ongoing or recurring", "#4cc3c9"),
            ("Implementation", "In implementation", "#3d6cc0"), ("Design or planning", "Design or planning", "#9ab8e6"),
            ("Other", "Other or don't know", "#c9a96b"), ("Don't know", "Other or don't know", "#c9a96b"),
            ("Not asked (no progress reported)", "No progress reported or not known", "#c3c8d2")]


def _end13(r):
    """(end year, open-ended?) of one update in aux_2.13: the new end year if it changed."""
    e = r["new_end_year"] if r["end_year_changed"] == "Yes" and r["new_end_year"].strip() else r["end_year_first_reported"]
    e = e.strip()
    if not e or e == "9999":
        return None, True
    return int(e), False


def t_2_12(t):
    L = G["L"]
    bl = _blocks(t)
    new = next(v for k, v in bl.items() if k.startswith("examples reported"))
    upd = next(v for k, v in bl.items() if k.startswith("updates"))
    ce, ca = _col(t, r"^examples or updates"), _col(t, r"^at least one official use$")
    cno, cdk = _col(t, r"^not used"), _col(t, r"^don't know")
    uc = [(_col(t, rx), ph) for rx, ph in USE_COLS]
    gtot = lambda rs: next(r for r in rs if (r.group or "").lower() == "total" and is_total(r))
    ltot = lambda rs, k: next((r for r in rs if k in (r.group or "").lower() and is_total(r)), None)
    tn, tu = gtot(new), gtot(upd)
    T, A, U, AU = V(t, tn, ce), V(t, tn, ca), V(t, tu, ce), V(t, tu, ca)
    rn = rank([(ph, V(t, tn, c)) for c, ph in uc])
    ru = rank([(ph, V(t, tu, c)) for c, ph in uc])
    key = (f"Results of {of(A, T, 'examples')} reported in {L} were used, or are planned to be used, for at least one official purpose, "
           f"most often for {rn[0][0]} ({N(rn[0][1])}), followed by {rn[1][0]} ({N(rn[1][1])}) and {rn[2][0]} ({N(rn[2][1])}).")
    # examples reported in the year
    parts = []
    for k, name in LEADS:
        r = ltot(new, k)
        if r is not None and V(t, r, ce):
            parts.append(f"{N(V(t, r, ca))} of {N(V(t, r, ce))} {name} examples ({pc(V(t, r, ca), V(t, r, ce))})")
    us = next(r for r in new if (r.group or "").lower() == "total" and lab(r).lower().startswith("using"))
    nu = next(r for r in new if (r.group or "").lower() == "total" and lab(r).lower().startswith("not using"))
    a1, b1, a2, b2 = V(t, us, ca), V(t, us, ce), V(t, nu, ca), V(t, nu, ce)
    s1 = ["An official use was reported for " + join(parts),
          (f"Examples using the Recommendations reported an official use {'more often' if a1 / b1 > a2 / b2 else 'less often'} ({N(a1)} of {N(b1)}, {pc(a1, b1)}) than the others ({N(a2)} of {N(b2)}, {pc(a2, b2)})")]
    # updates on earlier examples
    rnd = [r for r in upd if (r.group or "").lower() == "total" and re.match(r"gain \d{4}", lab(r).lower())]
    s2 = [f"Of the {N(U)} updates given in {L} on examples first reported from {lab(rnd[0])[-4:]} to {lab(rnd[-1])[-4:]}, {N(AU)} ({pc(AU, U)}) reported at least one official use, "
          f"from {N(V(t, rnd[0], ca))} of {N(V(t, rnd[0], ce))} for the {lab(rnd[0])[-4:]} examples to {N(V(t, rnd[-1], ca))} of {N(V(t, rnd[-1], ce))} for those from {lab(rnd[-1])[-4:]}"]
    s2.append(f"{cap(ru[0][0])} was again the leading use ({N(ru[0][1])})" if ru[0][0] == rn[0][0] else f"The leading use for updates was {ru[0][0]} ({N(ru[0][1])})")
    sh = [(ph, V(t, tn, c) / T, V(t, tu, c) / U) for c, ph in uc]
    d = max(sh, key=lambda x: x[2] - x[1])
    if d[2] > d[1]:
        s2.append(f"{cap(d[0])} was relatively more frequent among updates ({int(100 * d[2] + 0.5)} per cent) than among new examples ({pc(d[1] * T, T)})")
    # progress of the updated examples (aux_2.13, the timeline below the table)
    s3 = []
    try:
        a = aux("aux_2.13.csv")
        prog = sum(1 for r in a if r["progress_since_last_report"] == "Yes")
        st = lambda k: sum(1 for r in a if r["status_2026"] == k)
        ch = [r for r in a if r["end_year_changed"] == "Yes"]
        ny = top1([(y, sum(1 for r in ch if r["new_end_year"] == y)) for y in {r["new_end_year"] for r in ch if r["new_end_year"]}]) if ch else None
        s3 = [f"The timeline after the table follows the same {N(len(a))} updates: {N(prog)} reported progress since the last report, and {N(st('Completed'))} described the example as completed in {L}, "
              f"{N(st('Ongoing or recurring'))} as ongoing or recurring and {N(st('Implementation'))} as in implementation",
              f"A change of end year was reported in {N(len(ch))} updates" + (f", most often to {ny[0]}" if ny else "")]
        if len(a) != U:
            qa(t.id, f"aux_2.13.csv has {len(a)} updates, the table {U}")
    except Exception as e:
        qa(t.id, f"timeline sentences left out ({type(e).__name__}: {e})")
    out = [para(*s1), para(*s2)]
    if s3:
        out.append(para(*s3))
    return key, out


def t_5_1(t):
    ys = sorted({int(x) for x in (t.top or []) if x.strip().isdigit()})
    if len(ys) < 2:
        raise LookupError("year column groups expected")
    L, P, F = ys[-1], ys[-2], ys[0]
    VT = lambda r, c, y: t.v(r, c, str(y)) or 0
    C = ["Planning stage", "Implementation (in progress)", "Completed (fulfilled)", "All pledges"]
    st = lambda r, y: [VT(r, c, y) for c in C]
    tot = find(t, r"^total$")
    same = all(st(r, L) == st(r, P) for r in rows(t))
    Y = P if same else L          # the latest year with its own data
    Y0 = F if same else P
    pl, ip, cp, al = st(tot, Y)
    pl0, ip0, cp0, al0 = st(tot, Y0)
    R, R0 = pl + ip + cp, pl0 + ip0 + cp0
    key = (f"Progress updates were available for {N(R)} of {N(al)} GRF pledges on statistical inclusion in {Y}, compared with {N(R0)} of {N(al0)} in {Y0}. "
           f"In {Y}, {N(ip)} pledges were in implementation, {N(cp)} were fulfilled and {N(pl)} were in the planning stage.")
    key = " ".join(fin(s) for s in re.split(r"(?<=\.) (?=[A-Z])", key))
    grf, gain, nod = find(t, ["grf database"]), find(t, ["gain"]), find(t, ["no data"])
    s = [f"The GRF Database provided the update for {N(VT(grf, C[3], Y))} pledges in {Y} and GAIN Survey data for {N(VT(gain, C[3], Y))}, while no update was available for {N(VT(nod, C[3], Y))}",
         f"Fulfilled pledges {chg(cp, cp0, Y0, Y)}"]
    leads = [(tx(lab(r)), VT(r, C[3], Y), VT(r, C[2], Y)) for r in rows(t) if lab(r).lower() in
             ("states", "international organizations", "civil society organizations", "academics and researchers", "private sector organizations")]
    lr = sorted(leads, key=lambda x: -x[1])
    s.append(f"{cap(lr[0][0])} held the most pledges ({N(lr[0][1])}), followed by {lr[1][0]} ({N(lr[1][1])}), and {N(lr[0][2])} of the {N(cp)} fulfilled pledges were those of {lr[0][0]}")
    if same:
        s.append(f"No newer progress data were available for {L}, so the {L} columns repeat the {P} figures [to confirm]")
    return key, [para(*s)]


# ---- Visuals added on 1 Dec 2026 (stage 3): 2.12.d text on the 2.12.c page, 2.13 timeline on the 2.12 page, charts on the 6.1 and 6.2 pages
def _quote(s, k=110):
    s = re.sub(r"\s+", " ", s).strip().rstrip(".")
    s = s.replace("’", "'")
    return s if len(s) <= k else s[:k].rsplit(" ", 1)[0] + "…"


def x_2_12_d():
    """A paragraph from aux_2.12.d.csv: the themes of the other official purposes, with three short quotes."""
    a = aux("aux_2.12.d.csv")
    nn = sum(1 for r in a if r["source"].lower().startswith("new"))
    nu = len(a) - nn
    th = {}
    for r in a:
        th.setdefault((int(r["theme_order"]), r["theme"]), []).append(r)
    gs = groups_of([(k[1][0].lower() + k[1][1:], len(v)) for k, v in sorted(th.items())])
    s1 = (f"The {N(len(a))} answers that described another official use came from {N(nn)} examples reported in {G['L']} and {N(nu)} updates")
    big = sorted(th.items(), key=lambda kv: (-len(kv[1]), kv[0][0]))[:3]
    qs = []
    for (o, nm_), rs in big:
        cand = sorted([r["answer_short"] for r in rs if 18 <= len(r["answer_short"].strip()) <= 95], key=lambda s: -len(s))
        if cand:
            qs.append(f"{nm_.lower()} (“{_quote(cand[0])}”)")
    s2 = "Answers on the three largest themes, translated into English where needed, include " + "; ".join(qs) if qs else ""
    body = para(s1, s2)
    html_ = (f'<div class="xvis oth"><h3>Other official purposes described</h3><p>{rich(body)}</p></div>')
    h = text_h([body], 76, None, bpt=8.6) + 9
    return html_, h


def svg_timeline(a, W=500):
    """One bar per update (aux_2.13): start year to end year, coloured by status in the current year; dot = year first reported."""
    L = G["L"]
    AX0, AX1 = 2013, 2031
    order = {k: i for i, (k, _, _) in enumerate(STATUS13)}
    col = {k: c for k, _, c in STATUS13}
    rounds = sorted({r["year_first_reported"] for r in a})
    x0, x1 = 62, 318
    xv = lambda y: x0 + (x1 - x0) * (min(max(y, AX0), AX1) - AX0) / (AX1 - AX0)
    rh, gap, top = 3.2, 10, 24
    sw = 2.0
    H = top + len(a) * rh + len(rounds) * gap + 18
    o = [f'<svg viewBox="0 0 {W} {H:.0f}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>']
    # year grid
    for y in range(AX0, AX1 + 1):
        xx = xv(y)
        strong = y == L
        o.append(f'<line x1="{xx:.1f}" x2="{xx:.1f}" y1="{top - 4}" y2="{H - 14:.1f}" stroke="{"#e86b6b" if strong else "#e6ebf2"}" stroke-width="{0.8 if strong else 0.5}"/>')
        if strong or (y % 2 == 1 and abs(y - L) > 1):
            o.append(f'<text x="{xx + (xv(y + 1) - xx) / 2:.1f}" y="{H - 6:.1f}" font-size="6" fill="{"#c0392b" if strong else "#6b7385"}" text-anchor="middle">{y}</text>')
    o.append(f'<text x="{xv(L) + 2:.1f}" y="{top - 6}" font-size="6" fill="#c0392b">GAIN {L}</text>')
    o.append(f'<text x="{x0}" y="{top - 14}" font-size="6.6" font-weight="700" fill="{NAVY}">Each line is one update: from the start year to the end year</text>')
    y = top
    for rd in rounds:
        rs = sorted([r for r in a if r["year_first_reported"] == rd],
                    key=lambda r: (order.get(r["status_2026"], 99), int(r["start_year"] or rd), r["proj_code"]))
        o.append(f'<text x="{x0 - 4}" y="{y + 5:.1f}" font-size="6.4" font-weight="700" fill="{NAVY}" text-anchor="end">GAIN {rd}</text>'
                 f'<text x="{x0 - 4}" y="{y + 12:.1f}" font-size="5.8" fill="#6b7385" text-anchor="end">{len(rs)} updates</text>')
        for r in rs:
            yc = y + rh / 2
            s = int(r["start_year"]) if r["start_year"].strip() else int(rd)
            e, open_ = _end13(r)
            c = col.get(r["status_2026"], "#c3c8d2")
            xs = xv(s)
            xe = xv(AX1) if open_ else xv(e + 1)
            if open_:
                o.append(f'<line x1="{xs:.1f}" x2="{xv(L + 1):.1f}" y1="{yc:.2f}" y2="{yc:.2f}" stroke="{c}" stroke-width="{sw}"/>'
                         f'<line x1="{xv(L + 1):.1f}" x2="{xe:.1f}" y1="{yc:.2f}" y2="{yc:.2f}" stroke="{c}" stroke-width="{sw}" stroke-dasharray="1.2 1.2"/>')
            else:
                o.append(f'<line x1="{xs:.1f}" x2="{max(xe, xs + 1):.1f}" y1="{yc:.2f}" y2="{yc:.2f}" stroke="{c}" stroke-width="{sw}"/>')
            if s < AX0:
                o.append(f'<path d="M{xs - 2.5:.1f},{yc:.2f} l2,-0.9 v1.8 z" fill="{c}"/>')
            if r["end_year_changed"] == "Yes" and r["end_year_first_reported"].strip() not in ("", "9999"):
                xo = xv(int(r["end_year_first_reported"]) + 1)
                o.append(f'<line x1="{xo:.1f}" x2="{xo:.1f}" y1="{yc - 1.6:.2f}" y2="{yc + 1.6:.2f}" stroke="#111" stroke-width="0.7"/>')
            yf = int(r["year_first_reported"])
            o.append(f'<circle cx="{xv(yf) + (xv(yf + 1) - xv(yf)) / 2:.1f}" cy="{yc:.2f}" r="1.05" fill="#fff" stroke="#111" stroke-width="0.35"/>')
            y += rh
        y += gap
    # right panel: status in the current year by round
    px0, px1 = 352, W - 8
    o.append(f'<text x="{px0}" y="{top - 14}" font-size="6.6" font-weight="700" fill="{NAVY}">Status in {L}, by round first reported</text>')
    labs_ = list(dict.fromkeys(l for _, l, _ in STATUS13))
    lcol = {l: c for _, l, c in reversed(STATUS13)}
    nmax = max(sum(1 for r in a if r["year_first_reported"] == rd) for rd in rounds)
    yy = top
    for rd in rounds:
        rs = [r for r in a if r["year_first_reported"] == rd]
        o.append(f'<text x="{px0}" y="{yy + 5}" font-size="6.2" fill="#4b5468">GAIN {rd} ({len(rs)})</text>')
        cx = px0
        for l in labs_:
            n = sum(1 for r in rs if dict((k, ll) for k, ll, _ in STATUS13).get(r["status_2026"]) == l)
            if not n:
                continue
            w = (px1 - px0) * n / nmax
            o.append(f'<rect x="{cx:.1f}" y="{yy + 8}" width="{w:.1f}" height="9" fill="{lcol[l]}"/>')
            if w > 7:
                o.append(f'<text x="{cx + w / 2:.1f}" y="{yy + 14.6}" font-size="5.6" font-weight="700" fill="{"#fff" if l in ("Completed", "In implementation") else "#1f2230"}" text-anchor="middle">{n}</text>')
            cx += w
        yy += 26
    yy += 4
    for l in labs_:
        o.append(f'<rect x="{px0}" y="{yy}" width="7" height="5" fill="{lcol[l]}"/><text x="{px0 + 10}" y="{yy + 4.6}" font-size="6" fill="#1f2230">{esc(l)}</text>')
        yy += 9
    yy += 3
    o.append(f'<circle cx="{px0 + 3.5}" cy="{yy + 2.5}" r="1.5" fill="#fff" stroke="#111" stroke-width="0.5"/><text x="{px0 + 10}" y="{yy + 4.6}" font-size="6" fill="#1f2230">Year first reported in GAIN</text>')
    yy += 9
    o.append(f'<line x1="{px0 + 3.5}" x2="{px0 + 3.5}" y1="{yy}" y2="{yy + 5}" stroke="#111" stroke-width="0.8"/><text x="{px0 + 10}" y="{yy + 4.6}" font-size="6" fill="#1f2230">End year first reported, if changed</text>')
    yy += 9
    o.append(f'<line x1="{px0}" x2="{px0 + 7}" y1="{yy + 2.5}" y2="{yy + 2.5}" stroke="#6b7385" stroke-width="1.35" stroke-dasharray="1.2 1.2"/><text x="{px0 + 10}" y="{yy + 4.6}" font-size="6" fill="#1f2230">No end year (ongoing) or not reported</text>')
    o.append("</svg>")
    return "".join(o), H


def x_2_13():
    a = aux("aux_2.13.csv")
    svg, H = svg_timeline(a)
    early = sum(1 for r in a if r["start_year"].strip() and int(r["start_year"]) < 2013)
    note = (f"The chart shows the {len(a)} updates given in {G['L']} on {len({r['proj_code'] for r in a})} examples first reported in GAIN from "
            f"{min(r['year_first_reported'] for r in a)} to {max(r['year_first_reported'] for r in a)} (several respondents can update the same example). "
            f"Lines run from the start year to the end of the end year, using the new end year where it changed; "
            + (f"{words(early) if early < 10 else early} updates on examples that started before 2013 are cut at the left edge; " if early else "")
            + "where the start year is missing, the line starts in the year first reported. The colour gives the status reported in "
            f"{G['L']}; no progress reported or not known covers the updates that reported no progress or did not answer.")
    html_ = (f'<div class="xvis"><h3>Timeline of the updated examples, by GAIN round first reported and status in {G["L"]}</h3>'
             f'{svg}<p class="note">{esc(note)}</p></div>')
    h = H * CW / 500 + 6 + nlines(note, CW, 6.6, 0.52) * 6.6 * PT * 1.35 + 3
    return html_, h


SRC9 = ["Survey", "Administrative data", "Census", "Data integration", "Non-traditional", "Strategy", "Guidance/toolkit", "Workshop/training", "Other"]
PLAN_C, REP_C = ("#e1e5ec", "#8a93a6"), ("#d3dcef", NAVY)


def _planned():
    a = [r for r in aux("aux_6.1_planned_vs_reported.csv") if r["lead"] == "Overall"]
    pairs = [("future_listed_gain2024_for2025", "reported_gain2025"), ("future_listed_gain2025_for2026", "reported_gain2026")]
    out = []
    for fl, rp in pairs:
        bf, br = int(a[0]["examples_" + fl]), int(a[0]["examples_" + rp])
        items = []
        for s in SRC9:
            r = next((x for x in a if x["source"] == s), None)
            if r is None:
                continue
            items.append((s, int(r["all_" + fl] or 0), int(r["all_" + rp] or 0)))
        y1 = re.search(r"gain(\d{4})", fl).group(1); y2 = re.search(r"gain(\d{4})", rp).group(1)
        out.append((y1, y2, bf, br, items))
    return out


def stack_panels(panels, legend_items=None, note=None, W=300):
    """[(title, svg, H)] stacked in one SVG of width W, with an optional legend on top and a note below."""
    o, y = [], 2
    if legend_items:
        lg, ly = legend(legend_items, 4, 8, W - 4)
        o.append(lg); y = ly + 10
    for title, svg, H in panels:
        o.append(f'<text x="2" y="{y + 7}" font-size="7" font-weight="700" fill="{NAVY}">{esc(title)}</text>')
        y += 9
        inner = re.sub(r"^<svg[^>]*>", "", svg).rsplit("</svg>", 1)[0]
        o.append(f'<g transform="translate(0,{y:.1f})">{inner}</g>')
        y += H + 2
    if note:
        for ln in wrapw(note, 78):
            o.append(f'<text x="2" y="{y + 6}" font-size="5.6" fill="#5b6478">{esc(ln)}</text>')
            y += 7
    return f'<svg viewBox="0 0 {W} {y + 3:.0f}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>' + "".join(o) + "</svg>", y + 3


def x_6_1():
    panels = []
    leg = [("Future examples listed a year before", PLAN_C[1], "dot"), ("Examples reported", REP_C[1], "dot")]
    for y1, y2, bf, br, items in _planned():
        it = [(s, [100 * f / bf, 100 * r / br]) for s, f, r in items]
        svg, H = svg_hlolli(it, [PLAN_C, REP_C], suffix="%", rh=11, fixed_max=80)
        panels.append((f"Listed for {y2} in GAIN {y1} (n={bf}); reported in GAIN {y2} (n={br})", svg, H))
    note = ("Per cent of examples naming each data source or tool, counting all sources reported for an example, so that GAIN 2024 "
            "(no main source asked) can be compared. Reported examples are not only those listed a year before.")
    return stack_panels(panels, leg, note)


def x_6_2():
    a = aux("aux_6.2_compare.csv")
    cats = [("Population group", "By population group"), ("Region", "By region"), ("Example lead", "By example lead")]
    panels = []
    for c, title in cats:
        rs = [r for r in a if r["category"] == c and r["source"] == "Total"]
        panels.append((title, [(B.disp(r["label"]).replace(" examples", ""), int(r["future_listed_gain2025"]), int(r["future_listed_gain2026"])) for r in rs]))
    src = {}
    for r in a:
        if r["category"] == "Example lead" and r["source"] != "Total":
            d = src.setdefault(r["source"], [0, 0]); d[0] += int(r["future_listed_gain2025"]); d[1] += int(r["future_listed_gain2026"])
    panels.append(("By main data source or tool", [(s, v[0], v[1]) for s, v in sorted(src.items(), key=lambda kv: -(kv[1][0] + kv[1][1])) if v[0] or v[1]]))
    t25 = sum(f for _, f, _ in panels[0][1]); t26 = sum(r for _, _, r in panels[0][1])
    out = []
    for title, it in panels:
        svg, H = svg_hlolli([(l, [f, r]) for l, f, r in it], [PLAN_C, REP_C], rh=10)
        out.append((title, svg, H))
    leg = [(f"Listed in GAIN 2025 (n={t25})", PLAN_C[1], "dot"), (f"Listed in GAIN {G['L']} (n={t26})", REP_C[1], "dot")]
    return stack_panels(out, leg, "Future examples, counted once in each panel. Main source: the main data source or tool of the example.")


EXTRAS = {"2.12.c": ("side", x_2_12_d), "2.12": ("post", x_2_13)}
NOT_REPLICA = {"6.1"}   # the 6.1 chart is the planned-versus-reported comparison, not Figure 7 of the Annual Report



TEXT = {k[2:].replace("_", "."): v for k, v in list(globals().items()) if k.startswith("t_") and callable(v)}
SHORT = {"2.12.d", "2.14.b", "2.14.c", "3.1", "4.1", "5.1", "5.2"}


# ============================================================================
# 4. References, titles, footnotes (2025 mapping as placeholder)
# ============================================================================
REF25 = {"1.1": "Figure 2, pg. 25", "1.2": "Figure 3, pg. 26", "1.3": "pg. 25", "1.4.a": "Figure 5, pg. 28",
         "1.6": "Figure 4, pg. 26", "2.1": "pg. 30", "2.3": "pg. 30", "2.5": "pg. 28", "2.6": "Figure 6, pg. 29",
         "2.8": "pg. 29", "2.9": "pg. 29", "6.1": "Figure 7, pg. 31"}
NEW_TABLES = {"1.7.b", "2.12.a", "2.12.b", "2.12.c", "2.12.d", "2.13", "2.14.a", "2.14.b", "2.14.c", "2.15"}
SEC_NAMES = {"1": "Overall Trends", "2": "Analysis of Implementation Examples", "3": "Methodological Developments",
             "4": "EGRISS Publications", "5": "Global Refugee Forum Pledges", "6": "Future/Expected Examples"}
CHARTED = {"1.1", "1.2", "1.4.a", "1.6", "2.6", "6.1", "6.2"}   # 1 Dec 2026: 6.1 now planned versus reported, 6.2 2025 versus 2026

# Version 2 review (1 Dec 2026): draft texts for the Legacy tables with the example leads as column groups (made in R)
def _wv(t, r, col, top):
    v = t.v(r, col, top)
    return 0 if v is None else v


def t_2_3_w(t):
    A, L = "All examples", G["L"]
    recs = [r for r in rows(t) if lab(r) in ("IRRS", "IRIS", "IROSS", "Mixed", "Undetermined")]
    srcs = [r for r in rows(t) if r not in recs and not is_total(r)]
    tot = sum(_wv(t, r, "Total", A) for r in recs); yes = sum(_wv(t, r, "Yes", A) for r in recs)
    dk = sum(_wv(t, r, "Don't know or no response", A) for r in recs)
    share = sorted(((lab(r), _wv(t, r, "Yes", A) / _wv(t, r, "Total", A)) for r in recs if _wv(t, r, "Total", A) >= 5), key=lambda x: -x[1])
    sshare = sorted(((tx(lab(r)), _wv(t, r, "Yes", A), _wv(t, r, "Total", A)) for r in srcs if _wv(t, r, "Total", A) >= 5), key=lambda x: -x[1] / x[2])
    cy = sum(_wv(t, r, "Yes", "Country-led") for r in recs); ct = sum(_wv(t, r, c, "Country-led") for r in recs for c in ("Yes", "No", "Don't know or no response"))
    iy = sum(_wv(t, r, "Yes", "Institution-led") for r in recs); it = sum(_wv(t, r, c, "Institution-led") for r in recs for c in ("Yes", "No", "Don't know or no response"))
    key = f"Of the {N(tot)} examples using the Recommendations in {L}, {N(yes)} ({pc(yes, tot)}) were known to have informed a policy, strategy or programme."
    p = para(f"The share was highest among examples using the {share[0][0]} ({pc(share[0][1], 1)}) and lowest among those using the {share[-1][0]} ({pc(share[-1][1], 1)})" if len(share) > 1 else "",
             f"By main data source or tool, it ranged from {sshare[0][0]} ({N(sshare[0][1])} of {N(sshare[0][2])}, {pc(sshare[0][1], sshare[0][2])}) to {sshare[-1][0]} ({N(sshare[-1][1])} of {N(sshare[-1][2])}, {pc(sshare[-1][1], sshare[-1][2])})" if len(sshare) > 1 else "",
             f"Country-led examples reported a known policy use in {N(cy)} of {N(ct)} cases ({pc(cy, ct)}) and institution-led examples in {N(iy)} of {N(it)} ({pc(iy, it)})" if ct and it else "",
             f"For {N(dk)} examples the respondent did not know or did not answer")
    return key, [p]


def t_2_7_w(t):
    L, A = str(G["L"]), "All examples"
    fr = find(t, ["challenges faced"], None); nr = find(t, ["no challenges"], None)
    f, n_ = _wv(t, fr, L, A), _wv(t, nr, L, A)
    cf, inf = _wv(t, fr, L, "Country-led"), _wv(t, fr, L, "Institution-led")
    types = [(tx(lab(r)), _wv(t, r, L, A)) for r in rows(t) if r not in (fr, nr) and not re.search(r"no response|^other$", lab(r).lower())]
    types = [x for x in types if x[1] > 0]
    key = f"In {L}, {N(f)} examples using the Recommendations faced challenges in applying them ({N(cf)} country-led and {N(inf)} institution-led), while {N(n_)} reported none."
    p = para(f"The challenges most often named were {ranked(types, 3)}" if types else "",
             f"Compared with {N(_wv(t, fr, str(int(L) - 1), A))} examples in {int(L) - 1}, the number facing challenges {'rose' if f > _wv(t, fr, str(int(L) - 1), A) else 'fell' if f < _wv(t, fr, str(int(L) - 1), A) else 'was unchanged'}")
    return key, [p]


def t_2_6_w(t):
    # 2 Dec 2026 (Filip, V4): Table 2.6 with leads as columns, like Table 2.7
    L, A = str(G["L"]), "All examples"; P = str(int(L) - 1)
    fr = find(t, ["challenges faced"], None); nr = find(t, ["no challenges"], None)
    f, n_, fp = _wv(t, fr, L, A), _wv(t, nr, L, A), _wv(t, fr, P, A)
    cf, inf = _wv(t, fr, L, "Country-led"), _wv(t, fr, L, "Institution-led")
    blk = [r for r in rows(t) if r not in (fr, nr) and not re.search(r"no response|^other$|^don't know", lab(r).lower())]
    types = [x for x in ((tx(lab(r)), _wv(t, r, L, A)) for r in blk) if x[1] > 0]
    ct = [x for x in ((tx(lab(r)), _wv(t, r, L, "Country-led")) for r in blk) if x[1] > 0]
    it = [x for x in ((tx(lab(r)), _wv(t, r, L, "Institution-led")) for r in blk) if x[1] > 0]
    key = (f"In {L}, {N(f)} examples faced challenges in implementation ({N(cf)} country-led and {N(inf)} institution-led), while {N(n_)} reported none. "
           f"The number facing challenges {'rose' if f > fp else 'fell' if f < fp else 'was unchanged'} from {N(fp)} in {P}.")
    p = para(f"The challenges most often named were {ranked(types, 3)}" if types else "",
             f"For country-led examples the most common were {ranked(ct, 2)}" if ct else "",
             f"For institution-led examples they were {ranked(it, 2)}" if it else "",
             "An example can report more than one challenge")
    return key, [p]


def t_6_1_w(t):
    L = G["L"]
    tot = find(t, "^total$")
    T, C, I = (_wv(t, tot, c, None) for c in ("All examples", "Country-led", "Institution-led"))
    src = [(tx(lab(r)), _wv(t, r, "All examples", None)) for r in rows(t) if not is_total(r)]
    c_src = [(tx(lab(r)), _wv(t, r, "Country-led", None)) for r in rows(t) if not is_total(r)]
    i_src = [(tx(lab(r)), _wv(t, r, "Institution-led", None)) for r in rows(t) if not is_total(r)]
    key = f"A total of {N(T)} future examples were reported in {L}: {N(C)} country-led and {N(I)} institution-led (including CSO-led and other examples)."
    p = para(f"Across all leads the most common planned main source is {ranked(src, 3)}",
             f"Country-led future examples rely most on {ranked(c_src, 2)}, institution-led ones on {ranked(i_src, 2)}")
    return key, [p]


def t_2_14_b_w(t):
    L = G["L"]
    part = [r for r in rows(t) if not re.search(r"^(other partners|examples with)", lab(r).lower())]
    ex = find(t, ["examples with support"])
    fin_ = sorted(((short_org(lab(r)), _wv(t, r, "Total", "Financial support")) for r in part), key=lambda x: -x[1])
    tec = sorted(((short_org(lab(r)), _wv(t, r, "Total", "Technical support")) for r in part), key=lambda x: -x[1])
    fe, te = _wv(t, ex, "Total", "Financial support"), _wv(t, ex, "Total", "Technical support")
    key = f"In {L}, {N(te)} examples received technical support and {N(fe)} financial support from at least one named partner; {tec[0][0]} was named most often for technical support ({N(tec[0][1])}) and {fin_[0][0]} for financial support ({N(fin_[0][1])})."
    p = para(f"Other partners most often named for technical support were {ranked(tec[1:], 3)}",
             f"For financial support they were {ranked(fin_[1:], 3)}")
    return key, [p]


def t_2_9_w(t):
    L = str(G["L"])
    part = [r for r in rows(t) if not re.search(r"^(other partners|examples naming)", lab(r).lower())]
    ex = find(t, ["examples naming"])
    top = sorted(((short_org(lab(r)), V(t, r, L)) for r in part), key=lambda x: -x[1])
    tot = sorted(((short_org(lab(r)), V(t, r, "Total")) for r in part), key=lambda x: -x[1])
    fin_ = sorted(((short_org(lab(r)), V(t, r, f"Financial support, {L}")) for r in part), key=lambda x: -x[1])
    tec = sorted(((short_org(lab(r)), V(t, r, f"Technical support, {L}")) for r in part), key=lambda x: -x[1])
    key = f"{top[0][0]} was the partner named most often in {L} ({N(top[0][1])} of {N(V(t, ex, L))} examples naming a partner), followed by {ranked(top[1:], 2)}."
    p = para(f"Since 2021, the partners named most often have been {ranked(tot, 3)}",
             f"In {L}, {tec[0][0]} was named most often for technical support ({N(tec[0][1])}) and {fin_[0][0]} for financial support ({N(fin_[0][1])})")
    return key, [p]


def t_2_12_w(t):
    L = G["L"]
    tots = [r for r in rows(t) if is_total(r)]
    new, upd, allr = tots[0], tots[1], tots[-1]
    n_col, o_col = "Examples or updates", "At least one official use"
    uses = [(tx(c), V(t, new, c)) for c in t.cols if c not in (n_col, o_col, "At least one official use (%)") and not re.search(r"not used|don't know", c.lower())]
    us = find(t, ["using the recommendations"], None)
    key = (f"Of the {N(V(t, new, n_col))} country-led examples reported in {L} that answered the question, {N(V(t, new, o_col))} ({pc(V(t, new, o_col), V(t, new, n_col))}) "
           f"were used, or are planned to be used, for at least one official purpose.")
    p = para(f"The most common uses were {ranked(uses, 3)}",
             f"Examples using the Recommendations reported an official use in {N(V(t, us, o_col))} of {N(V(t, us, n_col))} cases ({pc(V(t, us, o_col), V(t, us, n_col))})",
             f"Updates on {N(V(t, upd, n_col))} country-led examples from earlier rounds reported an official use in {N(V(t, upd, o_col))} ({pc(V(t, upd, o_col), V(t, upd, n_col))})")
    return key, [p]


# ---------------------------------------------------------------------------
# LEGACY VERSION (1 Dec 2026, Filip): GAIN_PRINT_VERSION=legacy builds the print from the Legacy R tables
# ("GAIN Tables 2026 Legacy": one table per script, before the merges of 1 Dec 2026). The tables that differ
# from the merged version take their draft text and chart from the 30 Nov 2026 builder
# (build_print2026_legacy_text.py); no lead-as-columns, no 2.12.d/2.13/6.1/6.2 extras, 1.4.a keeps its name.
# The regional profiles and everything else are the same in both versions.
LEGACY = os.environ.get("GAIN_PRINT_VERSION", "").lower() == "legacy"
# 2 Dec 2026 (Filip): other official purposes (2.11) moved after Table 2.4 as Table 2.5; 2.5-2.10 move down one.
# Shown number -> key the draft texts, charts and settings below were written for.
RENUM_IN = {"2.5": "2.11", "2.6": "2.5", "2.7": "2.6", "2.8": "2.7", "2.9": "2.8", "2.10": "2.9", "2.11": "2.10"} if LEGACY else {}
LEG_IDS = {"2.2", "2.8", "2.12.c",
           "2.12.d", "2.13", "2.14.a", "4.2", "5.1", "5.2", "6.2"}
LB = None
if LEGACY:
    import importlib.util as _ilu
    _sp = _ilu.spec_from_file_location("bp_legacy_text", os.path.join(HERE, "build_print2026_legacy_text.py"))
    LB = _ilu.module_from_spec(_sp); _sp.loader.exec_module(LB)
    LEG_IDS = {k for k in LEG_IDS if k in LB.TEXT}
    TEXT.update({k: LB.TEXT[k] for k in LEG_IDS})
    TEXT.update({"2.3": t_2_3_w, "2.6": t_2_6_w, "2.7": t_2_7_w, "6.1": t_6_1_w, "2.14.b": t_2_14_b_w, "2.9": t_2_9_w, "2.12": t_2_12_w})
    _t215 = TEXT.get("2.15")
    TEXT.update({"2.4": t_2_12_w, "2.11": LB.TEXT["2.12.c"], "2.12": LB.TEXT["2.13"]})   # 2 Dec 2026: uses table 2.4 (after 2.3); 2.12.c -> 2.11; 2.13 -> 2.12
    if _t215: TEXT["2.13"] = _t215                                                       # 2.15 -> 2.13   # version 2 review: leads as columns / merged (R)
    NEW_TABLES = NEW_TABLES | {"2.4", "2.11", "2.12", "2.13"}   # 2 Dec 2026: new in GAIN 2026 under their new numbers
    CHARTED = ((CHARTED - LEG_IDS) | (LB.CHARTED & LEG_IDS)) - {"6.1", "2.3", "2.7", "2.14.b", "2.9", "2.4"}
    SHORT = (SHORT - LEG_IDS) | (LB.SHORT & LEG_IDS)
    NOT_REPLICA = set()
    FORCE_NLAB = {}
    EXTRAS = {}



def ref_line(tid):
    if tid in REF25:
        return f"(Annual Report: {REF25[tid]})", "[2026 AR ref to confirm]"
    return "(Not in the Annual Report)", ("[new table; 2026 AR ref to confirm]" if tid in NEW_TABLES else "[2026 AR ref to confirm]")


def footnote(t, has_chart):
    L = G["L"]
    ref = REF25.get(t.id)
    if ref:
        m = re.match(r"(Figure \d+), pg\. (\d+)", ref)
        what = (f"{m.group(1)} on page {m.group(2)}" if m else f"analysis on page {ref.replace('pg. ', '')}")
        first = f"Table {getattr(t, 'num', t.id)} supports {what} in the {L} Annual Report" + (" (replicated above)." if has_chart and m else ".")
    else:
        first = f"Table {getattr(t, 'num', t.id)} is not featured in the {L} Annual Report."
    f = re.sub(r"\s+", " ", t.footnote or "").strip()
    f = re.sub(r"\s*Source: GAIN[^.]*\.", "", f)
    f = re.sub(r"`([^`]*)`", r"\1", f)
    f = re.sub(r"\bNOT\b", "not", f)
    parts = re.split(r"\s(?=\*{1,2}\s?['A-Z])", f)
    main, stars = parts[0], parts[1:]
    if main and not main.startswith("Table"):
        main = "In addition, the table shows: " + main[0].lower() + main[1:] if False else main
    return [first + " " + main] + stars


def clean_title(t):
    cap_ = re.sub(r"^\s*Table\s+[\d.a-z]+\s*:\s*", "", t.caption or "").strip()
    s = cap_ or t.title_src
    s = re.sub(r"(20\d\d)\s*[-\u2010\u2011\u2012]\s*(20\d\d)", "\\1\u2013\\2", s)
    return s


# ============================================================================
# 5. Charts (2025 style: pills with dots, donut, lollipops)
# ============================================================================
C_DARK, C_LIGHT, I_DARK, I_LIGHT = "#3d6cc0", "#c8d5ef", "#4cc3c9", "#c7edef"
FONT = "font-family=\"'Avenir Next', Avenir, 'Helvetica Neue', Arial, sans-serif\""


def wrapw(s, k):
    ws, out, cur = s.split(), [], ""
    for w in ws:
        if cur and len(cur) + 1 + len(w) > k:
            out.append(cur); cur = w
        else:
            cur = (cur + " " + w).strip()
    if cur:
        out.append(cur)
    return out


def nice_step(vmax, n=5):
    raw = max(vmax, 1) / n
    e = 10 ** math.floor(math.log10(raw))
    return next(m * e for m in (1, 2, 2.5, 5, 10) if m * e >= raw)


def legend(items, x, y, W):
    o, cx = [], x
    for lab_, col, kind in items:
        if cx > x and cx + 10 + len(lab_) * 3.3 > x + W:   # 3 Dec 2026: wrap before an item would run past the edge
            cx = x; y += 11
        if kind == "dot":
            o.append(f'<circle cx="{cx + 4}" cy="{y}" r="3.6" fill="{col}"/>')
        else:
            o.append(f'<circle cx="{cx + 4}" cy="{y}" r="3.4" fill="#fff" stroke="{col}" stroke-dasharray="1.2 1"/>'
                     f'<circle cx="{cx + 4}" cy="{y}" r="1.2" fill="{col}"/>')
        o.append(f'<text x="{cx + 10}" y="{y + 2.4}" font-size="6.6" fill="{col}">{esc(lab_)}</text>')
        cx += 16 + len(lab_) * 3.45
    return "".join(o), y


def svg_pills(groups, legend_items, W=300, H=215):
    """groups: [(xlabel, [(overall, using, light, dark), ...])]. 2025 Table 1.1 / 1.4.a style."""
    vals = [v for _, bars in groups for b in bars for v in b[:2] if v is not None]
    step = nice_step(max(vals + [1]), 5)
    top = step * math.ceil(max(vals + [1]) / step)
    lg, ly = legend(legend_items, 30, 8, W - 30)
    y0, y1 = ly + 24, H - 26
    yv = lambda v: y1 - (y1 - y0) * v / top
    o = [f'<svg viewBox="0 0 {W} {H}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>', lg]
    k = 0
    while k * step <= top + 1e-9:
        v = k * step
        o.append(f'<line x1="26" x2="{W - 4}" y1="{yv(v):.1f}" y2="{yv(v):.1f}" stroke="#e6ebf2" stroke-width="0.6"/>'
                 f'<text x="20" y="{yv(v) + 2.2:.1f}" font-size="6.4" fill="#6b7385" text-anchor="end">{B.n(v)}</text>')
        k += 1
    gw = (W - 34) / len(groups)
    nb = max(len(b) for _, b in groups)
    bw = min(16, gw * 0.7 / nb)
    for gi, (xl, bars) in enumerate(groups):
        if STORY_ON and xl == str(G.get("L")):   # 3 Dec 2026: the 2026 group sits on the pink of the table's 2026 column
            o.append(f'<rect x="{30 + gi * gw + 3:.1f}" y="{y0 - 16:.1f}" width="{gw - 6:.1f}" height="{y1 - y0 + 28:.1f}" rx="5" fill="#f3cccc" fill-opacity=".3"/>')
        gx = 30 + gi * gw + (gw - nb * bw - (nb - 1) * 3) / 2
        for bi, (ov, us, light, dark) in enumerate(bars):
            x = gx + bi * (bw + 3)
            cxm = x + bw / 2
            lk = STORY_ON and xl == str(G.get("L"))   # 3 Dec 2026: the 2026 numbers carry the same dot as the table cells they link to
            sd = -1 if bi == 0 else 1
            def ldot(tx, ty, txt, fs, ring):
                cx_ = tx + sd * (len(txt) * fs * 0.29 + 3.2)
                o.append(f'<circle data-k="{xl}|{bi}|{"o" if ring else "u"}" data-side="{sd}" cx="{cx_:.1f}" cy="{ty - fs * 0.34:.1f}" r="1.9" '
                         + (f'fill="#fff" stroke="{dark}" stroke-width="0.7"/>' if ring else f'fill="{dark}"/>'))
            if ov is not None:
                yt = yv(ov)
                o.append(f'<rect data-kp="{xl}|{bi}|o" x="{x:.1f}" y="{yt:.1f}" width="{bw:.1f}" height="{max(y1 - yt, 0.5):.1f}" rx="{bw / 2:.1f}" fill="{light}" fill-opacity="0.75" stroke="{dark}" stroke-width="0.5" stroke-dasharray="1.4 1.2"/>')
                o.append(f'<text x="{cxm:.1f}" y="{yt - 3:.1f}" font-size="6.6" font-weight="600" fill="{dark}" text-anchor="middle">{B.n(ov)}</text>')
                if lk:
                    ldot(cxm, yt - 3, B.n(ov), 6.6, True)
            if us is not None:
                yu = yv(us)
                o.append(f'<circle data-kp="{xl}|{bi}|u" cx="{cxm:.1f}" cy="{yu:.1f}" r="{bw * 0.45:.1f}" fill="{dark}" fill-opacity="0.35"/>'
                         f'<circle cx="{cxm:.1f}" cy="{yu:.1f}" r="1.5" fill="{dark}"/>')
                if ov is None or abs(yv(ov) - yu) > 14:
                    o.append(f'<text x="{cxm:.1f}" y="{yu + bw * 0.45 + 7:.1f}" font-size="6.4" fill="{dark}" text-anchor="middle">{B.n(us)}</text>')
                else:
                    o.append(f'<text x="{cxm:.1f}" y="{min(yu + bw * 0.45 + 7, y1 - 2):.1f}" font-size="6.4" fill="{dark}" text-anchor="middle">{B.n(us)}</text>')
                if lk:
                    ldot(cxm, (yu + bw * 0.45 + 7) if (ov is None or abs(yv(ov) - yu) > 14) else min(yu + bw * 0.45 + 7, y1 - 2), B.n(us), 6.4, False)
        for li, line in enumerate(wrapw(xl, 12)[:2]):
            o.append(f'<text x="{30 + gi * gw + gw / 2:.1f}" y="{y1 + 9 + li * 7.5:.1f}" font-size="6.6" fill="#4b5468" text-anchor="middle">{esc(line)}</text>')
    o.append("</svg>")
    return "".join(o), H


def svg_hlolli(items, series, W=300, legend_items=None, suffix="", rh=None, fixed_max=None):
    """items: [(label, [v per series])] horizontal bars ending in a dot, 2025 1.6 / 2.6 style."""
    rh = rh or (17 if len(series) == 1 else 22)
    lg, ly = legend(legend_items, 6, 8, W) if legend_items else ("", -6)
    top = ly + 14
    H = top + len(items) * rh + 20
    vmax = fixed_max or max([v for _, vs in items for v in vs if v is not None] + [1])
    step = nice_step(vmax, 4 if fixed_max else 5)
    tmax = step * math.ceil(vmax / step)
    labw = 92
    x0, x1 = labw, W - 18
    xv = lambda v: x0 + (x1 - x0) * v / tmax
    o = [f'<svg viewBox="0 0 {W} {H}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>', lg]
    k = 0
    while k * step <= tmax + 1e-9:
        v = k * step
        o.append(f'<line x1="{xv(v):.1f}" x2="{xv(v):.1f}" y1="{top - 4}" y2="{H - 16}" stroke="#e6ebf2" stroke-width="0.6"/>'
                 f'<text x="{xv(v):.1f}" y="{H - 8}" font-size="6.2" fill="#6b7385" text-anchor="middle">{B.n(v)}{suffix}</text>')
        k += 1
    for i, (lab_, vs) in enumerate(items):
        yc = top + i * rh + rh / 2
        ls = wrapw(lab_, 26)[:2]
        for li, line in enumerate(ls):
            o.append(f'<text x="{labw - 5}" y="{yc + 2.2 + (li - (len(ls) - 1) / 2) * 7:.1f}" font-size="6.4" fill="#4b5468" text-anchor="end">{esc(line)}</text>')
        for si, (v, (light, dark)) in enumerate(zip(vs, series)):
            if v is None:
                continue
            yy = yc + (si - (len(series) - 1) / 2) * (7 if rh >= 17 else 5.6)
            bh = 7 if len(series) == 1 else (5 if rh >= 17 else 4.2)
            v = round(v) if suffix else v
            o.append(f'<rect x="{x0}" y="{yy - bh / 2:.1f}" width="{max(xv(v) - x0, 0.5):.1f}" height="{bh}" rx="{bh / 2}" fill="{light}"/>'
                     f'<circle cx="{xv(v):.1f}" cy="{yy:.1f}" r="{bh * 0.62:.1f}" fill="{dark}" fill-opacity="0.35"/>'
                     f'<circle cx="{xv(v):.1f}" cy="{yy:.1f}" r="1.4" fill="{dark}"/>'
                     f'<text x="{xv(v) + 5:.1f}" y="{yy + 2.3:.1f}" font-size="6.4" font-weight="600" fill="{dark}">{B.n(v)}{suffix}</text>')
    o.append("</svg>")
    return "".join(o), H


def svg_donut(outer, inner, W=300, H=210, compact=False):
    """outer: [(label, value, colour)], inner: [(label, value, colour)]. 2025 Table 1.2 style.
    compact (regional profiles): ring just above the legend, outer labels kept clear of the legend."""
    cx, cy, R1, R0, r1, r0 = W / 2, (H - 22) / 2 + 2 if compact else H / 2 + 4, 62, 42, 40, 20
    o = [f'<svg viewBox="0 0 {W} {H}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>']
    def arcs(parts, ro, ri):
        tot = sum(v for _, v, _ in parts) or 1
        a, out = -math.pi / 2, []
        for lab_, v, col in parts:
            if v <= 0:
                continue
            b = a + 2 * math.pi * v / tot
            large = 1 if b - a > math.pi else 0
            p = lambda r, t: (cx + r * math.cos(t), cy + r * math.sin(t))
            (x1, y1), (x2, y2), (x3, y3), (x4, y4) = p(ro, a), p(ro, b - 1e-6), p(ri, b - 1e-6), p(ri, a)
            o.append(f'<path d="M{x1:.2f},{y1:.2f} A{ro},{ro} 0 {large} 1 {x2:.2f},{y2:.2f} L{x3:.2f},{y3:.2f} A{ri},{ri} 0 {large} 0 {x4:.2f},{y4:.2f} Z" fill="{col}" stroke="#fff" stroke-width="1"/>')
            out.append((lab_, v, col, (a + b) / 2))
            a = b
        return out
    segs = arcs(outer, R1, R0)
    isegs = arcs(inner, r1, r0)
    o.append(f'<text x="{cx}" y="{cy + 7}" font-size="19" font-weight="800" fill="#111" text-anchor="middle">{int(sum(v for _, v, _ in outer))}</text>')
    # outer labels, pushed apart on each side
    for side in (1, -1):
        ls = sorted([s for s in segs if (math.cos(s[3]) >= 0) == (side == 1)], key=lambda s: math.sin(s[3]))
        last, ys = -1e9, []
        for lab_, v, col, m in ls:
            y = max(cy + (R1 + 10) * math.sin(m), last + 22)
            ys.append(y); last = y
        if compact:   # pull labels back up so none reaches the legend
            ymax = H - 32
            for i in range(len(ys) - 1, -1, -1):
                ys[i] = min(ys[i], ymax - (len(ys) - 1 - i) * 22)
            for i in range(len(ys)):   # and none above the top edge
                ys[i] = max(ys[i], 10 + i * 22)
        for (lab_, v, col, m), y in zip(ls, ys):
            ex = cx + side * (R1 + 34)
            px, py = cx + R1 * math.cos(m), cy + R1 * math.sin(m)
            o.append(f'<polyline points="{px:.1f},{py:.1f} {cx + side * (R1 + 8):.1f},{y:.1f} {ex:.1f},{y:.1f}" fill="none" stroke="{col}" stroke-width="0.7"/>')
            anc = "start" if side == 1 else "end"
            tx_ = ex + side * 2
            o.append(f'<text x="{tx_:.1f}" y="{y + 1:.1f}" font-size="12" font-weight="800" fill="{col}" text-anchor="{anc}">{int(v)}</text>'
                     f'<text {"" if STORY_ON and not compact else f'data-k="o|{esc(lab_)}" data-side="{side}" '}x="{tx_:.1f}" y="{y + 9:.1f}" font-size="6.6" font-weight="600" fill="#222" text-anchor="{anc}">{esc(lab_)}</text>')
            if STORY_ON and not compact:   # 4 Dec 2026 (Filip: "dots, like 1.1"): the number carries the same dot as its table cell; the line leaves from it
                dx_ = tx_ + side * (len(str(int(v))) * 7.0 + 6.5)
                o.append(f'<circle data-k="o|{esc(lab_)}" data-side="{side}" cx="{dx_:.1f}" cy="{y - 3.2:.1f}" r="2.4" fill="{col}"/>')
    # inner legend, bottom
    x = 4; ly = 20 if (STORY_ON and not compact) else H   # 3 Dec 2026: legend at the top when lines run from the ring to the table
    o.append(f'<text x="{x}" y="{ly - 14}" font-size="6.2" fill="#555">Inner ring: examples using the Recommendations, by lead</text>')
    for lab_, v, col in inner:
        o.append(f'<rect x="{x}" y="{ly - 9}" width="6" height="6" rx="1.5" fill="{col}"/><text x="{x + 8}" y="{ly - 4}" font-size="6.6" fill="#222"><tspan font-weight="700" fill="{col}">{int(v)}</tspan> {esc(lab_)}</text>')
        x += 22 + len(lab_) * 3.3
    o.append("</svg>")
    return "".join(o), H


def chart_for(t):
    try:
        L, P = years(t)
        if t.id == "1.1":
            ca = find(t, (["overall", "country-led"], ["using"])); cu = find(t, ["overall", "country-led", "using"])
            ia = find(t, (["overall", "institution-led"], ["using"])); iu = find(t, ["institution-led", "using"], ["overall"])
            groups = [(str(y), [(Vn(t, ca, y), Vn(t, cu, y), C_LIGHT, C_DARK), (Vn(t, ia, y), Vn(t, iu, y), I_LIGHT, I_DARK)]) for y in t.years]
            return svg_pills(groups, [("Country-led examples using the Recommendations", C_DARK, "dot"), ("All country-led examples", C_DARK, "ring"),
                                      ("Institution-led examples using the Recommendations", I_DARK, "dot"), ("All institution-led examples", I_DARK, "ring")])
        if t.id == "1.2":
            ov = _rec(t, ["overall"], L)
            cols = {"irrs": ("IRRS", "#1d2c5b"), "iris": ("IRIS", "#0f4fae"), "iross": ("IROSS", "#5a7cf2"),
                    "mixed": ("Mixed", "#b9bec7"), "undetermined": ("Undetermined*", "#9a9ea6")}
            outer = [(cols[k][0], v, cols[k][1]) for k, v in ov.items() if k in cols]
            inner = [("Country-led", sum(_rec(t, ["country"], L).values()), "#ee6b6b"),
                     ("Institution-led", sum(_rec(t, ["institution"], L).values()), "#62c9cf")]
            cso = sum(_rec(t, ["cso"], L).values())
            if cso:
                inner.append(("CSO-led or other", cso, "#f2b36b"))
            return svg_donut(outer, inner)
        if t.id == "1.4.a":
            cu, cn = _src(t, ["country"], True, L), _src(t, ["country"], False, L)
            groups = [(B.disp(k).rstrip("*"), [(cu[k] + cn.get(k, 0), cu[k], C_LIGHT, C_DARK)]) for k in cu]
            return svg_pills(groups, [("Country-led examples using the Recommendations", C_DARK, "dot"), ("All country-led examples", C_DARK, "ring")], H=170)
        if t.id == "1.6":
            us = _regions(t, ["using"], L)
            items = [(B.disp(a), [b]) for a, b in sorted(us, key=lambda x: x[1])]
            return svg_hlolli(items, [(C_LIGHT, C_DARK)], legend_items=[(f"Country-led examples using the Recommendations, {L}", C_DARK, "dot")])
        if t.id == "2.6":
            ov = [(B.disp(lab(r)), V(t, r, L)) for r in rows(t, ["overall"]) if not re.search(CH_SKIP, lab(r).lower())]
            if not ov:   # 2 Dec 2026: leads as columns
                ov = [(B.disp(lab(r)), _wv(t, r, str(L), "All examples")) for r in rows(t)
                      if not re.search(CH_SKIP, lab(r).lower()) and not re.search(r"^(challenges faced|no challenges)", lab(r).lower())]
            items = [(a, [b]) for a, b in sorted(ov, key=lambda x: x[1])]
            return svg_hlolli(items, [(C_LIGHT, C_DARK)], legend_items=[(f"Challenges reported, all examples, {L}", C_DARK, "dot")])
        if t.id == "6.1":
            return x_6_1()
        if t.id == "6.2":
            return x_6_2()
        if t.id == "6.1-figure7":
            col = t.cols[0]
            c, i = dict(_future(t, ["country"], col)), dict(_future(t, ["institution"], col))
            keys = list(dict.fromkeys([k for k in list(c) + list(i)]))
            items = sorted([(cap(k), [c.get(k, 0), i.get(k, 0)]) for k in keys], key=lambda x: sum(x[1]))
            return svg_hlolli(items, [(C_LIGHT, C_DARK), (I_LIGHT, I_DARK)],
                              legend_items=[("Country-led examples", C_DARK, "dot"), ("Institution-led examples", I_DARK, "dot")])
    except Exception as e:
        qa(t.id, f"chart left out ({type(e).__name__}: {e})")
    return "", 0


# ============================================================================
# 6. Layout estimates (mm) and pagination
# ============================================================================
PT = 0.3528
PAGE_W, PAGE_H = 210, 297
MX, MT, MB = 16, 16, 20
CW = PAGE_W - 2 * MX
CH = PAGE_H - MT - MB


def nlines(text, width_mm, pt, f=0.53):
    cpl = max(8, int(width_mm / (pt * PT * f)))
    n = 0
    for p in str(text).split("\n"):
        n += max(1, len(wrapw(p, cpl)))
    return n


def text_h(paras, width, key, kpt=9.6, bpt=9.0):
    lh_k, lh_b = kpt * PT * 1.42, bpt * PT * 1.45
    h = nlines(key, width, kpt, 0.585) * lh_k + 3.2 if key else 0
    for p in paras:
        h += nlines(p, width, bpt, 0.54) * lh_b + 2.6
    return h


def plain(s):
    return re.sub(r"\[\[|\]\]", "", s)


def split_text(key, paras, wl, wr, chart_h):
    """Split body sentences between the left column and the right column (above the chart)."""
    sents = []
    for pi, p in enumerate(paras):
        for s in re.split(r"(?<=[.!?])\s+(?=[A-Z“\"])", p):
            sents.append((pi, s))
    best = None
    for k in range(len(sents) + 1):
        left = _regroup(sents[:k]); right = _regroup(sents[k:])
        hl = text_h([plain(x) for x in left], wl, plain(key))
        hr = text_h([plain(x) for x in right], wr, None) + chart_h
        m = max(hl, hr)
        if best is None or m < best[0] - 0.01:
            best = (m, left, right)
    return best


def _regroup(ss):
    out, cur, last = [], [], None
    for pi, s in ss:
        if last is not None and pi != last:
            out.append(" ".join(cur)); cur = []
        cur.append(s); last = pi
    if cur:
        out.append(" ".join(cur))
    return out


VALW = {"2.9": [10.5] * 7 + [17.0] * 3}   # 1 Dec 2026: value-column widths (mm) set by hand; the label column takes the rest


def col_widths(t, pt):
    if t.id in VALW and len(VALW[t.id]) == len(t.cols) and t.nlab == 1:
        return [CW - sum(VALW[t.id])], list(VALW[t.id])
    if t.id in LISTING_W:
        g, l, vw = LISTING_W[t.id]
        return [g, l], vw + [CW - g - l - sum(vw)]
    cw = pt * PT * 0.56
    data = [r for r in t.rows if r.kind == "data"]
    valw = []
    for i, c in enumerate(t.cols):
        vals = [r.vals[i] for r in data]
        is_txt = any(v and not B.NUM.match(v) and v != "-" for v in vals)
        if is_txt:
            valw.append(27.0)
            continue
        longest = max([len(w) for w in B.disp(c).split()] + [2])
        w = max(11.5, min(25, max(longest * cw * 1.12 + 3.2, len(B.disp(c)) * cw / 2.6 + 3.2)))
        if len(t.cols) <= 2:
            w = max(w, 22)
        valw.append(w)
    rest = CW - sum(valw)
    minrest = 70 if t.nlab > 1 else 34
    if rest < minrest:
        scale = (CW - minrest) / sum(valw)
        valw = [w * scale for w in valw]
        rest = minrest
    ng = 0 if t.nlab == 1 else t.nlab - 1
    labw = []
    if ng:
        gl = []
        for j in range(ng):
            texts = [B.disp(r.group if j == 0 else r.labs[0]) for r in data if r.group]
            gl.append(max([len(x) for x in texts] + [6]))
        for m in gl:
            labw.append(min(max(m * cw * 0.6 + 4, 24), 38, rest * 0.33))
    labw.append(rest - sum(labw))
    return labw, valw


def row_items(t, rs):
    """Rows to render, each with label text and the nlines to estimate."""
    return [r for r in rs]


def row_h(t, r, pt, widths, pad):
    labw, valw = widths
    lh = pt * PT * 1.22
    if r.kind == "sub":
        return lh + 2 * pad + 0.4
    full = t.nlab >= 2 and (r.group is None or B.disp(r.group).lower() == "total")
    w = sum(labw) if full else labw[-1]
    ln = nlines(B.disp(lab(r), t.id == "1.7.c"), w - 2.4, pt, 0.53)
    for v, vw in zip(r.vals, valw):
        if v and not B.NUM.match(v):
            ln = max(ln, nlines(v, vw - 2.4, pt, 0.53))
    return ln * lh + 2 * pad + 0.25


def head_h(t, pt, widths):
    labw, valw = widths
    lh = pt * PT * 1.2
    heads = disp_lab_heads(t)
    ln = max([nlines(B.disp(c), w - 2.4, pt, 0.6) for c, w in zip(t.cols, valw)] +
             [nlines(h, w - 2.4, pt, 0.6) for h, w in zip(heads, labw)])
    h = ln * lh + 3.2
    if t.top:
        h += lh + 3.2
    return h


def disp_lab_heads(t):
    hs = [B.disp(h) if h.strip() else "" for h in t.lab_heads]
    if t.nlab == 1:
        return [hs[0] or "Category"]
    return hs[:t.nlab]


def foot_h(lines):
    return sum(nlines(x, CW, 6.6, 0.52) for x in lines) * 6.6 * PT * 1.35 + 3


def plan(t):
    """Return (pages, pt, pad, widths); pages = [(kind, [rows])] with kind 'first', 'cont' or 'post'."""
    res, pt, pad, widths = _plan_tbl(t)
    post = getattr(t, "_post", ("", 0))[1]
    if post:   # a block after the footnote: on the last table page if it fits, else on a page of its own
        rs = res[-1][1]
        h = (head_h(t, pt, widths) if rs else 0) + sum(row_h(t, r, pt, widths, pad) for r in rs) + foot_h(t._foot)
        cap = (CH - t._top_h - 6) if len(res) == 1 else (CH - 9)
        if (h + post) * 1.03 > cap:
            res = res + [("post", [])]
    return res, pt, pad, widths


def _plan_tbl(t):
    best = None
    for pt in (7.6, 7.2, 6.9):
        for pad in (1.55, 1.2, 0.9, 0.7):
            widths = col_widths(t, pt)
            res = _plan(t, pt, pad, widths)
            score = (len(res), -pad, -pt)
            if best is None or score < best[0]:
                best = (score, res, pt, pad, widths)
        # prefer the largest type that reaches the minimum page count
    minp = best[0][0]
    for pt in (7.6, 7.2, 6.9):
        for pad in (1.55, 1.2, 0.9, 0.7):
            widths = col_widths(t, pt)
            res = _plan(t, pt, pad, widths)
            if len(res) == minp:
                return res, pt, pad, widths
    return best[1], best[2], best[3], best[4]


def _plan(t, pt, pad, widths):
    SAFE = 1.03
    hh = head_h(t, pt, widths)
    hs = [row_h(t, r, pt, widths, pad) for r in t.rows]
    tot = sum(hs) + hh
    fh = foot_h(t._foot)
    first_cap = CH - t._top_h - 6
    full_cap = CH - 9
    if (tot + fh) * SAFE <= first_cap:
        return [("first", list(t.rows))]
    pages = []
    if (tot + fh) * SAFE <= full_cap or first_cap - hh < 45:
        pages.append(("first", []))
        cap = full_cap
    else:
        cap = first_cap
    cur, used = [], hh
    for r, h in zip(t.rows, hs):
        if (used + h) * SAFE > cap and cur:
            carry = []
            while cur and cur[-1].kind == "sub":
                carry.insert(0, cur.pop())
            pages.append(("first" if not pages else "cont", cur))
            cur = carry
            used = hh + sum(row_h(t, c, pt, widths, pad) for c in carry)
            cap = full_cap
        cur.append(r); used += h
    if (used + fh) * SAFE > cap and len(cur) > 3:
        pages.append(("first" if not pages else "cont", cur[:-3])); cur = cur[-3:]
    pages.append(("first" if not pages else "cont", cur))
    return pages


# ============================================================================
# 7. HTML rendering
# ============================================================================
def rich(s):
    s = esc(s)
    s = re.sub(r"\[\[(.*?)\]\]", lambda m: (f'<a class="xref" href="https://egrisstats.org/implementation/gain-survey/">{m.group(1)}</a>'
                                           if "dashboard" in m.group(1) else f'<span class="xref">{m.group(1)}</span>'), s)
    s = re.sub(r"\[(to confirm[^\]]*|names[^\]]*|n|[^\]]*to confirm[^\]]*)\]", r'<span class="ph">[\1]</span>', s)
    return s


def cell_cls(t, c, L):
    cl = "num"
    cs = c.rstrip("*")
    if c.lower() in ("total", "all years") or c.lower().startswith("cumulative"):
        cl += " tot"
    elif cs.lower() == f"main source, {L}":
        cl += " cur2"   # 1 Dec 2026 (Filip): main source column in a lighter colour than the year columns
    elif cs == str(L) or (not t.years and len(t.cols) == 1):
        cl += " cur"
    return cl


# ---- narrow charts for pages without an Annual Report figure (2 Dec 2026, Filip) ----------------------------------
# Keyed by the table's internal id (RENUM_IN maps shown numbers to these). Each returns (svg, height mm) within max_mm.
sys.path.insert(0, HERE)
import mini_charts as MC


def _r(t, label_rx, grp=None):
    return next((r for r in rows(t, grp) if re.search(label_rx, lab(r), re.I)), None)


def _short(s):
    m = re.search(r"\(([^)]+)\)\s*$", s)
    return m.group(1) if m else s


def _ok(rr, f):
    return [(lab(r), f(r)) for r in rr if not is_total(r)]


def mini_1_3(t, mx):
    L = str(G["L"]); it = sorted(_ok(rows(t, ["overall"]), lambda r: V(t, r, L)), key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.title(f"Combinations of the Recommendations, {L}"); f.bars(i, MC.NAVY); f.note("All examples using more than one set"); return f.svg()
    return MC.fit(b, it, mx)


def mini_1_5(t, mx):
    cum = _r(t, r"^countries, cumulative"); L = str(G["L"])
    it = [(y, V(t, cum, y)) for y in t.cols if re.fullmatch(r"20\d\d", y)]
    def b(i):
        f = MC.Fig(); f.big(int(V(t, cum, L)), f"countries have reported a country-led example using the Recommendations since 2021")
        f.title("Countries, cumulative"); f.bars(i, MC.C_D); return f.svg()
    return MC.fit(b, it, mx, keep=len(it))


def mini_2_1(t, mx):
    L = str(G["L"])
    u = [(lab(r), V(t, r, L)) for r in rows(t, ["using the recommendations"]) if not is_total(r) and lab(r) != "Undetermined" and "not using" not in (r.group or "").lower()]
    n = [V(t, r, L) for r in rows(t, ["not using"]) if not is_total(r)]
    def b(i):
        f = MC.Fig(); f.title(f"Institution-led examples using the Recommendations, {L}, by level"); f.bars(i, MC.I_D); return f.svg()
    return MC.fit(b, u, mx)


def mini_2_2(t, mx):
    L = str(G["L"]); out = []
    for g, nm in ((["country"], "Country-led"), (["institution"], "Institution-led")):
        rr = [r for r in rows(t, g) if r.labs and r.labs[0].lower().startswith("using")]
        nat = sum(V(t, r, L) for r in rr if "national" in lab(r).lower()); only = sum(V(t, r, L) for r in rr if "only" in lab(r).lower())
        out.append((nm, [nat, only]))
    def b(_):
        f = MC.Fig(); f.title(f"Examples using the Recommendations, {L}: population covered")
        f.split(out, ["National population included", "Refugees, IDPs or stateless only"], [MC.NAVY, MC.I_D]); return f.svg()
    return MC.fit(b, [0, 0, 0], mx)


def mini_2_3(t, mx):
    A = "All examples"; it = []
    for r in rows(t):
        if is_total(r):
            continue
        y, tot = _wv(t, r, "Yes", A), _wv(t, r, "Total", A)
        if tot >= 5:
            it.append((tx(lab(r)).replace("Tools and other**", "Tools and other"), round(100 * y / tot)))
    def b(i):
        f = MC.Fig(); f.title(f"Known policy use, share of examples, {G['L']}"); f.bars(i, MC.C_D, suffix="%", vmax=100)
        f.note("Groups with at least five examples"); return f.svg()
    return MC.fit(b, it, mx)


def mini_2_4(t, mx):
    tot = next(r for r in rows(t) if is_total(r))   # first Total: examples reported in the survey year
    it = sorted([(c, V(t, tot, c)) for c in t.cols[:6]], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.title(f"Uses of the results, country-led examples reported in {G['L']}"); f.bars(i, MC.C_D); return f.svg()
    return MC.fit(b, it, mx)


def mini_2_11(t, mx):   # shown as Table 2.5
    it = sorted([(lab(r), V(t, r, "All")) for r in rows(t) if not is_total(r) and not lab(r).lower().startswith("not a use")], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.title("Other official purposes, by theme"); f.bars(i, MC.NAVY); f.note("New examples and updates"); return f.svg()
    return MC.fit(b, it, mx)


def mini_2_5(t, mx):    # shown as Table 2.6
    it = []
    for r in rows(t):
        if re.match(r"(other|don't know)$", lab(r).lower()):
            continue
        v = r.vals; it.append((lab(r), B.num(v[3]) or 0, B.num(v[7]) or 0))
    it.sort(key=lambda x: -(x[1] + x[2]))
    def b(i):
        f = MC.Fig(); f.title(f"Components used most, {G['L']}"); f.pairs(i); return f.svg()
    return MC.fit(b, it, mx)


def mini_2_7(t, mx):    # shown as Table 2.8
    L, A = str(G["L"]), "All examples"
    it = sorted([(lab(r), _wv(t, r, L, A)) for r in rows(t) if lab(r).lower().startswith("lack") or lab(r).lower().startswith("organiz")], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.title(f"Challenges in applying the Recommendations, {L}"); f.bars(i, MC.NAVY, lab_n=36); return f.svg()
    return MC.fit(b, it, mx)


def mini_2_8(t, mx):    # shown as Table 2.9
    L = str(G["L"]); a, w = _r(t, r"^all country-led"), _r(t, r"with partnerships$")
    it = sorted([(lab(r)[5:].capitalize(), V(t, r, L)) for r in rows(t) if lab(r).lower().startswith("with ")], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.big(f"{int(V(t, w, L))} of {int(V(t, a, L))}", f"country-led examples reported partnerships in {L}")
        f.title("Partnerships with"); f.bars(i, MC.C_D); return f.svg()
    return MC.fit(b, it, mx)


def mini_2_9(t, mx):    # shown as Table 2.10
    L = str(G["L"])
    it = sorted([(_short(lab(r)), V(t, r, L)) for r in rows(t) if not re.match(r"(other partners|examples naming)", lab(r).lower())], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.title(f"Partners named most often, {L}"); f.bars(i, MC.C_D); return f.svg()
    return MC.fit(b, it, mx)


def mini_2_10(t, mx):   # shown as Table 2.11
    it = [(c.replace(" to finish", ""), sum(V(t, r, c) for r in rows(t))) for c in t.cols if c not in ("Total", "Undetermined")]
    def b(i):
        f = MC.Fig(); f.title("Expected time to finish, all examples 2021-2026"); f.bars(i, MC.NAVY); return f.svg()
    return MC.fit(b, it, mx, keep=len(it))


def mini_2_12(t, mx):
    tot = next(r for r in rows(t, ["overall"]) if is_total(r))
    it = [(c, B.num(tot.vals[i]) or 0) for i, c in enumerate(t.cols) if c in ("Design or planning", "Implementation", "Completed", "Ongoing or recurring")]
    def b(i):
        f = MC.Fig(); f.title(f"Status reported in the {G['L']} updates"); f.bars(i, MC.I_D); return f.svg()
    return MC.fit(b, it, mx, keep=len(it))


def mini_2_13(t, mx):
    c = next(r for r in rows(t, ["country"]) if is_total(r)); i_ = next(r for r in rows(t, ["institution"]) if is_total(r))
    it = sorted([(k, V(t, c, k), V(t, i_, k)) for k in t.cols if k not in ("Examples", "Don't know")], key=lambda x: -(x[1] + x[2]))
    def b(i):
        f = MC.Fig(); f.title(f"Sources of financing, {G['L']}"); f.pairs(i); return f.svg()
    return MC.fit(b, it, mx)


def mini_3_2(t, mx):
    L = str(G["L"]); s, q = _r(t, r"^survey and census sources$", ["overall"]), _r(t, r"using identification", ["overall"])
    it = sorted([(lab(r), V(t, r, L)) for r in rows(t, ["overall"]) if r not in (s, q) and lab(r) != "Other"], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.big(f"{int(V(t, q, L))} of {int(V(t, s, L))}", f"survey and census sources used identification questions in {L}")
        f.title("Questions used"); f.bars(i, MC.NAVY); return f.svg()
    return MC.fit(b, it, mx)


def mini_4_1(t, mx):
    L = str(G["L"]); y = _r(t, r"^publications seen"); n = _r(t, r"^no publications"); d = _r(t, r"^no response")
    it = sorted([(lab(r), V(t, r, L)) for r in rows(t) if r not in (y, n, d) and lab(r) not in ("Other", "Don't know")], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.big(f"{int(V(t, y, L))}", f"respondents saw or received EGRISS publications in {L}")
        f.title("Seen or received most"); f.bars(i, MC.I_D); return f.svg()
    return MC.fit(b, it, mx)


def mini_4_2(t, mx):
    L = str(G["L"]); y = _r(t, r"had an impact"); n = _r(t, r"did not have"); d = _r(t, r"^no response")
    seen = V(t, y, L) + V(t, n, L) + V(t, d, L)
    it = sorted([(lab(r), V(t, r, L)) for r in rows(t) if r not in (y, n, d) and "don't know" not in lab(r).lower()], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.big(f"{int(V(t, y, L))} of {int(seen)}", f"respondents who saw EGRISS publications reported an impact in {L}")
        f.title("Type of impact"); f.bars(i, MC.NAVY, lab_n=36); return f.svg()
    return MC.fit(b, it, mx)


def mini_5_1(t, mx):
    tot = next(r for r in rows(t) if is_total(r))
    st = [V(t, tot, c) for c in ("Planning stage", "Implementation (in progress)", "Completed (fulfilled)")]
    reg = []
    cur = None
    for r in t.rows:
        if r.kind == "sub":
            cur = lab(r)
        elif r.kind == "data" and cur == "Region" and "not reported" not in lab(r).lower():
            reg.append((lab(r), V(t, r, "Reported")))
    reg.sort(key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.big(f"{int(V(t, tot, 'Reported'))} of {int(V(t, tot, 'Total'))}", f"GRF pledges on statistical inclusion reported progress in {G['L']}")
        f.split([("Reported pledges", st)], ["Planning", "In progress", "Fulfilled"], [MC.LG, MC.C_D, MC.NAVY])
        if len(i) >= 3:
            f.title("Pledges reporting progress, by region"); f.bars(i, MC.C_D)
        return f.svg()
    return MC.fit(b, reg, mx, keep=0)


def mini_5_2(t, mx):
    yrs = [c for c in t.cols if c != "Total"]
    out = []
    for y in yrs:
        vs = [V(t, r, y) for r in rows(t, ["overall"])]
        out.append((y.rstrip("*"), vs))
    def b(_):
        f = MC.Fig(); f.title("GAIN examples of organizations with a GRF pledge on statistical inclusion")
        f.split(out, ["Linked to the pledge", "Not linked", "Don't know or no response"], [MC.NAVY, MC.I_D, MC.LG]); return f.svg()
    return MC.fit(b, [0, 0, 0], mx)


def mini_6_1(t, mx):
    it = sorted([(lab(r), V(t, r, "Country-led"), V(t, r, "Institution-led")) for r in rows(t) if not is_total(r)], key=lambda x: -(x[1] + x[2]))
    def b(i):
        f = MC.Fig(); f.title("Future examples by main data source or tool"); f.pairs(i); return f.svg()
    return MC.fit(b, it, mx)


def mini_6_2(t, mx):
    it = sorted([(lab(r), V(t, r, "Total")) for r in rows(t, ["population"]) if lab(r) != "Other"], key=lambda x: -x[1])
    def b(i):
        f = MC.Fig(); f.title("Future examples by population group"); f.bars(i, MC.NAVY); return f.svg()
    return MC.fit(b, it, mx)


MINI = {"1.3": mini_1_3, "1.5": mini_1_5, "2.1": mini_2_1, "2.2": mini_2_2, "2.3": mini_2_3, "2.4": mini_2_4, "2.11": mini_2_11,
        "2.5": mini_2_5, "2.7": mini_2_7, "2.8": mini_2_8, "2.9": mini_2_9, "2.10": mini_2_10, "2.12": mini_2_12, "2.13": mini_2_13,
        "3.2": mini_3_2, "4.1": mini_4_1, "4.2": mini_4_2, "5.1": mini_5_1, "5.2": mini_5_2, "6.1": mini_6_1, "6.2": mini_6_2}

# ---- story-style figures (2 Dec 2026, Filip): GAIN tracker and GAIN story language --------------------------------
import story_figs as SF


def _fig_2_2(t, mx):   # col: counted together with the national population, or apart (one figure per example)
    L = str(G["L"]); W = 46; o = []; y = 3
    o.append(SF.kicker(0, y, f"Examples, {L}"))
    lg, y = SF.legend(0, y + 4.5, [("Counted with the national population", "dot", SF.NAVY), ("Refugees, IDPs or stateless only", "dot", SF.IT)], W, 2.0)
    o.append(lg)
    for g, nm in ((["country"], "Country-led"), (["institution"], "Institution-led")):
        rr = [r for r in rows(t, g) if r.labs and r.labs[0].lower().startswith("using")]
        nat = int(sum(V(t, r, L) for r in rr if "national" in lab(r).lower())); only = int(sum(V(t, r, L) for r in rr if "only" in lab(r).lower()))
        y += 2
        o.append(SF.T(0, y + 5.2, str(nat), 6, 700, SF.NAVY) + SF.T(11, y + 2.6, nm, 2.3, 700, SF.NAVY) + SF.T(11, y + 5.4, f"of {nat + only} include the national population", 2.0, 400, SF.INK))
        y += 8; s_, per = 2.6, 14
        for k in range(nat + only):
            o.append(SF.person((k % per) * 3.25, y + (k // per) * 3.6, s_, SF.NAVY if k < nat else SF.IT))
        y += ((nat + only + per - 1) // per) * 3.6 + 2
    return "".join(o), y, W


def _fig_2_3(t, mx):   # strip: known policy use, by lead and by Recommendations; dot rows by main source
    A = "All examples"; W = 178; o = []; y = 4
    o.append(SF.kicker(0, y, f"Known use in a policy, strategy or programme, {G['L']}"))
    recs = [r for r in rows(t) if lab(r) in ("IRRS", "IRIS", "IROSS", "Mixed")]
    y += 3
    for k, (top_, nm, col) in enumerate((("Country-led", "Country-led examples", SF.CR), ("Institution-led", "Institution-led examples", SF.IT))):
        yes = [int(_wv(t, r, "Yes", top_)) for r in recs]; tot = sum(int(_wv(t, r, c, top_)) for r in recs for c in ("Yes", "No", "Don't know or no response"))
        x0 = k * 91; yy = y + 2
        o.append(SF.T(x0, yy + 2, nm.upper(), 2.1, 700, col, ls=.18))
        o.append(SF.T(x0, yy + 12, str(sum(yes)), 9, 700, col) + SF.T(x0 + 17, yy + 9.4, f"of {tot} examples using the Recommendations", 2.4, 400, SF.INK)
                 + SF.T(x0 + 17, yy + 12.4, f"knew of a policy use ({round(100 * sum(yes) / tot) if tot else 0}%)", 2.4, 400, SF.INK))
        bx = x0
        for nmr, v in zip(("IRRS", "IRIS", "IROSS", "Mixed"), yes):
            o.append(f'<rect x="{bx:.1f}" y="{yy + 14.5:.1f}" width="15" height="8.6" rx="1.2" fill="#fff" stroke="{col}" stroke-width=".35"/>'
                     + SF.T(bx + 7.5, yy + 19.8, str(v), 3.6, 700, col, "middle") + SF.T(bx + 7.5, yy + 22.4, nmr, 1.8, 700, SF.MUT, "middle"))
            bx += 17
    y += 28.5
    o.append(SF.kicker(0, y, "By main data source or tool: one dot per example"))
    lg, y = SF.legend(0, y + 4.5, [("Country-led, known policy use", "dot", SF.CR), ("Institution-led, known policy use", "dot", SF.IT), ("No, or does not know", "ring", SF.GR)], W)
    o.append(lg)
    for r in rows(t):
        if lab(r) in ("IRRS", "IRIS", "IROSS", "Mixed", "Undetermined") or is_total(r):
            continue
        cy_, iy_ = int(_wv(t, r, "Yes", "Country-led")), int(_wv(t, r, "Yes", "Institution-led")); tot = int(_wv(t, r, "Total", A))
        specs = [(SF.CR, None)] * cy_ + [(SF.IT, None)] * iy_ + [(None, SF.GR)] * (tot - cy_ - iy_)
        o.append(SF.T(0, y + 1.6, lab(r).replace("**", "").replace("*", ""), 2.4, 400, SF.INK))
        d, h = SF.dotrow(34, y, specs, 64, 2.0, .78)
        o.append(d + SF.T(W, y + 1.6, f"{cy_ + iy_} of {tot}", 2.4, 700, SF.NAVY, "end"))
        y += max(h, 2.4) + 0.9
    return "".join(o), y + 1, W


def _fig_2_7(t, mx):   # strip (shown as 2.8): one chart showing how each challenge moved, last year to this year
    L, A = str(G["L"]), "All examples"; P = str(int(L) - 1); W = 178; o = []; y = 4
    it = sorted([(lab(r), int(_wv(t, r, L, A)), int(_wv(t, r, P, A))) for r in rows(t) if lab(r).lower().startswith(("lack", "organiz"))], key=lambda x: (-x[1], x[2]))
    # 2 Dec 2026 (Filip: "no text, as little as possible, the text is next to it"): short labels, dots and the change only
    def short(s):
        s = re.sub(r"\s*\(.*?\)", "", s).replace(" and capacity building opportunities", "").replace(" opportunities", "")
        s = re.sub(r"^Lack of (further )?", "", s); return s[:1].upper() + s[1:]
    x0, x1 = 40, 166; mxa = max(max(v, p) for _, v, p in it) or 1
    X = lambda v: x0 + (x1 - x0) * v / mxa
    y += 3.6
    o.append(SF.dot(x0, y - .7, .95, fill=SF.GR) + SF.T(x0 + 2, y, P, 2.1) + SF.dot(x0 + 12, y - .7, .95, fill=SF.CR) + SF.T(x0 + 14, y, L, 2.1))
    y += 2.2
    for g in range(0, mxa + 1, 5 if mxa > 10 else 2):
        o.append(f'<line x1="{X(g):.1f}" y1="{y}" x2="{X(g):.1f}" y2="{y + len(it) * 5.6 + .6:.1f}" stroke="#e3e8f0" stroke-width=".25"/>'
                 + SF.T(X(g), y + len(it) * 5.6 + 3.4, str(g), 1.9, 400, SF.MUT, "middle"))
    y += 1.4
    for k, (nm, v, p) in enumerate(it):
        cy = y + 2.2
        o.append(SF.T(x0 - 3, cy + .9, short(nm), 2.35, 700 if k < 2 else 400, SF.INK, "end"))
        up = v > p; c_line = SF.CR if up else SF.GR
        o.append(f'<line x1="{X(p):.1f}" y1="{cy}" x2="{X(v):.1f}" y2="{cy}" stroke="{c_line}" stroke-width="1.1" stroke-linecap="round" opacity=".55"/>')
        if v != p:
            ax = X(v) - (1.3 if up else -1.3)
            o.append(f'<path d="M{ax:.2f},{cy - .9:.2f} L{X(v):.2f},{cy:.2f} L{ax:.2f},{cy + .9:.2f}" fill="none" stroke="{c_line}" stroke-width=".4"/>')
        o.append(SF.dot(X(p), cy, 1.05, fill=SF.GR) + SF.dot(X(v), cy, 1.25, fill=SF.CR if k < 2 or up else SF.NAVY))
        dv = v - p
        ck = next((w for w in ("clarity", "guidance", "technical", "organizational", "training", "peer") if w in nm.lower()), "x")
        o.append(_lk(SF.T(W, cy + .9, (f"+{dv}" if dv > 0 else str(dv) if dv < 0 else "0"), 2.6, 700, SF.CR if dv > 0 else SF.MUT, "end"), "c|" + ck, 1))
        y += 5.6
    return "".join(o), y + 5, W

def _fig_4_2(t, mx):   # strip: from seeing EGRISS publications to an impact
    L = str(G["L"]); W = 178; o = []; y = 4
    yv, nv, dv = (int(V(t, _r(t, rx), L)) for rx in (r"had an impact", r"did not have", r"^no response"))
    seen = yv + nv + dv
    o.append(SF.kicker(0, y, f"From seeing EGRISS publications to an impact, {L}"))
    y += 4
    for k, (v, lab_, col) in enumerate(((seen, "respondents saw or received EGRISS publications", "#9db3d9"), (yv, "reported an impact on their work", SF.NAVY))):
        w = 62 * v / seen
        o.append(f'<rect x="0" y="{y}" width="{w:.1f}" height="8" rx="1" fill="{col}"/>' + SF.T(2, y + 5.6, str(v), 4.2, 700, "#fff")
                 + SF.T(0, y + 11.2, lab_ + (f" ({round(100 * v / seen)}%)" if k else ""), 2.3, 400, SF.INK))
        y += 14.5
    yy = 8; it = sorted([(lab(r), int(V(t, r, L))) for r in rows(t) if r not in [_r(t, rx) for rx in (r"had an impact", r"did not have", r"^no response")] and "don't know" not in lab(r).lower()], key=lambda x: -x[1])
    o.append(SF.kicker(84, 4, "Type of impact"))
    for nm, v in it:
        nm = nm.replace("Increased general knowledge of statistics on refugees, IDPs and stateless persons", "Increased general knowledge of the statistics")
        o.append(SF.T(84, yy + 2, nm, 2.15, 400, SF.INK)); yy += 2.8
        o.append(f'<rect x="84" y="{yy}" width="{76 * v / it[0][1]:.1f}" height="2.2" rx="1.1" fill="{SF.IT}"/>' + SF.T(84 + 76 * v / it[0][1] + 1.5, yy + 2, str(v), 2.3, 700, SF.NAVY))
        yy += 4
    return "".join(o), max(y, yy) + 2, W


def _fig_5_2(t, mx):   # strip: one dot per example, linked to the organization's GRF pledge or not
    W = 178; o = []; y = 4
    o.append(SF.kicker(0, y, "GAIN examples of organizations with a GRF pledge on statistical inclusion: one dot per example"))
    lg, y = SF.legend(0, y + 5, [("Country-led, linked to the pledge", "dot", SF.CR), ("Institution-led, linked", "dot", SF.IT), ("Not linked", "ring", SF.NAVY), ("Don't know or no response", "ring", SF.GR)], W)
    yrs_ = [c for c in t.cols if c != "Total"]
    o.append(lg); x = W - 60 * len(yrs_) + 6 if STORY_ON else 0   # 4 Dec 2026: on the right, near the year columns it links to
    for yr in yrs_:
        def v(g, rx):
            r = next((r for r in rows(t, g) if re.search(rx, lab(r), re.I)), None)
            return int(V(t, r, yr)) if r else 0
        specs = ([(SF.CR, None)] * v(["country"], "^linked") + [(SF.IT, None)] * v(["institution"], "^linked")
                 + [(None, SF.NAVY)] * v(["overall"], "^not linked") + [(None, SF.GR)] * v(["overall"], "don't know"))
        d, h = SF.dotrow(x, y + 2, specs, 20, 2.6, 1.05)
        o.append(SF.T(x, y, yr.replace("*", " (published)"), 2.6, 700, SF.NAVY) + d
                 + _lk(SF.T(x, y + 4 + h, f"{v(['overall'], '^linked')} of {len(specs)} linked", 2.4, 400, SF.INK), "l|" + yr.replace("*", "")))
        x += 60
        last = y + 6 + h
    return "".join(o), last + 1, W


def _region_rows(regions, W, per, d, r):
    o, y = [], 0
    for nm, specs, right in regions:
        o.append(SF.T(0, y + 2.4, nm, 2.4, 700, SF.NAVY) + SF.T(W, y + 2.4, right, 2.1, 400, SF.MUT, "end"))
        dd, h = SF.dotrow(0, y + 3.4, specs, per, d, r)
        o.append(dd); y += 3.4 + h + 2.2
    return o, y


def _globe_light(cx, cy, R, lon0, lat0, fills, uid, zoom=1.0):
    """Pale globe (print), countries coloured by status, zoomed in on the region; a counterpart to the dark globes
    of the Table 1.6 figure."""
    world = load_world(); la0 = math.radians(lat0); Z = R * zoom
    def P(lon, lat):
        la, dl = math.radians(lat), math.radians(lon - lon0)
        cosc = math.sin(la0) * math.sin(la) + math.cos(la0) * math.cos(la) * math.cos(dl)
        return cx + Z * math.cos(la) * math.sin(dl), cy - Z * (math.cos(la0) * math.sin(la) - math.sin(la0) * math.cos(la) * math.cos(dl)), cosc > 0
    o = [f'<defs><clipPath id="lg{uid}"><circle cx="{cx}" cy="{cy}" r="{R}"/></clipPath><radialGradient id="lo{uid}" cx=".4" cy=".35" r=".75">'
         f'<stop offset="0" stop-color="#ffffff"/><stop offset="1" stop-color="#e3ebf6"/></radialGradient></defs>',
         f'<circle cx="{cx}" cy="{cy}" r="{R}" fill="url(#lo{uid})"/><g clip-path="url(#lg{uid})">']
    for nm, polys in world.items():
        if nm == "Antarctica":
            continue
        d = []
        for poly in polys:
            for rg in poly:
                vis = [(x, y) for x, y, v in (P(lon, lat) for lon, lat in rg) if v]
                if len(vis) > 2:
                    d.append("M" + "L".join(f"{x:.2f},{y:.2f}" for x, y in vis) + "Z")
        if d:
            o.append(f'<path d="{"".join(d)}" fill="{fills.get(nm, "#d5dce7")}" stroke="#ffffff" stroke-width=".07"/>')
    for k in range(1, 3):   # graticule hint
        o.append(f'<ellipse cx="{cx}" cy="{cy}" rx="{R * k / 3:.2f}" ry="{R:.2f}" fill="none" stroke="#c3cfe0" stroke-width=".08"/>')
    o.append(f'</g><circle cx="{cx}" cy="{cy}" r="{R}" fill="none" stroke="#9db3d9" stroke-width=".25"/>')
    return "".join(o)


def _fig_1_5(t, mx):   # col: a pale globe per region with its countries coloured by status, and the counts beside it
    L = int(G["L"]); W = 46
    reg = lambda r: {"Asia": "Asia and Oceania", "Oceania": "Asia and Oceania", "North America": "Americas", "South America": "Americas"}.get(r, r)
    key = _world_key(); first, last, rg = {}, {}, {}
    for c, y, r in _cl_use_rows():
        first[c] = min(first.get(c, 9999), y); last[c] = max(last.get(c, 0), y); rg[c] = reg(r)
    o = [SF.kicker(0, 3, "Countries since 2021")]
    lg, y = SF.legend(0, 7.5, [(f"New in {L}", "dot", SF.CR), (f"Reporting in {L}", "dot", SF.NAVY), ("Earlier years only", "dot", "#9db3d9")], W, 1.9)
    o.append(lg); y += 1
    nmax = max(sum(1 for c in rg if rg[c] == g) for g in set(rg.values()))
    for i, g in enumerate(("Africa", "Europe", "Americas", "Asia and Oceania", "Middle East")):
        cs = [c for c in rg if rg[c] == g]
        if not cs:
            continue
        fills = {}
        for c in cs:
            k = key(c)
            if k:
                fills[k] = SF.CR if first[c] == L else SF.NAVY if last[c] == L else "#9db3d9"
        R = 6.6; cy = y + R
        o.append(_globe_light(R + .4, cy, R, *REGION_VIEW[g], fills, f"l{i}", {"Europe": 2.6, "Middle East": 2.6, "Africa": 1.45, "Americas": 1.25, "Asia and Oceania": 1.35}[g]))
        n26 = sum(1 for c in cs if last[c] == L); nnew = sum(1 for c in cs if first[c] == L)
        x = 2 * R + 3.2; bw = W - x - 5.2; u = bw / nmax; bh = 2.9; by = cy - 1.7
        o.append(SF.T(x, cy - 2.9, g, 2.3, 700, SF.NAVY))
        bx = x   # stacked bar: new in L, reporting in L, earlier years only, on one scale for all regions
        for v, col in ((nnew, SF.CR), (n26 - nnew, SF.NAVY), (len(cs) - n26, "#9db3d9")):
            if v:
                o.append(f'<rect x="{bx:.2f}" y="{by:.2f}" width="{v * u - .25:.2f}" height="{bh}" rx=".4" fill="{col}"/>')
                if v * u >= 2.6:
                    o.append(SF.T(bx + v * u / 2 - .12, by + bh - .75, str(v), 1.75, 700, "#fff", "middle"))
                bx += v * u
        o.append(SF.T(bx + .9, by + bh - .55, str(len(cs)), 2.6, 700, SF.NAVY))
        o.append(_lk(SF.T(x, cy + 4.6, f"{n26} reporting in {L}" + (f" · {nnew} new" if nnew else ""), 1.85, 700 if nnew else 400, SF.CR if nnew else SF.MUT), f"r|{g}", 1, "svg"))
        y += 2 * R + 2.6
    return "".join(o), y, W

def _globe_wire(cx, cy, R, lon0, lat0, uid, zoom=1.0):
    """Line-art globe: white sphere, land as navy outlines, a fuller graticule; a third take next to the dark dot globes
    (Table 1.6) and the pale status globes (Table 1.5)."""
    world = load_world(); la0 = math.radians(lat0); Z = R * zoom
    def P(lon, lat):
        la, dl = math.radians(lat), math.radians(lon - lon0)
        cosc = math.sin(la0) * math.sin(la) + math.cos(la0) * math.cos(la) * math.cos(dl)
        return cx + Z * math.cos(la) * math.sin(dl), cy - Z * (math.cos(la0) * math.sin(la) - math.sin(la0) * math.cos(la) * math.cos(dl)), cosc > 0
    o = [f'<defs><clipPath id="wg{uid}"><circle cx="{cx}" cy="{cy}" r="{R}"/></clipPath></defs>',
         f'<circle cx="{cx}" cy="{cy}" r="{R}" fill="#ffffff"/><g clip-path="url(#wg{uid})">']
    for lat in range(-60, 90, 30):   # graticule, projected
        pts = [P(lon, lat) for lon in range(-180, 181, 6)]
        seg = [f"{x:.2f},{y:.2f}" for x, y, v in pts if v]
        if len(seg) > 1:
            o.append(f'<polyline points="{" ".join(seg)}" fill="none" stroke="#dbe3ee" stroke-width=".1"/>')
    for lon in range(-180, 180, 30):
        pts = [P(lon, lat) for lat in range(-90, 91, 6)]
        seg = [f"{x:.2f},{y:.2f}" for x, y, v in pts if v]
        if len(seg) > 1:
            o.append(f'<polyline points="{" ".join(seg)}" fill="none" stroke="#dbe3ee" stroke-width=".1"/>')
    for nm, polys in world.items():
        if nm == "Antarctica":
            continue
        d = []
        for poly in polys:
            for rg in poly:
                vis = [(x, y) for x, y, v in (P(lon, lat) for lon, lat in rg) if v]
                if len(vis) > 2:
                    d.append("M" + "L".join(f"{x:.2f},{y:.2f}" for x, y in vis) + "Z")
        if d:
            o.append(f'<path d="{"".join(d)}" fill="#eef2f8" stroke="#1d2c5b" stroke-width=".09" stroke-linejoin="round"/>')
    o.append("</g>")
    return "".join(o)


def _ring(cx, cy, r, parts, w=1.3, gap=.5):
    """Donut ring around a globe: parts [(value, colour)], clockwise from the top, a small gap between parts."""
    tot = sum(v for v, _ in parts) or 1; C = 2 * math.pi * r; o = [f'<circle cx="{cx}" cy="{cy}" r="{r:.2f}" fill="none" stroke="#eef1f6" stroke-width="{w}"/>']
    off = 0
    for v, col in parts:
        if not v:
            continue
        L_ = C * v / tot; d = max(L_ - (gap if len([p for p in parts if p[0]]) > 1 else 0), .2)
        o.append(f'<circle cx="{cx}" cy="{cy}" r="{r:.2f}" fill="none" stroke="{col}" stroke-width="{w}" stroke-dasharray="{d:.2f} {C:.2f}"'
                 f' stroke-dashoffset="{-off:.2f}" transform="rotate(-90 {cx} {cy})"/>')
        off += L_
    return "".join(o)


def _fig_2_8g(t, mx):   # col (shown as 2.9): line-art globe per region, ringed by the share with partnerships
    L = str(G["L"]); W = 46; regs = {}; order = []
    for r in rows(t):
        g = (r.group or "").lower()
        if not g.startswith(("with", "without", "don")):
            continue
        k = 0 if g.startswith("with partnerships") else 1 if g.startswith("without") else 2
        regs.setdefault(lab(r), [0, 0, 0])[k] += int(V(t, r, L))
        if lab(r) not in order:
            order.append(lab(r))
    o = [SF.kicker(0, 3, f"Country-led, {L}")]
    lg, y = SF.legend(0, 7.5, [("With partnerships", "dot", SF.CR), ("Without", "dot", SF.NAVY), ("Don't know", "dot", SF.GR)], W, 2.0)
    o.append(lg); y += 1.5
    R = 5.2; cell = W / 3; zoom = {"Europe": 2.4, "Middle East": 2.4, "Africa": 1.4, "Americas": 1.2, "Asia and Oceania": 1.3}
    for i, g in enumerate(order):   # three to a row, globe ringed by with / without / don't know, name and count under it
        v = regs[g]; c3 = i % 3; cx = c3 * cell + cell / 2; cy = y + R + 1.8
        if g in REGION_VIEW:
            o.append(_globe_wire(cx, cy, R, *REGION_VIEW[g], f"w{i}", zoom.get(g, 1)))
        o.append(_ring(cx, cy, R + 1.2, [(v[0], SF.CR), (v[1], SF.NAVY), (v[2], SF.GR)], 1.15, .45))
        o.append(SF.T(cx, cy + R + 4.6, g, 1.7, 700, SF.NAVY, "middle"))
        o.append(_lk(SF.T(cx, cy + R + 7.6, f"{v[0]} of {sum(v)}", 2.3, 700, SF.CR, "middle"), f"p|{g}"))
        if c3 == 2 or i == len(order) - 1:
            y += 2 * R + 11
    return "".join(o), y, W


def _fig_2_8(t, mx):   # col (shown as 2.9): country-led examples by region, with or without partnerships
    L = str(G["L"]); W = 46; regs = {}
    order = []
    for r in rows(t):
        g = (r.group or "").lower()
        if not g.startswith(("with", "without", "don")):
            continue
        k = 0 if g.startswith("with partnerships") else 1 if g.startswith("without") else 2
        regs.setdefault(lab(r), [0, 0, 0])[k] += int(V(t, r, L))
        if lab(r) not in order:
            order.append(lab(r))
    regions = [(g, [(SF.CR, None)] * v[0] + [(None, SF.NAVY)] * v[1] + [(None, SF.GR)] * v[2], f"{v[0]} of {sum(v)} with partners") for g, v in ((g, regs[g]) for g in order)]
    o = [SF.kicker(0, 3, f"Country-led, {L}")]
    lg, y = SF.legend(0, 7.5, [("With partnerships", "dot", SF.CR), ("Without", "ring", SF.NAVY), ("Don't know", "ring", SF.GR)], W, 2.0)
    rr, h = _region_rows(regions, W, 16, 2.85, 1.15)
    return "".join(o) + lg + f'<g transform="translate(0,{y + 1})">' + "".join(rr) + "</g>", y + 1 + h, W


# ---- richer figures (2 Dec 2026, Filip: "more elaborate, as in the 2025 animated posts") -------------------------
def _cl_use_rows():
    """Country-led examples using the Recommendations, all years, with country and year."""
    out = []
    for r in G["all"]:
        if str(r.get("g_conled", "")).split(".")[0] == "1" and str(r.get("PRO09", "")).split(".")[0] == "1":
            c = (r.get("mcountry") or "").strip()
            if c and c != "NA":
                out.append((c, int(r.get("ryear") or r["year"]), r.get("egriss_region", "")))
    return out


def _map_paths(fills, strokes, X, Y, Wm):
    """World map in mm: fills {world name: colour}, strokes {world name: colour}; returns (svg, height, centroids)."""
    world = load_world()
    X0, Y1 = proj(LON0, LAT1); X1, Y0 = proj(LON1, LAT0)
    s = Wm / (X1 - X0); Hm = (Y1 - Y0) * s
    P = lambda lon, lat: (X + (proj(lon, lat)[0] - X0) * s, Y + (Y1 - proj(lon, lat)[1]) * s)
    o, cent, top = [], {}, []
    for nm, polys in world.items():
        if nm in ("Antarctica", "Fr. S. Antarctic Lands"):
            continue
        d, best = [], (0, None)
        for poly in polys:
            for ri, rg in enumerate(poly):
                if max(abs(rg[i][0] - rg[i - 1][0]) for i in range(1, len(rg))) > 180:
                    continue
                pts = [P(lon, lat) for lon, lat in rg]
                d.append("M" + "L".join(f"{x:.2f},{y:.2f}" for x, y in pts) + "Z")
                if ri == 0:
                    a = cx = cy = 0
                    for (x1, y1), (x2, y2) in zip(pts, pts[1:] + pts[:1]):
                        cr = x1 * y2 - x2 * y1; a += cr; cx += (x1 + x2) * cr; cy += (y1 + y2) * cr
                    if a and abs(a) > best[0]:
                        best = (abs(a), (cx / (3 * a), cy / (3 * a)))
        el = f'<path d="{"".join(d)}" fill="{fills.get(nm, "#e7ebf1")}" stroke="#fff" stroke-width=".12"/>'
        if nm in strokes:
            top.append(f'<path d="{"".join(d)}" fill="none" stroke="{strokes[nm]}" stroke-width=".42"/>')
        o.append(el)
        if best[1]:
            cent[nm] = best[1]
    clip = f'<defs><clipPath id="mapclip"><rect x="{X}" y="{Y}" width="{Wm}" height="{Hm:.2f}"/></clipPath></defs>'
    return clip + '<g clip-path="url(#mapclip)">' + "".join(o + top) + "</g>", Hm, cent


def _world_key():
    names = {k.lower(): k for k in load_world()}
    def k(c):
        c = COUNTRY_ALIAS.get(c, c).replace("*", "").strip().lower()
        return ALIAS.get(c) or names.get(c)
    return k


def _fig_1_6(t, mx):   # strip on the Table 1.6 page: map of 2026 with new countries, key figures, countries by region and year
    L = int(G["L"]); W = 178; o = []
    rows_ = _cl_use_rows(); key = _world_key()
    first = {}
    for c, y, _ in rows_:
        first[c] = min(first.get(c, 9999), y)
    cnt = {}
    for c, y, _ in rows_:
        if y == L:
            cnt[c] = cnt.get(c, 0) + 1
    fills, strokes = {}, {}
    shade = lambda v: "#cfe0f4" if v == 1 else "#8db8e3" if v <= 3 else "#3b71b9"
    for c, v in cnt.items():
        k = key(c)
        if k:
            fills[k] = shade(v)
            if first[c] == L:
                strokes[k] = SF.CR
    o.append(SF.kicker(0, 3.5, f"Country-led examples using the Recommendations, {L}"))
    mp, Hm, cent = _map_paths(fills, strokes, 0, 7, 112)
    o.append(mp)
    placed = []   # label boxes (x0, y0, x1, y1)
    for c, v in sorted(cnt.items(), key=lambda x: -x[1])[:5]:
        k = key(c)
        if k not in cent:
            continue
        x, y = cent[k]; txt = f"{c} {v}"; w = len(txt) * 1.25
        for dx, dy in ((5, -3.5), (5, 3.5), (-5, -3.5), (-5, 3.5), (7, 0), (-7, 0)):
            bx0 = x + dx if dx > 0 else x + dx - w
            box = (bx0, y + dy - 2, bx0 + w, y + dy + .6)
            if not any(not (box[2] < b[0] or box[0] > b[2] or box[3] < b[1] or box[1] > b[3]) for b in placed) and box[0] > 0 and box[2] < 112:
                break
        placed.append(box)
        o.append(f'<circle cx="{x:.1f}" cy="{y:.1f}" r=".55" fill="{SF.NAVY}"/><line x1="{x:.1f}" y1="{y:.1f}" x2="{x + dx * .8:.1f}" y2="{y + dy * .8 - .6:.1f}" stroke="{SF.NAVY}" stroke-width=".18"/>'
                 + SF.T(x + dx, y + dy, txt, 2.1, 700, SF.NAVY, "start" if dx > 0 else "end"))
    ly = 7 + Hm + 3.2
    lg = [("1 example", "#cfe0f4"), ("2 to 3", "#8db8e3"), ("4 or more", "#3b71b9")]
    lx = 0
    for lab_, col in lg:
        o.append(f'<rect x="{lx}" y="{ly - 2}" width="3.4" height="2.4" fill="{col}"/>' + SF.T(lx + 4.2, ly, lab_, 2.1)); lx += 17
    o.append(f'<rect x="{lx}" y="{ly - 2}" width="3.4" height="2.4" fill="#fff" stroke="{SF.CR}" stroke-width=".42"/>' + SF.T(lx + 4.2, ly, f"Reporting for the first time in {L}", 2.1))
    # key figures
    n_ex = sum(cnt.values()); n_c = len(cnt); n_new = sum(1 for c in cnt if first[c] == L); n_all = len(first)
    x0 = 120; y = 9
    for k, (v, lab_, col) in enumerate(((n_ex, "examples", SF.NAVY), (n_c, "countries", "#3b71b9"), (n_new, "new countries", SF.CR))):
        xx = x0 + k * 20
        o.append(SF.T(xx, y + 6, str(v), 7, 700, col) + SF.T(xx, y + 9.2, lab_, 2.1, 400, SF.INK))
    o.append(SF.T(x0, y + 13.6, f"{n_all} countries have reported such an example since 2021", 2.1, 400, SF.MUT))
    # countries by region and year, small multiples
    reg = lambda r: {"Asia": "Asia and Oceania", "Oceania": "Asia and Oceania", "North America": "Americas", "South America": "Americas"}.get(r, r)
    yrs = list(range(2021, L + 1)); per = {}
    seen = {}
    for c, y, r in rows_:
        seen.setdefault((reg(r), y), set()).add(c)
    y = 28; o.append(SF.kicker(x0, y, "Countries reporting, by region and year"))
    mxc = max([len(v) for v in seen.values()] + [1])
    y += 3
    for g in ("Africa", "Europe", "Americas", "Asia and Oceania", "Middle East"):
        o.append(SF.T(x0, y + 4.2, g, 2.1, 700, SF.NAVY))
        for i, yr in enumerate(yrs):
            v = len(seen.get((g, yr), ())); h = 5.2 * v / mxc
            col = SF.CR if yr == L else "#9db3d9"
            o.append(f'<rect x="{x0 + 22 + i * 4.6:.1f}" y="{y + 5.4 - h:.1f}" width="3.3" height="{max(h, .3):.1f}" fill="{col}"/>')
        o.append(SF.T(x0 + 22 + len(yrs) * 4.6 + 1, y + 4.6, str(len(seen.get((g, L), ()))), 2.3, 700, SF.CR))
        y += 7.4
    o.append(SF.T(x0 + 22, y + 1, "2021", 1.8, 400, SF.MUT) + SF.T(x0 + 22 + (len(yrs) - 1) * 4.6 + 3.3, y + 1, str(L), 1.8, 700, SF.CR, "end"))
    H = max(ly + 3, y + 3)
    return "".join(o), H, W


def _fig_2_3b(t, mx):   # strip: cards by lead (left) and known use against all examples by main source (right)
    A = "All examples"; W = 178; o = []
    recs = [r for r in rows(t) if lab(r) in ("IRRS", "IRIS", "IROSS", "Mixed")]
    o.append(SF.kicker(0, 3.5, f"Known use in a policy, strategy or programme, {G['L']}"))
    y = 6
    for k, (top_, nm, col) in enumerate((("Country-led", "Country-led examples", SF.CR), ("Institution-led", "Institution-led examples", SF.IT))):
        yes = [int(_wv(t, r, "Yes", top_)) for r in recs]; tot = sum(int(_wv(t, r, c, top_)) for r in recs for c in ("Yes", "No", "Don't know or no response"))
        yy = y + k * 27
        o.append(f'<rect x="0" y="{yy:.1f}" width="94" height="24.5" rx="1.6" fill="#f3f6fb"/>')
        o.append(SF.T(3, yy + 4.2, nm.upper(), 2.0, 700, col, ls=.18))
        o.append(SF.T(3, yy + 14.5, str(sum(yes)), 9, 700, col) + SF.T(20, yy + 10.6, f"of {tot} using the Recommendations", 2.2, 400, SF.INK)
                 + SF.T(20, yy + 13.6, f"knew of a policy use ({round(100 * sum(yes) / tot) if tot else 0}%)", 2.2, 400, SF.INK))
        f = sum(yes) / tot if tot else 0
        o.append(f'<rect x="3" y="{yy + 17:.1f}" width="34" height="1.4" rx=".7" fill="#dfe5ee"/><rect x="3" y="{yy + 17:.1f}" width="{34 * f:.1f}" height="1.4" rx=".7" fill="{col}"/>')
        bx = 44
        for nmr, v in zip(("IRRS", "IRIS", "IROSS", "Mixed"), yes):
            o.append(f'<rect x="{bx:.1f}" y="{yy + 15:.1f}" width="11.5" height="7.6" rx="1" fill="#fff" stroke="{col}" stroke-width=".3"/>'
                     + SF.T(bx + 5.75, yy + 19.6, str(v), 3.0, 700, col, "middle") + SF.T(bx + 5.75, yy + 21.9, nmr, 1.6, 700, SF.MUT, "middle"))
            bx += 12.5
    # capsules by main source
    x0 = 100; o.append(SF.kicker(x0, 3.5, "By main data source or tool"))
    lg, _ = SF.legend(x0, 8, [("All examples", "ring", SF.GR), ("Known policy use: country-led", "dot", SF.CR), ("institution-led", "dot", SF.IT)], 76, 1.9)
    o.append(lg)
    src = [r for r in rows(t) if lab(r) not in ("IRRS", "IRIS", "IROSS", "Mixed", "Undetermined") and not is_total(r)]
    mxv = max([int(_wv(t, r, "Total", A)) for r in src] + [1]); base = 52; hmax = 36; cw = 9; gap = (76 - cw * len(src)) / max(len(src) - 1, 1)
    for i, r in enumerate(src):
        tot = int(_wv(t, r, "Total", A)); cy_ = int(_wv(t, r, "Yes", "Country-led")); iy_ = int(_wv(t, r, "Yes", "Institution-led"))
        x = x0 + i * (cw + gap); h = hmax * tot / mxv
        o.append(f'<rect x="{x:.1f}" y="{base - h:.1f}" width="{cw}" height="{h:.1f}" rx="{cw / 2}" fill="#f3f6fb" stroke="{SF.GR}" stroke-width=".25"/>')
        hc, hi = hmax * cy_ / mxv, hmax * iy_ / mxv
        o.append(f'<rect x="{x + 1.4:.1f}" y="{base - hc:.1f}" width="{cw - 2.8:.1f}" height="{hc:.1f}" fill="{SF.CR}"/>'
                 f'<rect x="{x + 1.4:.1f}" y="{base - hc - hi:.1f}" width="{cw - 2.8:.1f}" height="{hi:.1f}" fill="{SF.IT}"/>')
        o.append(SF.T(x + cw / 2, base - h - 1.4, f"{cy_ + iy_}/{tot}", 2.1, 700, SF.NAVY, "middle"))
        nm = lab(r).replace("**", "").replace("*", "").replace("Administrative data", "Admin. data").replace("Data integration", "Integration").replace("Tools and Other", "Tools")
        o.append(_lk(SF.T(x + cw / 2, base + 3.2, nm, 1.9, 400, SF.INK, "middle"), "s|" + lab(r).split()[0].lower()))
    return "".join(o), max(base + 5, 60), W


def _fig_4_2b(t, mx):   # strip: flow from seeing EGRISS publications to an impact, then what the impact was
    L = str(G["L"]); W = 178; o = []
    rr = [_r(t, rx) for rx in (r"had an impact", r"did not have", r"^no response")]
    yv, nv, dv = (int(V(t, r, L)) for r in rr); seen = yv + nv + dv
    o.append(SF.kicker(0, 3.5, f"From seeing EGRISS publications to an impact, {L}"))
    top, Hs = 8, 36
    o.append(SF.T(20, top + 5, str(seen), 5, 700, SF.NAVY, "end") + SF.T(20, top + 8.4, "saw or", 2.0, 400, SF.INK, "end") + SF.T(20, top + 10.8, "received", 2.0, 400, SF.INK, "end")
             + SF.T(20, top + 13.2, "EGRISS", 2.0, 400, SF.INK, "end") + SF.T(20, top + 15.6, "publications", 2.0, 400, SF.INK, "end"))
    o.append(f'<rect x="22" y="{top}" width="5" height="{Hs}" rx="1" fill="#9db3d9"/>')
    y0, yt = top, top
    for v, nm, col in ((yv, "reported an impact", SF.NAVY), (nv, "no impact", SF.GR), (dv, "no response or don't know", "#c9d1dd")):
        h = Hs * v / seen; ty = yt
        o.append(f'<path d="M27,{y0:.2f} C46,{y0:.2f} 50,{ty:.2f} 66,{ty:.2f} L66,{ty + h:.2f} C50,{ty + h:.2f} 46,{y0 + h:.2f} 27,{y0 + h:.2f} Z" fill="{col}" opacity=".35"/>'
                 f'<rect x="66" y="{ty:.2f}" width="4" height="{h:.2f}" fill="{col}"/>'
                 + SF.T(72, ty + min(h, 6) / 2 + 1.2, f"{v} {nm}" + (f" ({round(100 * v / seen)}%)" if v == yv else ""), 2.1 if v != yv else 2.4, 700 if v == yv else 400, SF.NAVY if v == yv else SF.INK))
        y0 += h; yt += h + 3
    it = sorted([(lab(r), int(V(t, r, L))) for r in rows(t) if r not in rr and "don't know" not in lab(r).lower()], key=lambda x: -x[1])
    x0 = 110; o.append(SF.kicker(x0, 3.5, f"Of the {yv} reporting an impact, share citing"))
    yy = 9
    for nm, v in it:
        nm = nm.replace("Increased general knowledge of statistics on refugees, IDPs and stateless persons", "Increased general knowledge of the statistics")
        p = v / yv
        ik = next((w for w in ("knowledge", "collection", "training", "integration", "dissemination") if w in nm.lower()), "x")
        o.append(SF.T(x0, yy + 2, nm, 2.1, 400, SF.INK) + _lk(SF.T(W, yy + 2, f"{round(100 * p)}%", 2.3, 700, SF.NAVY, "end"), "i|" + ik, 1))
        o.append(f'<rect x="{x0}" y="{yy + 3}" width="68" height="1.8" rx=".9" fill="#eef1f6"/><rect x="{x0}" y="{yy + 3}" width="{68 * p:.1f}" height="1.8" rx=".9" fill="{SF.IT}"/>')
        yy += 7
    return "".join(o), max(top + Hs + 10, yy) + 1, W


# ---- region globes with one dot per example (2 Dec 2026, Filip: "like the GAIN story" region rows) ----------------
REGION_VIEW = {"Middle East": (45, 28), "Asia and Oceania": (112, 12), "Americas": (-75, 8), "Europe": (15, 50), "Africa": (18, 3)}


def _globe(cx, cy, R, lon0, lat0, hi, uid):
    """Small orthographic globe at (cx, cy), radius R mm; countries in `hi` (world names) filled."""
    world = load_world(); la0 = math.radians(lat0)
    def P(lon, lat):
        la, dl = math.radians(lat), math.radians(lon - lon0)
        cosc = math.sin(la0) * math.sin(la) + math.cos(la0) * math.cos(la) * math.cos(dl)
        return cx + R * math.cos(la) * math.sin(dl), cy - R * (math.cos(la0) * math.sin(la) - math.sin(la0) * math.cos(la) * math.cos(dl)), cosc > 0
    o = [f'<defs><clipPath id="g{uid}"><circle cx="{cx}" cy="{cy}" r="{R}"/></clipPath><radialGradient id="rg{uid}" cx=".35" cy=".3" r=".8">'
         f'<stop offset="0" stop-color="#2d4a8c"/><stop offset="1" stop-color="#14234c"/></radialGradient></defs>',
         f'<circle cx="{cx}" cy="{cy}" r="{R}" fill="url(#rg{uid})"/><g clip-path="url(#g{uid})">']
    for nm, polys in world.items():
        if nm == "Antarctica":
            continue
        d = []
        for poly in polys:
            for rg in poly:
                pts = [P(lon, lat) for lon, lat in rg]
                vis = [(x, y) for x, y, v in pts if v]
                if len(vis) > 2:
                    d.append("M" + "L".join(f"{x:.2f},{y:.2f}" for x, y in vis) + "Z")
        if d:
            o.append(f'<path d="{"".join(d)}" fill="{"#b9dcff" if nm in hi else "#5d78b0"}" stroke="#1d3366" stroke-width=".05"/>')
    o.append(f'</g><circle cx="{cx}" cy="{cy}" r="{R}" fill="none" stroke="#9db3d9" stroke-width=".2"/>')
    return "".join(o)


def _fig_1_6g(t, mx):   # strip on the Table 1.6 page: a globe per region and one dot per country-led example using the Recommendations
    L = int(G["L"]); W = 178; o = []
    reg = lambda r: {"Asia": "Asia and Oceania", "Oceania": "Asia and Oceania", "North America": "Americas", "South America": "Americas"}.get(r, r)
    rows_ = _cl_use_rows(); key = _world_key()
    byreg, ctry = {}, {}
    for c, y, r in rows_:
        g = reg(r); byreg.setdefault(g, []).append(y)
        k = key(c)
        if k:
            ctry.setdefault(g, set()).add(k)
    order = sorted([g for g in REGION_VIEW if g in byreg], key=lambda g: len(byreg[g]))
    o.append(SF.kicker(0, 3.5, f"Country-led examples using the Recommendations, 2021–{L}: one dot per example"))
    lg, y = SF.legend(0, 8, [(f"Reported in {L}", "dot", SF.CR), ("Reported 2021 to " + str(L - 1), "dot", "#6f9ddc")], 110, 2.0)
    o.append(lg); y += 1
    d, r_, per = 2.05, .8, 44
    for i, g in enumerate(order):
        ys = sorted(byreg[g], key=lambda v: (v != L, v))   # this year first
        n = len(ys); rows_n = (n + per - 1) // per; hh = max(rows_n * d, 9.3)
        cy = y + hh / 2
        o.append(_globe(4.9, cy, 4.8, *REGION_VIEW[g], ctry.get(g, set()), i))
        o.append(SF.T(12.4, cy + .9, g, 2.4, 700, SF.NAVY))
        x0 = 36; wcap = min(n, per) * d + 2.6
        o.append(f'<rect x="{x0 - 1.3}" y="{cy - rows_n * d / 2 - 1.1:.2f}" width="{wcap:.2f}" height="{rows_n * d + 2.2:.2f}" rx="{(rows_n * d + 2.2) / 2:.2f}" fill="#e8eef8"/>')
        for k, yr in enumerate(ys):
            px = x0 + (k % per) * d + r_; py = cy - rows_n * d / 2 + (k // per) * d + r_
            o.append(f'<circle cx="{px:.2f}" cy="{py:.2f}" r="{r_}" fill="{SF.CR if yr == L else "#6f9ddc"}"/>')
        n26 = sum(1 for v in ys if v == L)
        o.append(SF.T(x0 + wcap + 1.5, cy + 1.2, str(n), 3.6, 700, SF.NAVY) + _lk(SF.T(x0 + wcap + 1.5 + len(str(n)) * 2.3 + 1, cy + 1, f"{n26} in {L}", 2.1, 400, SF.CR), f"r|{g}", 1))
        y += hh + 2.0
    # 2 Dec 2026 (Filip): no key figures down the right
    return "".join(o), y + 1, W


# ---- Table 2.2 as chessboards (2 Dec 2026, Filip: like the 2025 national population video) -----------------------
def _board(x0, y0, Wb, Hb, n, mode, col, uid):
    """Perspective 8x8 board, top-left (x0, y0); n pieces; mode 'apart' (huddled in the left columns) or 'together'
    (spread over the board, framed as one)."""
    o = []; N = 8
    def P(u, v):   # u, v in 0..1 (v=0 back row); the back row is 72% of the front width
        w = Wb * (.72 + .28 * v)
        return x0 + Wb / 2 + (u - .5) * w, y0 + Hb * v
    for i in range(N):
        for j in range(N):
            pts = [P(i / N, j / N), P((i + 1) / N, j / N), P((i + 1) / N, (j + 1) / N), P(i / N, (j + 1) / N)]
            o.append('<path d="M' + "L".join(f"{x:.2f},{y:.2f}" for x, y in pts) + f'Z" fill="{"#22356a" if (i + j) % 2 else "#2c4380"}"/>')
    if mode == "together":
        pts = [P(0, 0), P(1, 0), P(1, 1), P(0, 1)]
        o.append('<path d="M' + "L".join(f"{x:.2f},{y:.2f}" for x, y in pts) + f'Z" fill="none" stroke="{col}" stroke-width=".45"/>')
    cells = ([(i, j) for i in range(3) for j in range(N)] if mode == "apart" else [(i, j) for j in range(N) for i in range(N)])
    if mode == "together" and n < len(cells):
        step = len(cells) / n
        cells = [cells[int(k * step)] for k in range(n)]
    for k, (i, j) in enumerate(sorted(cells[:n], key=lambda c: c[1])):   # back rows first
        cx, cy = P((i + .5) / N, (j + .5) / N); s = .55 + .45 * (j + .5) / N
        o.append(f'<ellipse cx="{cx:.2f}" cy="{cy + .15:.2f}" rx="{.95 * s:.2f}" ry="{.35 * s:.2f}" fill="#0e1b3d" opacity=".5"/>'
                 f'<path d="M{cx - .8 * s:.2f},{cy:.2f} L{cx - .35 * s:.2f},{cy - 1.9 * s:.2f} L{cx + .35 * s:.2f},{cy - 1.9 * s:.2f} L{cx + .8 * s:.2f},{cy:.2f} Z" fill="{col}"/>'
                 f'<circle cx="{cx:.2f}" cy="{cy - 2.35 * s:.2f}" r="{.6 * s:.2f}" fill="{col}"/>')
    return "".join(o)


def _board_top(x0, y0, S, n, mode, col, rim, uid):
    """Board seen from above, S mm square; pieces as shaded discs. 'apart': huddled in one corner block;
    'together': spread evenly over the whole board, which is framed as one."""
    N = 8; c = S / N; o = []
    # 2 Dec 2026 (Filip: "align with the colour scheme in GAIN reports, not so fluorescent"): pale flat board, flat discs
    o.append(f'<rect x="{x0 - 1.2:.2f}" y="{y0 - 1.2:.2f}" width="{S + 2.4:.2f}" height="{S + 2.4:.2f}" rx="1.2" fill="#ffffff" stroke="#c9d3e3" stroke-width=".25"/>')
    for i in range(N):
        for j in range(N):
            o.append(f'<rect x="{x0 + i * c:.2f}" y="{y0 + j * c:.2f}" width="{c:.2f}" height="{c:.2f}" fill="{"#e6ebf2" if (i + j) % 2 else "#f3f6fb"}"/>')
    if mode == "together":
        o.append(f'<rect x="{x0 - .6:.2f}" y="{y0 - .6:.2f}" width="{S + 1.2:.2f}" height="{S + 1.2:.2f}" rx="1.1" fill="none" stroke="{col}" stroke-width=".45"/>')
        cells = [(i, j) for j in range(N) for i in range(N)]
        step = len(cells) / n if n else 1
        cells = [cells[int(k * step)] for k in range(min(n, len(cells)))]
    else:
        side = 5   # a tight block in the corner, filled row by row
        cells = [(i, j) for j in range(N) for i in range(side)][:n]
        bh = (len(cells) + side - 1) // side
        o.append(f'<rect x="{x0 + .25:.2f}" y="{y0 + .25:.2f}" width="{side * c - .5:.2f}" height="{bh * c - .5:.2f}" rx=".8" fill="none" stroke="{col}" stroke-width=".3" stroke-dasharray=".9 .6"/>')
    r = c * .36
    for i, j in cells:
        cx, cy = x0 + (i + .5) * c, y0 + (j + .5) * c
        o.append(f'<circle cx="{cx + .15:.2f}" cy="{cy + .2:.2f}" r="{r:.2f}" fill="#1d2c5b" opacity=".12"/>'
                 f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{r:.2f}" fill="{col}" stroke="{rim}" stroke-width=".15"/>'
                 f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{r * .5:.2f}" fill="none" stroke="#ffffff" stroke-width=".14" opacity=".6"/>')
    return "".join(o)


def _fig_2_2b(t, mx):   # col: boards from above, 2 x 2 (country-led and institution-led; apart and together)
    L = str(G["L"]); W = 46; o = []
    # 2 Dec 2026 (Filip: "no text, just a graph that explains all"): no title, subtitle or footnote; the boards carry it
    S = 19.4; y = 0; k = 0
    # 2 Dec 2026 (Filip): one colour per lead (coral country-led, teal institution-led), light tone apart, deep tone together
    TONES = {"Country-led": (("#f2a3a0", "#d98583", "#e07a77"), ("#d9534f", "#b8403d", "#d9534f")),
             "Institution-led": (("#9fd6d9", "#7fbcc0", "#4fb0b5"), ("#2f969c", "#237a7f", "#2f969c"))}
    for g, nm in ((["country"], "Country-led"), (["institution"], "Institution-led")):
        rr = [r for r in rows(t, g) if r.labs and r.labs[0].lower().startswith("using")]
        nat = int(sum(V(t, r, L) for r in rr if "national" in lab(r).lower())); only = int(sum(V(t, r, L) for r in rr if "only" in lab(r).lower()))
        o.append(SF.T(0, y + 2.4, nm.upper(), 2.0, 700, SF.NAVY, ls=.15)); y += 4.4
        (a1, a2, a3), (t1, t2, t3) = TONES[nm]
        for c_i, (v, mode, col, rim, c2, lab1) in enumerate(((only, "apart", a1, a2, a3, "apart"), (nat, "together", t1, t2, t3, "together"))):
            x = c_i * (S + 4.6)
            o.append(_board_top(x + 1.2, y + 1.2, S, v, mode, col, rim, f"{k}"))
            o.append(_lk(SF.T(x + 1.2, y + S + 6.6, str(v), 4.6, 700, c2), f"{nm}|{mode}", -1 if c_i == 0 else 1, "svg") + SF.T(x + 1.2 + len(str(v)) * 2.7 + 1, y + S + 6.2, lab1, 2.0, 400, SF.INK))
            k += 1
        y += S + 10
    return "".join(o), y - 2, W


def _lk(el, k, side=None, lane=None):
    """4 Dec 2026: mark a figure element as the start of a link to its table cell (see link_js)."""
    a = f' data-k="{esc(k)}"' + (f' data-side="{side}"' if side else "") + (f' data-lane="{lane}"' if lane else "")
    return re.sub(r"^<(\w+)", lambda m: "<" + m.group(1) + a, el, count=1)


STORY = {"2.2": ("col", _fig_2_2b), "2.3": ("strip", _fig_2_3b), "1.6": ("strip", _fig_1_6g), "2.7": ("strip", _fig_2_7), "4.2": ("strip", _fig_4_2b),
         "5.2": ("strip", _fig_5_2), "1.5": ("col", _fig_1_5), "2.8": ("col", _fig_2_8g)}
# room left on each page today (mm, measured on the 2 Dec 2026 print): a strip may use this minus a margin
STORY_ROOM = {"1.6": 81, "2.2": 50, "2.3": 70, "2.7": 68, "4.2": 119, "5.2": 122, "2.8": 68}

STORY_ON = os.environ.get("GAIN_STORY", "1") == "1"   # 4 Dec 2026: Filip added the story figures and ribbons to the main print (GAIN_STORY=0 builds without)
MINI_ON = os.environ.get("GAIN_MINI", "0") == "1"   # off in the print until Filip decides; GAIN_MINI=1 builds the mock-up
MINI_ROOM = {"4.2": 26}   # mm the chart may run below the text where the page has room to spare (4.2: about 120 mm free)

KEEP_LAST = r"^(main source, |cumulative )"   # 1 Dec 2026: columns that follow the year columns in Tables 1.4.a and 1.5


# 1 Dec 2026 (Filip): tables shown with lead as column groups, country-led first, then institution-led, then all examples.
PIVOT = {"2.6", "2.7", "6.1"}
if LEGACY:
    PIVOT = set()
PIVOT_LEADS = [("country", "Country-led"), ("institution", "Institution-led"), ("cso", "CSO-led or other"), ("overall", "All examples")]


def pivot_lead(t):
    """Turn row blocks by lead into column groups (after the text and chart have been drafted from the stacked table)."""
    data = [r for r in t.rows if r.kind == "data"]
    lead_of = lambda g: next((k for k, _ in PIVOT_LEADS if k in (g or "").lower()), None)
    present = [k for k, _ in PIVOT_LEADS if any(lead_of(r.group) == k for r in data)]
    if len(present) < 2 or any(lead_of(r.group) is None for r in data):
        qa(t.id, "lead columns not applied: row blocks are not all by lead")
        return
    labels = list(dict.fromkeys(lab(r) for r in data))
    labels = [x for x in labels if not is_total(next(r for r in data if lab(r) == x))] + [x for x in labels if is_total(next(r for r in data if lab(r) == x))]
    val = {(lead_of(r.group), lab(r)): r for r in data}
    cols = list(t.cols)
    t.cols = [c for _ in present for c in cols]
    t.top = [dict(PIVOT_LEADS)[k] for k in present for _ in cols]
    rows_ = []
    for lb in labels:
        vals = []
        for k in present:
            r = val.get((k, lb))
            vals += list(r.vals) if r is not None else ["-"] * len(cols)
        rows_.append(B.Row("data", None, [lb], vals))
    t.rows = rows_
    t.lab_heads = [next((h for h in reversed(t.lab_heads) if h.strip()), "")]   # the lead heading moves into the column groups
    t.nlab = 1
    t._pivoted = True


def ren_ids(h):
    return re.sub(r"\b1\.4\.a\b", "1.4", h)


def keep_last(t):
    """The parser puts columns that are neither years nor Total first; put these back at the end, as in the table."""
    idx = [i for i, c in enumerate(t.cols) if re.match(KEEP_LAST, c, re.I)]
    if not idx:
        return
    order = [i for i in range(len(t.cols)) if i not in idx] + idx
    t.cols = [t.cols[i] for i in order]
    if t.top:
        t.top = [t.top[i] for i in order]
    for r in t.rows:
        if r.vals:
            r.vals = [r.vals[i] for i in order]
    B.QA[:] = [q for q in B.QA if not (q[0] == t.id and "value columns re-ordered" in q[1])]


def render_table(t, rs, pt, pad, widths):
    labw, valw = widths
    L = max(t.years) if t.years else G["L"]
    nl = len(labw)
    o = [f'<table class="gt" style="font-size:{pt}pt;--pad:{pad}mm">',
         "<colgroup>" + "".join(f'<col style="width:{w:.2f}mm">' for w in labw + valw) + "</colgroup><thead>"]
    heads = disp_lab_heads(t)
    if t.top:
        o.append("<tr>" + f'<th colspan="{nl}"></th>')
        i = 0
        while i < len(t.cols):
            j = i
            while j + 1 < len(t.cols) and t.top[j + 1] == t.top[i]:
                j += 1
            o.append(f'<th class="grp" colspan="{j - i + 1}">{esc(B.disp(t.top[i]))}</th>')
            i = j + 1
        o.append("</tr>")
    o.append("<tr>" + "".join(f'<th class="lab">{esc(h)}</th>' for h in heads[:nl]))
    for c in t.cols:
        o.append(f'<th class="num">{esc(B.disp(c))}</th>')
    o.append("</tr></thead><tbody>")
    # rowspans for group columns
    n = len(rs)
    spans = [dict() for _ in range(nl - 1)]
    for j in range(nl - 1):
        k = 0
        key = (lambda r: r.group) if j == 0 else (lambda r: (r.group, r.labs[0] if len(r.labs) > 1 else None))
        while k < n:
            r = rs[k]
            if r.kind != "data" or r.group is None or B.disp(r.group).lower() == "total":
                k += 1; continue
            m = k
            while m + 1 < n and rs[m + 1].kind == "data" and rs[m + 1].group is not None and key(rs[m + 1]) == key(r):
                m += 1
            spans[j][k] = m - k + 1
            for q in range(k + 1, m + 1):
                spans[j][q] = 0
            k = m + 1
    for idx, r in enumerate(rs):
        if r.kind == "sub":
            o.append(f'<tr class="sub"><td colspan="{nl + len(t.cols)}">{esc(B.disp(r.labs[0]))}</td></tr>')
            continue
        total = is_total(r)
        endg = any(spans[j].get(idx + 1, 1) != 0 for j in range(nl - 1)) if nl > 1 else False
        cls = ("trow" if total else "") + (" gend" if (nl > 1 and idx + 1 < n and spans[0].get(idx + 1, 1) != 0) else "")
        o.append(f'<tr class="{cls.strip()}">')
        keep = t.id == "1.7.c"
        if nl > 1 and (r.group is None or B.disp(r.group).lower() == "total"):
            txt = r.labs[0] if r.group is None else " ".join(x for x in r.labs if x and x.lower() != "total") or "Total"
            if r.group and B.disp(r.group).lower() == "total":
                txt = B.disp(r.labs[0]) if r.labs[0] else "Total"
                o.append(f'<td class="lab" colspan="{nl}">{esc(txt)}</td>')
            else:
                o.append(f'<td class="lab" colspan="{nl}">{esc(B.disp(txt, keep))}</td>')
        else:
            for j in range(nl - 1):
                sp = spans[j].get(idx, 1)
                if sp:
                    g = r.group if j == 0 else (r.labs[0] if len(r.labs) > 1 else "")
                    o.append(f'<td class="lab grp" rowspan="{sp}">{esc(B.disp(g))}</td>')
            o.append(f'<td class="lab">{esc(B.disp(lab(r), keep))}</td>')
        for c, v in zip(t.cols, r.vals):
            cl = cell_cls(t, c, L)
            if v and not B.NUM.match(v) and v != "-":
                cl = "txt"
            o.append(f'<td class="{cl}">{esc("–" if v == "-" else v)}</td>')
        o.append("</tr>")
    o.append("</tbody></table>")
    return "".join(o)


EGRISS_MARK = """<svg class="logo" viewBox="0 0 250 78" xmlns="http://www.w3.org/2000/svg">
<path d="M8 30 L44 30 L60 14 L60 0 Z" fill="{c1}"/><path d="M0 30 L52 30 L52 46 L0 46 Z" fill="{c2}"/>
<path d="M8 46 L44 46 L60 62 L60 76 Z" fill="{c3}"/><path d="M26 30 L60 30 L60 46 L26 46 Z" fill="{c4}"/>
<text x="68" y="52" font-family="'Avenir Next', Avenir, 'Helvetica Neue', Arial, sans-serif" font-weight="700" font-size="44" letter-spacing="1" fill="{t}">EGRISS</text>
<text x="70" y="64" font-family="'Avenir Next', Avenir, Arial, sans-serif" font-weight="700" font-size="8.2" fill="{t}">EXPERT GROUP ON REFUGEE, IDP</text>
<text x="70" y="74" font-family="'Avenir Next', Avenir, Arial, sans-serif" font-weight="700" font-size="8.2" fill="{t}">AND STATELESSNESS STATISTICS</text></svg>"""


def logo(dark=True):
    return EGRISS_MARK.format(c1="#2f6fd0", c2="#5aa9e6", c3=TEAL, c4=NAVY if dark else "#ffffff", t=NAVY if dark else "#ffffff")


def waves(kind="top"):
    if kind == "cover":
        return ('<svg class="waves" viewBox="0 0 210 60" preserveAspectRatio="none" xmlns="http://www.w3.org/2000/svg">'
                '<path d="M0 0 H210 V8 C170 30 120 34 60 34 C30 34 10 28 0 22 Z" fill="#9fb2de" fill-opacity="0.85"/>'
                '<path d="M95 0 H210 V44 C190 30 160 16 95 0 Z" fill="#62c9cf"/>'
                '<path d="M90 0 H210 V12 C180 22 140 22 90 0 Z" fill="#4b8cc6"/></svg>')
    if kind == "bottom":
        return ('<svg class="waves bottom" viewBox="0 0 210 30" preserveAspectRatio="none" xmlns="http://www.w3.org/2000/svg">'
                '<path d="M0 0 C6 14 14 24 24 30 H0 Z" fill="#62c9cf"/><path d="M0 18 C14 22 24 26 30 30 H0 Z" fill="#3f86c4"/></svg>')
    return ('<svg class="waves" viewBox="0 0 210 34" preserveAspectRatio="none" xmlns="http://www.w3.org/2000/svg">'
            '<path d="M12 0 H210 V8 C170 16 120 17 90 16 C60 15 30 9 12 0 Z" fill="#a9bde4" fill-opacity="0.8"/>'
            '<path d="M140 0 H210 V30 C196 20 176 8 140 0 Z" fill="#62c9cf"/>'
            '<path d="M136 0 H210 V10 C190 12 165 10 136 0 Z" fill="#4185c4"/></svg>')


def sheet(inner, page=None, cls="", draft=None):
    pn = f'<div class="pno"><span>|</span>{page}</div>' if page else ""
    dm = f'<div class="dm dmtag">{esc(draft)}</div>' if draft else ""
    return f'<section class="sheet {cls}">{dm}{inner}{pn}</section>'


# ============================================================================
# 8. World map from TopoJSON (stdlib)
# ============================================================================
ALIAS = {"democratic republic of the congo": "Dem. Rep. Congo", "central african republic": "Central African Rep.",
         "dominican republic": "Dominican Rep.", "lao people's democratic republic": "Laos", "republic of moldova": "Moldova",
         "kosovo": "Kosovo", "solomon islands": "Solomon Is.", "united republic of tanzania": "Tanzania",
         "syrian arab republic": "Syria", "state of palestine": "Palestine", "türkiye": "Turkey", "turkiye": "Turkey",
         "south sudan": "S. Sudan", "bosnia and herzegovina": "Bosnia and Herz.", "iran (islamic republic of)": "Iran",
         "venezuela (bolivarian republic of)": "Venezuela", "bolivia (plurinational state of)": "Bolivia",
         "republic of korea": "South Korea", "russian federation": "Russia", "viet nam": "Vietnam",
         "united kingdom of great britain and northern ireland": "United Kingdom", "united states": "United States of America",
         "equatorial guinea": "Eq. Guinea", "eswatini": "eSwatini", "north macedonia": "Macedonia", "czech republic": "Czechia",
         "cote d'ivoire": "Côte d'Ivoire", "congo": "Congo", "western sahara": "W. Sahara", "brunei darussalam": "Brunei"}
POINTS = {"cabo verde": (-23.6, 15.1), "liechtenstein": (9.55, 47.15), "monaco": (7.42, 43.74), "malta": (14.4, 35.9),
          "singapore": (103.8, 1.35), "bahrain": (50.55, 26.07), "mauritius": (57.55, -20.3), "seychelles": (55.45, -4.6),
          "comoros": (43.3, -11.7), "sao tome and principe": (6.6, 0.3), "andorra": (1.52, 42.5), "san marino": (12.45, 43.94),
          "maldives": (73.5, 4.2), "barbados": (-59.55, 13.15), "samoa": (-172, -13.8), "tonga": (-175.2, -21.2),
          "grenada": (-61.7, 12.1), "saint lucia": (-61.0, 13.9), "antigua and barbuda": (-61.8, 17.1), "dominica": (-61.35, 15.4),
          "saint vincent and the grenadines": (-61.2, 13.25), "saint kitts and nevis": (-62.75, 17.3), "tuvalu": (179.2, -8.5),
          "kiribati": (173.0, 1.4), "palau": (134.5, 7.5), "nauru": (166.9, -0.5), "marshall islands": (171.2, 7.1),
          "micronesia (federated states of)": (158.2, 6.9), "luxembourg": (6.1, 49.8), "hong kong": (114.2, 22.3)}
LON0, LON1, LAT0, LAT1 = -128, 180, -48, 76


def proj(lon, lat):
    y = 1.25 * math.log(math.tan(math.pi / 4 + 0.4 * math.radians(max(min(lat, 85), -85))))
    return math.radians(lon), y


def load_world():
    p = os.path.join(HERE, "vendor", "countries-110m.json")
    topo = json.load(open(p, encoding="utf-8"))
    sx, sy = topo["transform"]["scale"]; tx_, ty = topo["transform"]["translate"]
    arcs = []
    for arc in topo["arcs"]:
        x = y = 0; pts = []
        for dx, dy in arc:
            x += dx; y += dy
            pts.append((x * sx + tx_, y * sy + ty))
        arcs.append(pts)
    def ring(idx):
        pts = []
        for i in idx:
            a = arcs[i] if i >= 0 else arcs[~i][::-1]
            pts.extend(a if not pts else a[1:])
        return pts
    out = {}
    for g in topo["objects"]["countries"]["geometries"]:
        polys = [g["arcs"]] if g["type"] == "Polygon" else g["arcs"] if g["type"] == "MultiPolygon" else []
        out[g["properties"]["name"]] = [[ring(r) for r in poly] for poly in polys]
    return out


def svg_map(counts, W=210):
    world = load_world()
    X0, Y1 = proj(LON0, LAT1); X1, Y0 = proj(LON1, LAT0)
    s = W / (X1 - X0)
    H = (Y1 - Y0) * s
    P = lambda lon, lat: ((proj(lon, lat)[0] - X0) * s, (Y1 - proj(lon, lat)[1]) * s)
    names = {k.lower(): k for k in world}
    def key(c):
        k = c.replace("*", "").strip()
        a = ALIAS.get(k.lower())
        return a if a else names.get(k.lower())
    mx = max(counts.values()) if counts else 1
    def fill(v):
        return "#a9c6ec" if v == 1 else "#6f9ddc" if v <= 3 else "#3b6fc0"
    o = [f'<svg viewBox="0 0 {W} {H:.1f}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>',
         f'<defs><clipPath id="mclip"><rect width="{W}" height="{H:.1f}"/></clipPath></defs><g clip-path="url(#mclip)">']
    hit = {key(c): v for c, v in counts.items() if key(c)}
    cent = {}
    for nm, polys in world.items():
        if nm in ("Antarctica", "Fr. S. Antarctic Lands"):
            continue
        d = []
        best = (0, None)
        for poly in polys:
            for ri, rg in enumerate(poly):
                pts = [P(lon, lat) for lon, lat in rg]
                if max(abs(rg[i][0] - rg[i - 1][0]) for i in range(1, len(rg))) > 180:
                    continue
                d.append("M" + "L".join(f"{x:.2f},{y:.2f}" for x, y in pts) + "Z")
                if ri == 0:
                    a = cx = cy = 0
                    for (x1, y1), (x2, y2) in zip(pts, pts[1:] + pts[:1]):
                        cr = x1 * y2 - x2 * y1
                        a += cr; cx += (x1 + x2) * cr; cy += (y1 + y2) * cr
                    if abs(a) > best[0] and a:
                        best = (abs(a), (cx / (3 * a), cy / (3 * a)))
        v = hit.get(nm, 0)
        o.append(f'<path d="{"".join(d)}" fill="{fill(v) if v else "#dfe3ea"}" stroke="#fff" stroke-width="0.18"/>')
        if best[1]:
            cent[nm] = best[1]
    o.append("</g>")
    unplaced = []
    pins = []
    for c, v in sorted(counts.items(), key=lambda x: x[1]):
        k = key(c)
        pt = cent.get(k) if k else None
        if pt is None and c.replace("*", "").strip().lower() in POINTS:
            pt = P(*POINTS[c.replace("*", "").strip().lower()])
        if pt is None:
            unplaced.append(c); continue
        pins.append((pt, v))
    for (x, y), v in pins:
        o.append(f'<g transform="translate({x:.2f},{y:.2f})"><path d="M0,0 L-1.25,-2.6 A2.6,2.6 0 1 1 1.25,-2.6 Z" fill="#e15b62" stroke="#fff" stroke-width="0.25"/>'
                 f'<text x="0" y="-3.35" font-size="2.6" font-weight="700" fill="#fff" text-anchor="middle">{v}</text></g>')
    o.append("</svg>")
    return "".join(o), H, unplaced


# ============================================================================
# 8b. Regional profiles (1 Dec 2026): one A4 page per regional body, after Section 6 and before the maps.
#     Replaces the Arab States country profile (old Table 1.7.c). Members come from regional_bodies.csv (body,
#     country) in the GAIN Tables 2026 script folder; figures are built straight from the group roster, all years.
# ============================================================================
REG_CSV_DEFAULT = os.path.join(os.path.expanduser("~"), "Library", "CloudStorage", "OneDrive-SharedLibraries-UNHCR 2",
                               "EGRISS Secretariat - Documents", "905 - Implementation of Recommendations", "01_GAIN Survey",
                               "Integration & GAIN Survey", "EGRISS GAIN Survey 2026", "08 Output", "11 Script", "GAIN Tables 2026 Legacy",
                               "regional_bodies.csv")
# body key in the CSV -> (name in the header, short name in the text, group label or "")
BODIES = [("ESCWA", "Economic and Social Commission for Western Asia (ESCWA)", "ESCWA", "Arab States"),
          ("ECE", "Economic Commission for Europe (ECE)", "ECE", ""),
          ("ESCAP", "Economic and Social Commission for Asia and the Pacific (ESCAP)", "ESCAP", ""),
          ("AU", "African Union (AU)", "the African Union", ""),
          ("ECLAC", "Economic Commission for Latin America and the Caribbean (ECLAC)", "ECLAC", "Latin America and the Caribbean")]
COUNTRY_ALIAS = {"Laos": "Lao People's Democratic Republic"}   # GAIN spelling variants -> the name in regional_bodies.csv

# Partner names, as partner_map14 in AR.2.14.0 Partner_Map_2026_20261130.R (same patterns, case-insensitive)
PARTNER_MAP = [
    ("Joint Data Center on Forced Displacement (JDC)", r"(world bank\s*[-–/]?\s*unhcr\s*)?joint data cent(er|re)[a-z ]*|\bJDC\b"),
    ("World Bank", r"world bank|word bank|banque mondiale|banco mundial|\bWB\b|\(BM\)"),
    ("European Union (EU)", r"european union|unión europea|union européenne|union europeenne|\bEU\b|\bUE\b"),
    ("United Nations High Commissioner for Refugees (UNHCR)", r"unhcr|acnur|\bHCR\b|un refugee agency|high commissioner for refugees"),
    ("International Organization for Migration (IOM)", r"\bIOM\b|\bOIM\b|international organi[sz]ation for migration"),
    ("United Nations Population Fund (UNFPA)", r"unfpa|fnuap|united nations population fund|fondo de poblaci(ó|o)n de las naciones unidas|صندوق الامم المتحدة للسكان"),
    ("International Labour Organization (ILO)", r"\bILO\b|\bOIT\b|international labou?r organi[sz]ation"),
    ("United Nations Development Programme (UNDP)", r"\bUNDP\b|\bPNUD\b|united nations development programme"),
    ("United Nations Children's Fund (UNICEF)", r"unicef|fondo de las naciones unidas para la infancia"),
    ("Statistics Sweden", r"stat[a-z]*stics swe+den|\bSCB\b"),
    ("World Food Programme (WFP)", r"\bWFP\b|\bPAM\b|world food programme|programme alimentaire mondial"),
    ("Economic and Social Commission for Asia and the Pacific (ESCAP)", r"\bESCAP\b"),
    ("Deutsche Gesellschaft für Internationale Zusammenarbeit (GIZ)", r"\bGIZ\b"),
    ("Expert Group on Refugee, IDP and Statelessness Statistics (EGRISS)", r"egriss|expert group on refugee"),
    ("Joint IDP Profiling Service (JIPS)", r"\bJIPS\b|joint idp profiling"),
    ("World Health Organization (WHO)", r"world health organi[sz]ation|organizaci.n mundial de la salud|\(WHO\)|^\s*WHO\s*$"),
    ("African Union Commission (AUC)", r"african union|\bAUC\b|statafric"),
    ("Vital Strategies", r"vital strateg"),
    ("United Nations Country Team (UNCT)", r"\bUNCT\b|un country team|united nations country team"),
    ("Statistics Norway", r"statistics norway|\bSSB\b"),
    ("Office for the Coordination of Humanitarian Affairs (OCHA)", r"\bOCHA\b|coordination of humanitarian affairs"),
    ("Food and Agriculture Organization (FAO)", r"\bFAO\b|food and agriculture organi[sz]ation"),
    ("Economic and Social Commission for Western Asia (ESCWA)", r"\bESCWA\b|commission for western asia"),
]
PARTNER_RX = [(nm, re.compile(rx, re.I)) for nm, rx in PARTNER_MAP]
SRC_NAME = {"SURVEY": "Survey", "ADMINISTRATIVE DATA": "Administrative data", "CENSUS": "Census", "DATA INTEGRATION": "Data integration",
            "NON-TRADITIONAL": "Non-traditional", "GUIDANCE/TOOLKIT": "Tools and Other", "OTHER": "Tools and Other",
            "STRATEGY": "Tools and Other", "WORKSHOP/TRAINING": "Tools and Other"}
SRC_ORDER = ["Survey", "Census", "Administrative data", "Data integration", "Non-traditional", "Tools and Other", "Not reported"]
REC_CATS = [("IRRS", "IRRS only"), ("IRIS", "IRIS only"), ("IROSS", "IROSS only"), ("Mixed", "Mixed (more than one)")]
REC_TXT = {"IRRS": "the IRRS", "IRIS": "the IRIS", "IROSS": "the IROSS", "Mixed": "more than one set of the Recommendations"}


def reg_csv_path():
    for p in (os.environ.get("GAIN_REGIONAL_BODIES", ""), os.path.join(HERE, "regional_bodies.csv"), REG_CSV_DEFAULT):
        if p and os.path.exists(p):
            return p
    return None


def load_bodies():
    """{body: [countries]} from regional_bodies.csv; lines starting with # are comments."""
    p = reg_csv_path()
    if not p:
        raise FileNotFoundError("regional_bodies.csv not found (set GAIN_REGIONAL_BODIES)")
    lines = [l for l in open(p, encoding="utf-8-sig") if l.strip() and not l.lstrip().startswith("#")]
    mem = {}
    for r in csv.DictReader(lines):
        mem.setdefault(r["body"].strip(), []).append(r["country"].strip())
    return p, mem


def _cty(r):
    c = (r.get("mcountry") or "").strip()
    return COUNTRY_ALIAS.get(c, c)


def _partners(r):
    """Harmonised partners named in an example (PRO18_p1..p8, any type of support); unmatched names are left out."""
    hits = set()
    for k in range(1, 9):
        txt = (r.get(f"PRO18_p{k}") or "").strip()
        if not txt or txt == "NA":
            continue
        rest = txt
        for nm, rx in PARTNER_RX:
            if rx.search(rest):
                hits.add(nm)
                if "JDC" in nm:
                    rest = rx.sub("", rest)
    return hits


def _rec_cat(r):
    if not _is1(r, "PRO09"):
        return None
    a, b, c = (_is1(r, f"PRO10.{k}") for k in "ABC")
    n = a + b + c
    return "Mixed" if n >= 2 else "IRRS" if a else "IRIS" if b else "IROSS" if c else "Undetermined"


def _src_name(r):
    return SRC_NAME.get((r.get("PRO08") or "").strip().upper(), "Not reported")


def _trim(t, k=118):
    t = re.sub(r"\s+", " ", t)
    return t if len(t) <= k else t[:k - 1].rsplit(" ", 1)[0] + "…"


# ---- 1 Dec 2026 (v2): profile pages with two regional maps and a grid of mini-charts --------------------------------------
# Map geography. GEO_ALIAS: regional_bodies.csv / GAIN names that the base map spells differently (ALIAS covers the rest).
GEO_ALIAS = {"netherlands (kingdom of the)": "Netherlands", "democratic people's republic of korea": "North Korea",
             "republic of the congo": "Congo", "sahrawi arab democratic republic": "W. Sahara", "laos": "Laos",
             "united kingdom": "United Kingdom"}
# Base-map polygons drawn with the country they belong to under United Nations practice.
PART_OF = {"Somaliland": "Somalia", "N. Cyprus": "Cyprus", "Taiwan": "China"}
# Longitude below which a ring is moved east by 360 degrees, so that a region spanning the 180th meridian stays in one piece.
GEO_CUT = {"ESCAP": -30, "ECE": -150}
# Members left out when fitting the frame: shaded where the frame shows them, but the frame is not stretched to include them
# (ESCAP: members outside the region; ECE: North America, so that Europe stays legible). FRAME_LON keeps only the parts of
# the members' outlines within a longitude band when fitting the frame (ECE: the Russian Federation west of 90 degrees East).
FRAME_OUT = {"ESCAP": {"France", "Netherlands (Kingdom of the)", "United Kingdom", "United States of America"},
             "ECE": {"Canada", "United States of America"}}
FRAME_LON = {"ECE": (-30, 90)}
MAP_BINS = [(0, 0, "No example", "#f4f7fc"), (1, 2, "1–2", "#c8d9f1"), (3, 5, "3–5", "#8fb3e3"), (6, 10, "6–10", "#4f82cc"),
            (11, 10 ** 6, "11 or more", "#1d3f86")]
MAP_MEMBER, MAP_OTHER, MAP_LINE, PIN = "#a9c6ec", "#e4e7ec", "#ffffff", "#e15b62"
_WORLD = []


def _world():
    if not _WORLD:
        _WORLD.append(load_world())
    return _WORLD[0]


def _area(pts):
    return sum(x1 * y2 - x2 * y1 for (x1, y1), (x2, y2) in zip(pts, pts[1:] + pts[:1])) / 2


def _prep(rg, cut):
    if max(abs(rg[i][0] - rg[i - 1][0]) for i in range(1, len(rg))) > 180:   # ring crossing the 180th meridian
        rg = [(x + 360 if x < 0 else x, y) for x, y in rg]
    if sum(x for x, _ in rg) / len(rg) < cut:
        rg = [(x + 360, y) for x, y in rg]
    return rg


def region_geo(code, members):
    world = _world()
    names = {k.lower(): k for k in world}
    cut = GEO_CUT.get(code, -180)
    mk = {}
    for c in members:
        k = c.replace("*", "").strip().lower()
        mk[c] = GEO_ALIAS.get(k) or ALIAS.get(k) or names.get(k)
    pts = {c: POINTS[c.lower()] for c in members if mk[c] not in world and c.lower() in POINTS}
    xs, ys, nomap = [], [], []
    for c in members:
        if mk[c] in world:
            big = max((_prep(pl[0], cut) for pl in world[mk[c]]), key=lambda r: abs(_area(r)))
            lo, hi = FRAME_LON.get(code, (-999, 999))
            if c not in FRAME_OUT.get(code, ()):
                xs += [x for x, _ in big if lo <= x <= hi]; ys += [y for x, y in big if lo <= x <= hi]
        elif c in pts:
            x, y = pts[c]
            if c not in FRAME_OUT.get(code, ()):
                xs.append(x + 360 if x < cut else x); ys.append(y)
        else:
            nomap.append(c)
    if nomap:
        qa("profiles", f"{code}: no map shape or point for {', '.join(nomap)}")
    return dict(world=world, cut=cut, mk=mk, pts=pts, lon=(min(xs), max(xs)), lat=(min(ys), max(ys)))


def map_frame(geo, W, hw):
    """Fit the projection to the members' bounds; pad, then widen or heighten to keep the height/width ratio within hw."""
    X0, X1 = math.radians(geo["lon"][0]), math.radians(geo["lon"][1])
    Y0, Y1 = proj(0, geo["lat"][0])[1], proj(0, geo["lat"][1])[1]
    px, py = 0.04 * (X1 - X0) + 0.01 * (Y1 - Y0), 0.04 * (Y1 - Y0) + 0.01 * (X1 - X0)
    X0, X1, Y0, Y1 = X0 - px, X1 + px, Y0 - py, Y1 + py
    r = (Y1 - Y0) / (X1 - X0)
    if r > hw[1]:
        d = ((Y1 - Y0) / hw[1] - (X1 - X0)) / 2; X0, X1 = X0 - d, X1 + d
    elif r < hw[0]:
        d = ((X1 - X0) * hw[0] - (Y1 - Y0)) / 2; Y0, Y1 = Y0 - d, Y1 + d
    s = W / (X1 - X0)
    return dict(W=W, H=(Y1 - Y0) * s, P=lambda lon, lat: ((math.radians(lon) - X0) * s, (Y1 - proj(0, lat)[1]) * s))


def svg_region_map(geo, fr, fills, uid, rings=(), labels=None):
    """fills: {member: colour} (members not in fills are drawn in MAP_MEMBER); non-members pale grey.
    rings: members marked with a ring; labels: {member: count} drawn as numbered circles, pushed apart where they overlap."""
    world, cut, P, W, H = geo["world"], geo["cut"], fr["P"], fr["W"], fr["H"]
    w2m = {k: c for c, k in geo["mk"].items() if k in world}
    for part, parent in PART_OF.items():
        if parent in w2m:
            w2m[part] = w2m[parent]
    o = [f'<svg viewBox="0 0 {W:.1f} {H:.1f}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>',
         f'<defs><clipPath id="rc{uid}"><rect width="{W:.1f}" height="{H:.1f}"/></clipPath></defs>',
         f'<rect width="{W:.1f}" height="{H:.1f}" fill="#fbfcfe"/><g clip-path="url(#rc{uid})">']
    cen, tiny = {}, []
    for nm, polys in world.items():
        if nm in ("Antarctica", "Fr. S. Antarctic Lands"):
            continue
        mem = w2m.get(nm)
        d, best, tot = [], (0, None), 0
        for poly in polys:
            for ri, rg in enumerate(poly):
                pts = [P(lon, lat) for lon, lat in _prep(rg, cut)]
                xs_, ys_ = [p[0] for p in pts], [p[1] for p in pts]
                if not (max(xs_) < -2 or min(xs_) > W + 2 or max(ys_) < -2 or min(ys_) > H + 2):
                    d.append("M" + "L".join(f"{x:.2f},{y:.2f}" for x, y in pts) + "Z")
                if ri == 0 and mem:
                    a = _area(pts); tot += abs(a)
                    if abs(a) > best[0] and a:
                        cx = sum((x1 + x2) * (x1 * y2 - x2 * y1) for (x1, y1), (x2, y2) in zip(pts, pts[1:] + pts[:1])) / (6 * a)
                        cy = sum((y1 + y2) * (x1 * y2 - x2 * y1) for (x1, y1), (x2, y2) in zip(pts, pts[1:] + pts[:1])) / (6 * a)
                        best = (abs(a), (cx, cy))
        if mem and best[1] and nm not in PART_OF:
            cen[mem] = best[1]
        if not d:
            continue
        col = fills.get(mem, MAP_MEMBER) if mem else MAP_OTHER
        o.append(f'<path d="{"".join(d)}" fill="{col}" stroke="{MAP_LINE}" stroke-width="0.14" stroke-linejoin="round"/>')
        if mem and best[1] and nm not in PART_OF:
            if tot < 1.6:   # too small to see at this scale: add a dot
                tiny.append(mem)
    for c, (lon, lat) in geo["pts"].items():
        cen[c] = P(lon + 360 if lon < cut else lon, lat)
        tiny.append(c)
    for c in tiny:
        x, y = cen[c]
        if not (0 <= x <= W and 0 <= y <= H):
            continue
        o.append(f'<circle cx="{x:.2f}" cy="{y:.2f}" r="0.75" fill="{fills.get(c, MAP_MEMBER)}" stroke="#53627f" stroke-width="0.16"/>')
    inside = lambda c: c in cen and 0 <= cen[c][0] <= W and 0 <= cen[c][1] <= H
    OFFMAP.clear(); OFFMAP.extend(c for c in w2m.values() if c in cen and not inside(c))
    for c in [c for c in rings if inside(c)]:
        if c in cen:
            x, y = cen[c]
            o.append(f'<circle cx="{x:.2f}" cy="{y:.2f}" r="2.05" fill="none" stroke="{I_DARK}" stroke-width="0.5"/>')
    if labels:
        R = 1.45
        pos = {c: list(cen[c]) for c in labels if inside(c)}
        for _ in range(120):   # push overlapping circles apart
            moved = False
            ks = list(pos)
            for i in range(len(ks)):
                for j in range(i + 1, len(ks)):
                    a, b = pos[ks[i]], pos[ks[j]]
                    dx, dy = b[0] - a[0], b[1] - a[1]
                    dd = math.hypot(dx, dy)
                    if dd < 2 * R + 0.25:
                        if dd < 1e-6:
                            dx, dy, dd = 1.0, 0.3, 1.04
                        push = (2 * R + 0.25 - dd) / 2 + 0.02
                        a[0] -= dx / dd * push; a[1] -= dy / dd * push; b[0] += dx / dd * push; b[1] += dy / dd * push
                        moved = True
            for p in pos.values():
                p[0] = min(max(p[0], R + 0.3), W - R - 0.3); p[1] = min(max(p[1], R + 0.3), H - R - 0.3)
            if not moved:
                break
        for c, (x, y) in pos.items():
            x0, y0 = cen[c]
            if math.hypot(x - x0, y - y0) > 0.9:
                o.append(f'<line x1="{x0:.2f}" y1="{y0:.2f}" x2="{x:.2f}" y2="{y:.2f}" stroke="{PIN}" stroke-width="0.22"/>'
                         f'<circle cx="{x0:.2f}" cy="{y0:.2f}" r="0.35" fill="{PIN}"/>')
        for c, (x, y) in pos.items():
            o.append(f'<circle cx="{x:.2f}" cy="{y:.2f}" r="{R}" fill="{PIN}" stroke="#fff" stroke-width="0.25"/>'
                     f'<text x="{x:.2f}" y="{y + 0.72:.2f}" font-size="2.05" font-weight="700" fill="#fff" text-anchor="middle">{labels[c]}</text>')
        miss = [c for c in labels if c not in cen]
        if miss:
            qa("profiles", f"2026 count not placed on the map for {', '.join(miss)}")
    o.append(f'</g><rect x="0.1" y="0.1" width="{W - 0.2:.1f}" height="{H - 0.2:.1f}" fill="none" stroke="#d9dee7" stroke-width="0.2"/></svg>')
    return "".join(o)


OFFMAP = []

# Zoom insets on the examples map where small members crowd together (request 1 Dec 2026):
# code: (inset title, (lon min, lon max), (lat min, lat max), corner of the main map it sits in, inset width in map units)
INSETS = {"ESCWA": ("Levant", (32.6, 39.6), (29.0, 37.6), "bl", 19.0),
          "ECLAC": ("Caribbean", (-86.0, -59.0), (9.5, 24.5), "bl", 34.0)}


def add_inset(code, geo, fr, svg, fills, uid, rings=(), labels=None):
    """Draw INSETS[code] as a zoomed map in a corner of the examples map, with a box on the main map showing its area."""
    if code not in INSETS:
        return svg
    title, lon, lat, corner, wi = INSETS[code]
    g2 = dict(geo, lon=lon, lat=lat)
    keep = list(OFFMAP)
    f2 = map_frame(g2, wi, (0, 99))
    f2 = map_frame(g2, wi, (f2["H"] / wi, f2["H"] / wi))
    inner = svg_region_map(g2, f2, fills, uid + "i", rings=rings, labels=labels)
    OFFMAP.clear(); OFFMAP.extend(keep)
    W, H, P = fr["W"], fr["H"], fr["P"]
    hi = f2["H"]; m = 1.2; th = 3.2
    x = m if corner in ("bl", "tl") else W - wi - m
    y = H - hi - m if corner in ("bl", "br") else m + th
    (x0, y0), (x1, y1) = P(lon[0], lat[1]), P(lon[1], lat[0])
    box = (f'<rect x="{x0:.2f}" y="{y0:.2f}" width="{x1 - x0:.2f}" height="{y1 - y0:.2f}" fill="none" stroke="#53627f" stroke-width="0.3" stroke-dasharray="0.8,0.5"/>')
    inner = inner.replace("<svg ", f'<svg x="{x:.2f}" y="{y:.2f}" width="{wi:.2f}" height="{hi:.2f}" ', 1).replace(' width="100%"', "", 1)
    lab = (f'<rect x="{x:.2f}" y="{y - th:.2f}" width="{wi:.2f}" height="{th:.2f}" fill="#fff"/>'
           f'<text x="{x + 0.8:.2f}" y="{y - 0.9:.2f}" font-size="2.2" font-weight="700" fill="#53627f">{esc(title)} (enlarged)</text>')
    frame = f'<rect x="{x - 0.15:.2f}" y="{y - th - 0.15:.2f}" width="{wi + 0.3:.2f}" height="{hi + th + 0.3:.2f}" fill="#fff" stroke="#53627f" stroke-width="0.35"/>'
    k = svg.rfind("</svg>")
    return svg[:k] + box + frame + lab + inner + svg[k:]


def _bin(v):
    return next(b for b in MAP_BINS if b[0] <= v <= b[1])


# ---- figures --------------------------------------------------------------------------------------------------------------
PHASES = [("1", "Design or planning"), ("2", "Implementation"), ("3", "Completed"), ("4", "Ongoing or recurring")]
POPS = [("A", "Refugees"), ("B", "IDPs"), ("C", "Stateless persons"), ("H", "Host communities"), ("X", "Other")]
POP_TXT = {"A": "refugees", "B": "IDPs", "C": "stateless persons", "H": "host communities", "X": "other groups"}
USE_LAB = {"A": "Strategy, plan or policy", "B": "Law or regulation", "C": "Budget or funding decisions",
           "D": "International reporting", "E": "Response plan or programme", "X": "Other official purpose"}
FIN_LAB = {"A": "Government budget", "B": "Organization's own budget", "C": "International donor",
           "D": "Private, NGO or foundation", "E": "In-kind contributions", "X": "Other"}
CHAL = [("A", "Non-response bias"), ("B", "Sampling errors"), ("C", "Identification of populations"), ("D", "Data confidentiality and privacy"),
        ("E", "Resource constraints"), ("F", "Political issues"), ("G", "Safety concerns"), ("H", "Timeliness and data quality"),
        ("I", "Limited technical capacity"), ("J", "Lack of accessible guidance"), ("K", "No suitable sampling frame"), ("X", "Other")]
SRC_TXT = {"Survey": "surveys", "Census": "censuses", "Administrative data": "administrative data", "Data integration": "data integration",
           "Non-traditional": "non-traditional sources", "Tools and Other": "tools and other sources", "Not reported": "no reported source"}
# Short English names for the examples cited in the text (keyed by the start of PRO02A, lower case). An example the
# selection picks that is not listed here is cited by its own title, trimmed, and flagged in the QA log.
EN_TITLES = {
    "durable solutions progress survey": "phase 2 of the Durable Solutions Progress Survey",
    "enquête nationale trimestrielle sur l'emploi": "the quarterly National Employment Survey",
    "general population and housing census 2026": "the 2026 General Population and Housing Census",
    "living conditions survey among persons with an immigrant background": "the Living Conditions Survey among Persons with an Immigrant Background",
    "press release for world refugee day": "a World Refugee Day press release on refugees and displaced persons",
    "analysis of data collected in the 2025 survey on the health of refugees": "an analysis of the 2025 Survey on the Health of Refugees from Ukraine",
    "disaster related statistics": "disaster-related statistics",
    "2024 population census of georgia": "the 2024 Population Census",
    "laos pdr 2025 census": "the 2025 Population Census",
    "integrated socioeconomic survey of refugees in ethiopia": "the Integrated Socioeconomic Survey of Refugees",
    "planned forced displacement survey": "a planned forced displacement survey",
    "incorporación de preguntas para la identificación de personas refugiadas": "questions identifying refugees and other forcibly displaced persons in the Continuous Household Survey",
    "the resuslts for the 2025 intercensus": "the 2025 Intercensal Survey, with a first direct question on internal displacement",
    "estimación de personas extranjeras": "estimates of the foreign population",
}


def _ans(r, cols):
    return any(str(r.get(c, "")).strip() not in ("", "NA") for c in cols)


def _ex_name(r):
    t = re.sub(r"\s+", " ", (r.get("PRO02A") or "").strip())
    for k, v in EN_TITLES.items():
        if t.lower().startswith(k):
            return v
    qa("profiles", f"no short English title for the example cited for {_cty(r)}: {t[:80]}")
    return "“" + _trim(t, 60) + "”"


def profile_figures(members, rows_all, F, L):
    from collections import Counter
    ms = set(members)
    rs = [r for r in rows_all if _cty(r) in ms]
    yr = lambda r: str(r.get("year", "")).strip()
    r26 = [r for r in rs if yr(r) == str(L)]
    n = len(r26)
    f = dict(n=n, cl=sum(1 for r in r26 if _lead(r) == "country"), use=sum(1 for r in r26 if _is1(r, "PRO09")),
             n_prev=sum(1 for r in rs if yr(r) == str(L - 1)),
             any_c=sorted({_cty(r) for r in rs}), rec_c=sorted({_cty(r) for r in rs if _lead(r) == "country" and _is1(r, "PRO09")}),
             c26=sorted({_cty(r) for r in r26}),
             trend=[(y, sum(1 for r in rs if yr(r) == str(y)), sum(1 for r in rs if yr(r) == str(y) and _lead(r) == "country")) for y in range(F, L + 1)])
    f["cnt_all"] = Counter(_cty(r) for r in rs)
    f["cnt26"] = Counter(_cty(r) for r in r26)
    # charts: (title, base, [(label, count)], note)
    ch = {}
    ch["lead"] = (n, [("Country-led", f["cl"]), ("Institution-led", sum(1 for r in r26 if _lead(r) == "institution")),
                      ("CSO-led or other", sum(1 for r in r26 if _lead(r) == "cso"))])
    p9 = [r for r in r26 if str(r.get("PRO09", "")).strip() not in ("", "NA")]
    ch["use"] = (len(p9), [("Yes", f["use"]), ("No", sum(1 for r in p9 if str(r["PRO09"]).strip() in ("2", "2.0"))),
                           ("Don't know", sum(1 for r in p9 if str(r["PRO09"]).strip() in ("8", "8.0")))])
    rc = Counter(_rec_cat(r) for r in r26 if _is1(r, "PRO09"))
    f["recs"] = [(k, rc.get(k, 0)) for k, _ in REC_CATS]
    ch["which"] = (f["use"], [(lab_, rc.get(k, 0)) for k, lab_ in REC_CATS] + ([("Set not identified", rc["Undetermined"])] if rc.get("Undetermined") else []))
    sc = Counter(_src_name(r) for r in r26)
    ch["src"] = (n, [(k, sc.get(k, 0)) for k in SRC_ORDER if k != "Not reported" or sc.get(k)])
    pr = [r for r in r26 if _ans(r, [f"PRO07.{k}" for k, _ in POPS])]
    ch["pop"] = (len(pr), [(lab_, sum(1 for r in pr if _is1(r, f"PRO07.{k}"))) for k, lab_ in POPS])
    ph = [r for r in r26 if str(r.get("PRO06", "")).strip() not in ("", "NA")]
    oth = sum(1 for r in ph if str(r["PRO06"]).strip().split(".")[0] not in [k for k, _ in PHASES])
    ch["phase"] = (len(ph), [(lab_, sum(1 for r in ph if str(r["PRO06"]).strip().split(".")[0] == k)) for k, lab_ in PHASES]
                   + ([("Other or don't know", oth)] if oth else []))
    ur = [r for r in r26 if _ans(r, [f"PRO14B_use.{k}" for k in "ABCDEXYZ"])]
    uc = sorted([(USE_LAB[k], sum(1 for r in ur if _is1(r, f"PRO14B_use.{k}"))) for k, _ in USES], key=lambda x: -x[1])
    ch["uses"] = (len(ur), [("At least one official use", sum(1 for r in ur if _used(r, "PRO14B_use")))] + [x for x in uc if x[1]][:4])
    p17 = [r for r in r26 if str(r.get("PRO17", "")).strip() not in ("", "NA")]
    sup = [r for r in r26 if _ans(r, ["PRO18_any_tech", "PRO18_any_fin"])]
    ch["part"] = (len(p17), [("Partners involved", sum(1 for r in p17 if _is1(r, "PRO17")))])
    ch["support"] = (len(sup), [("Technical support", sum(1 for r in sup if _is1(r, "PRO18_any_tech"))),
                                ("Financial support", sum(1 for r in sup if _is1(r, "PRO18_any_fin")))])
    fr_ = [r for r in r26 if _ans(r, [f"PRO16A.{k}" for k in "ABCDEXZ"])]
    ch["fin"] = (len(fr_), sorted([(FIN_LAB[k], sum(1 for r in fr_ if _is1(r, f"PRO16A.{k}"))) for k, _ in FIN], key=lambda x: -x[1]))
    p19 = [r for r in r26 if str(r.get("PRO19", "")).strip().split(".")[0] in ("1", "2", "8")]
    ch["chal_any"] = (len(p19), [("Yes", sum(1 for r in p19 if str(r["PRO19"]).strip().split(".")[0] == "1")),
                                 ("No", sum(1 for r in p19 if str(r["PRO19"]).strip().split(".")[0] == "2")),
                                 ("Don't know", sum(1 for r in p19 if str(r["PRO19"]).strip().split(".")[0] == "8"))])
    c20 = [r for r in r26 if _is1(r, "PRO19") and _ans(r, [f"PRO20.{k}" for k, _ in CHAL])]
    cc = sorted([(lab_, sum(1 for r in c20 if _is1(r, f"PRO20.{k}"))) for k, lab_ in CHAL], key=lambda x: -x[1])
    ch["chal"] = (len(c20), [x for x in cc if x[1]][:3])
    f["ch"] = ch
    # examples cited in the text: country-led examples using the Recommendations first, one per country, surveys and censuses first
    pool = sorted(r26, key=lambda r: (_lead(r) != "country", not _is1(r, "PRO09"), SRC_ORDER.index(_src_name(r)), -f["cnt26"][_cty(r)], _cty(r)))
    cite, seen = [], set()
    for r in pool:
        if _cty(r) in seen or not (r.get("PRO02A") or "").strip():
            continue
        cite.append(r); seen.add(_cty(r))
        if len(cite) == 3:
            break
    f["cite"] = cite
    return f


def profile_text(f, short, nm, F, L):
    """Four or five drafted sentences, 2025 style, number rules applied by fin()."""
    ch, s = f["ch"], []
    if not f["n"]:
        s.append(f"No examples were reported in {L} for the {N(nm)} member countries of {short}")
        s.append(f"From {F} to {L}, {N(len(f['any_c']))} member countries reported at least one GAIN example, and {N(len(f['rec_c']))} "
                 f"used the Recommendations in at least one country-led example")
        return [fin(x) for x in s]
    s.append(f"In {L}, {N(f['n'])} examples were reported for the {N(nm)} member countries of {short}, {N(f['cl'])} of them country-led"
             + (f", compared with {N(f['n_prev'])} examples in {L - 1}" if f["n_prev"] != f["n"] else f", the same number as in {L - 1}"))
    top = max(f["recs"], key=lambda x: x[1])
    s.append(f"Of these examples, {N(f['use'])} ({pc(f['use'], f['n'])}) used {REC1}"
             + (f", most often {REC_TXT[top[0]]} ({N(top[1])})" if f["use"] and top[1] else ""))
    src = [(SRC_TXT[a], b) for a, b in ch["src"][1] if a not in ("Not reported",)]
    pb, pops = ch["pop"]
    real = [(l, v) for l, v in pops if l != "Other"]
    tv = max((v for _, v in real), default=0)
    tops = [POP_TXT[[k for k, l2 in POPS if l2 == l][0]] for l, v in real if v == tv and tv]
    try:
        x = lead(src, "the most common main data source", "the most common main data sources", k=2)
    except ValueError:
        x = "No main data source was reported"
    if tops and pb:
        x += (f", and {tops[0]} were the population group covered most often" if len(tops) == 1 else
              f", and {join(tops)} were the population groups covered most often") \
            + f", in {N(tv)} of {N(pb)} examples ({pc(tv, pb)}){' each' if len(tops) > 1 else ''}"
    s.append(x)
    pbase, ((_, wp),) = ch["part"]
    ub, uses = ch["uses"]
    y = f"Partners were involved in {of(wp, pbase, 'examples')}" if pbase else ""
    if ub:
        y += (", and the results of " if y else "The results of ") + f"{of(uses[0][1], ub, 'examples' + (' with an answer' if ub != f['n'] else ''))} " \
             "were used, or are planned to be used, for at least one official purpose"
    if y:
        s.append(y)
    if f["cite"]:
        kind = "Country-led examples" if all(_lead(r) == "country" for r in f["cite"]) else "Examples"
        s.append(f"{kind} reported in {L} include " + join([f"{_ex_name(r)} ({_cty(r)})" for r in f["cite"]]))
    return [fin(x) for x in s]


def svg_minibars(items, base, W=56.0, lw=25.5):
    """Horizontal bars as a share of base (0-100 per cent), each labelled 'count (per cent)'; sizes in mm."""
    fs, lh = 1.95, 2.2
    rows_, y = [], 0.4
    for lab_, v in items:
        ls = wrapw(lab_, 25)[:2]
        h = max(3.1, len(ls) * lh + 0.9)
        rows_.append((ls, v, y, h)); y += h
    H = y + 0.3
    x0, x1 = lw + 1.0, W - 10.5
    o = [f'<svg viewBox="0 0 {W} {H:.2f}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>']
    for ls, v, y, h in rows_:
        yc = y + h / 2
        for li, line in enumerate(ls):
            o.append(f'<text x="{lw}" y="{yc + 0.75 + (li - (len(ls) - 1) / 2) * lh:.2f}" font-size="{fs}" fill="#4b5468" text-anchor="end">{esc(line)}</text>')
        xv = x0 + (x1 - x0) * (v / base if base else 0)
        o.append(f'<rect x="{x0}" y="{yc - 0.75:.2f}" width="{x1 - x0:.2f}" height="1.5" rx="0.75" fill="#eef1f6"/>')
        if v:
            o.append(f'<rect x="{x0}" y="{yc - 0.75:.2f}" width="{max(xv - x0, 0.3):.2f}" height="1.5" rx="0.75" fill="{C_LIGHT}"/>'
                     f'<circle cx="{xv:.2f}" cy="{yc:.2f}" r="1.05" fill="{C_DARK}" fill-opacity="0.35"/><circle cx="{xv:.2f}" cy="{yc:.2f}" r="0.45" fill="{C_DARK}"/>')
        pct = f"{int(100 * v / base + 0.5)}%" if base else "–"
        o.append(f'<text x="{xv + 1.6:.2f}" y="{yc + 0.75:.2f}" font-size="{fs}" fill="{C_DARK}"><tspan font-weight="700">{v}</tspan> ({pct})</text>')
    o.append("</svg>")
    return "".join(o)


def _mini_in(title, base, items, basenote, L, multi=False, sub=""):
    head = (f'<h3>{esc(title)}</h3>' if title else '<div class="pfsub"></div>') + \
        f'<div class="pfn">{"<b>" + esc(sub) + ":</b> " if sub else ""}n = {base}{" · " + esc(basenote) if basenote else ""}{" · several answers possible" if multi else ""}</div>'
    if base < 3:
        DROPPED.append(sub or title)
        return f'{head}<div class="pfnone">Too few examples to show</div>'
    if not items:
        return f'{head}<div class="pfnone">None reported</div>'
    return head + svg_minibars(items, base)


def _mini(*a, **k):
    return f'<div class="pfc">{_mini_in(*a, **k)}</div>'


def _cell(*blocks):
    return '<div class="pfc">' + "".join(_mini_in(*b[:5], **b[5]) if len(b) > 5 else _mini_in(*b) for b in blocks) + "</div>"


DROPPED = []


# Profile visuals (1 Dec 2026, Filip: apply to all profiles): tracker-style dot rows and the Annual Report ring chart
CSO_COL = "#f2b36b"
def svg_dots(rows_, cats, W=128, per=None, d=3.4):
    """One dot per example (tracker style): filled blue country-led, teal institution-led, amber CSO/other;
    a hollow dot = not using the Recommendations. cats: [(label, predicate)]."""
    per = per or 16
    lead_col = {"country": C_DARK, "institution": I_DARK, "cso": I_DARK}   # 2 Dec 2026: CSO-led counted as institution-led
    lines = []
    for lab_, pred in cats:
        ex = [r for r in rows_ if pred(r)]
        ex.sort(key=lambda r: ({"country": 0, "institution": 1, "cso": 1}.get(_lead(r), 3), not _is1(r, "PRO09")))
        lines.append((lab_, ex))
    lw, gap = 50, 0.5
    per = per if d == 3.4 else int((W - lw - 8) / (d + gap))
    nrows = sum(max(1, math.ceil(len(ex) / per)) for _, ex in lines)
    H = nrows * (d + gap) + len(lines) * 2.2 + 4
    o = [f'<svg viewBox="0 0 {W} {H:.1f}" width="100%" xmlns="http://www.w3.org/2000/svg" {FONT}>']
    y = 3
    for lab_, ex in lines:
        o.append(f'<text x="{lw - 2}" y="{y + d - 0.6:.1f}" font-size="4.6" fill="#333" text-anchor="end">{esc(lab_)}</text>')
        for k, r in enumerate(ex):
            cx = lw + (k % per) * (d + gap) + d / 2
            cy = y + (k // per) * (d + gap) + d / 2
            col = lead_col.get(_lead(r), "#9aa3b2")
            if _is1(r, "PRO09"):
                o.append(f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{d / 2 - 0.15:.2f}" fill="{col}"/>')
            else:
                o.append(f'<circle cx="{cx:.2f}" cy="{cy:.2f}" r="{d / 2 - 0.45:.2f}" fill="#fff" stroke="{col}" stroke-width="0.6"/>')
        last = lw + min(len(ex), per) * (d + gap) + 1.2
        o.append(f'<text x="{last:.1f}" y="{y + d - 0.6:.1f}" font-size="4.6" font-weight="700" fill="#1d2c5b">{len(ex)}</text>')
        y += max(1, math.ceil(len(ex) / per)) * (d + gap) + 2.2
    o.append("</svg>")
    return "".join(o)


DOT_KEY = ('<div class="pflg dotkey" style="font-size:6pt;line-height:1.5"><span class="d" style="background:%s"></span>Country-led<span class="d" style="background:%s"></span>Institution-led (incl. CSO-led)'
           '<span class="d hol"></span>Not using the Recommendations</div>') % (C_DARK, I_DARK)


def donut_recs(r26):
    """Annual Report Figure 3: outer ring = which Recommendations, inner ring = lead of the examples using them."""
    use = [r for r in r26 if _is1(r, "PRO09")]
    cols = {"IRRS": ("IRRS", "#1d2c5b"), "IRIS": ("IRIS", "#0f4fae"), "IROSS": ("IROSS", "#5a7cf2"),
            "Mixed": ("Mixed", "#b9bec7"), "Undetermined": ("Undetermined*", "#9a9ea6")}
    from collections import Counter
    rc = Counter(_rec_cat(r) for r in use)
    outer = [(cols[k][0], rc.get(k, 0), cols[k][1]) for k in cols]
    lc = Counter("institution" if _lead(r) == "cso" else _lead(r) for r in use)   # 2 Dec 2026: CSO-led counted as institution-led
    inner = [("Country-led", lc.get("country", 0), "#ee6b6b"), ("Institution-led", lc.get("institution", 0), "#62c9cf")]
    svg, _ = svg_donut(outer, inner, W=300, H=152, compact=True)
    return svg, len(use)



def profile_page(code, name, short, grp, members, f, F, L, page, first):
    nm = len(members)
    sents = profile_text(f, short, nm, F, L)
    pct = f"{int(100 * f['use'] / f['n'] + 0.5)}%" if f["n"] else "–"
    tiles = [(N_fig(f["n"]), f"examples reported in {L}, of which {f['cl']} country-led"),
             (pct, f"of the {L} examples using the Recommendations ({f['use']} of {f['n']})"),
             (N_fig(len(f["any_c"])), f"member countries with any GAIN example, {F}–{L} (cumulative)"),
             (N_fig(len(f["rec_c"])), f"member countries using the Recommendations in a country-led example (cumulative)")]
    th = "".join(f'<div class="tile"><div class="big">{esc(a)}</div><div class="lbl">{esc(b)}</div></div>' for a, b in tiles)
    # maps: side by side, or stacked at full width when the region is very wide (ECE)
    geo = region_geo(code, members)
    nat = map_frame(geo, 100, (0, 99))
    wide = nat["H"] / nat["W"] < 0.42
    fr = map_frame(geo, 178.0, (0.2, 0.3)) if wide else map_frame(geo, 86.0, (0.55, 0.62))
    m1 = svg_region_map(geo, fr, {}, f"{code}1")
    fills = {c: _bin(f["cnt_all"].get(c, 0))[3] for c in members}
    m2 = svg_region_map(geo, fr, fills, f"{code}2", rings=f["rec_c"], labels=dict(f["cnt26"]))
    m2 = add_inset(code, geo, fr, m2, fills, f"{code}2", rings=f["rec_c"], labels=dict(f["cnt26"]))
    off = [c for c in OFFMAP if f["cnt_all"].get(c)]
    sw = lambda col, extra="": f'<i style="background:{col}{extra}"></i>'
    lg1 = (f'<div class="pflg">{sw(MAP_MEMBER)}Member country{sw(MAP_OTHER)}Not a member'
           f'<span class="dot"></span>Member too small to show</div>')
    lg2 = ('<div class="pflg"><b>Examples, ' + f'{F}–{L}:</b>' + "".join(sw(c, ";border:.15mm solid #c9d2e0" if a == 0 else "") + esc(l) for a, b, l, c in MAP_BINS)
           + f'<br><span class="pin">2</span>Examples reported in {L}<span class="ring"></span>Used the Recommendations, country-led</div>')
    maps = (f'<div class="pfmaps{" wide" if wide else ""}"><div><h3>Member countries</h3>{m1}{lg1}</div>'
            f'<div><h3>GAIN examples by member country, {F}–{L}</h3>{m2}{lg2}</div></div>')
    ch = f["ch"]
    trend, _ = svg_pills([(str(y), [(a, c, C_LIGHT, C_DARK)]) for y, a, c in f["trend"]],
                         [("All examples", C_DARK, "ring"), ("Country-led", C_DARK, "dot")], W=170, H=100)
    wa = lambda k: "examples with an answer" if ch[k][0] != f["n"] else ""
    ms = set(members)
    r26 = [r for r in G.get("all", []) if _cty(r) in ms and r.get("year") == str(L)]
    dn, nuse = donut_recs(r26)
    srcs = [(k, (lambda k: (lambda r: _src_name(r) == k))(k)) for k in SRC_ORDER if any(_src_name(r) == k for r in r26)]
    pops = [(lab_, (lambda k: (lambda r: _is1(r, f"PRO07.{k}")))(k)) for k, lab_ in POPS]
    cells = [f'<div class="pfc"><h3>Examples per year, {F}–{L}</h3><div class="pfn">all examples and country-led examples</div>{trend}</div>',
             f'<div class="pfc"><h3>Use of the Recommendations, {L}</h3><div class="pfn">{nuse} of {f["n"]} examples used them · outer ring: which ones; inner ring: who led</div>{dn}</div>',
             f'<div class="pfc"><h3>Main data source or tool, {L}</h3><div class="pfn">n = {f["n"]} · each dot is an example</div>{svg_dots(r26, srcs)}{DOT_KEY}</div>',
             f'<div class="pfc"><h3>Populations covered, {L}</h3><div class="pfn">n = {f["n"]} · each dot is an example; several answers possible</div>{svg_dots(r26, pops, d=2.5)}</div>',
             _mini("Phase of the example", *ch["phase"], wa("phase"), L),
             _mini("Uses of the results (top uses)", *ch["uses"], wa("uses"), L, multi=True),
             _cell(("Partnerships", *ch["part"], wa("part"), L),
                   ("", *ch["support"], "examples answering on support", L, dict(sub="Support from partners", multi=True))),
             _mini("Sources of financing", *ch["fin"], wa("fin"), L, multi=True),
             _cell(("Challenges faced", *ch["chal_any"], wa("chal_any"), L),
                   ("", *ch["chal"], "examples naming them", L, dict(sub="Main challenges (top 3)", multi=True)))]
    sec = '<div class="sech cond pfsech">Regional profiles</div>' if first else ""
    sub = f"{nm} member countries" + (f" ({grp})" if grp else "") + f" · GAIN {F}–{L}"
    out_ = FRAME_OUT.get(code)
    foot = [f"Members: {PROF_SRC.get(code, '')} Examples are counted for the country they were reported for; global and regional examples are not included. "
            "Country-led: led by the national statistical system. Mixed: more than one of the IRRS, IRIS and IROSS; *Undetermined: the set used could not be identified. "
            "Ring chart: examples using the Recommendations. Dot charts: one dot per example, coloured by lead; a hollow dot did not use the Recommendations. "
            f"Charts: examples reported in {L} (n); shares are of the base on each chart, all {L} examples unless stated. "
            "Tools and Other: strategy, guidance/toolkit, workshop/training and other. Support from partners: examples answering on the type of support. "
            "Top challenges: examples that faced challenges and named them. Charts with a base under three are not shown.",
            f"Maps: members shaded by GAIN examples {F}–{L} (all leads); circles: examples in {L}; dots: members too small to show."
            + (f" The {INSETS[code][0]} is enlarged in the corner of the examples map; the dashed box shows its area." if code in INSETS else "")
            + (" Members with examples outside the frame: " + "; ".join(f"{c}, " + (f"{f['cnt_all'][c]} example{'s' if f['cnt_all'][c] != 1 else ''} {F}–{L}" if f['cnt_all'].get(c) else "no example")
                                                  + (f" ({f['cnt26'][c]} in {L})" if f['cnt26'].get(c) else "")
                                                  + (", using the Recommendations in a country-led example" if c in f['rec_c'] else "")
                                                  for c in sorted(off)) + "." if off else "")
            + " The boundaries and names shown and the designations used on these maps do not imply official endorsement or acceptance by the United Nations. "
            f"Source: GAIN Survey, {F}–{L}."]
    inner = (f'<div class="bandwrap pfband">{waves()}{sec}<div class="pfkick">Regional profile</div><h2 class="ttl pfname">{esc(name)}</h2>'
             f'<div class="ref">{esc(sub)}</div><div class="pftext gen"><p class="key">{rich(" ".join(sents))}</p></div></div>'
             f'<div class="tiles">{th}</div>{maps}'
             f'<div class="pfgrid3">{"".join(cells)}</div>'
             f'<div class="foot">' + "".join(f"<p>{esc(x)}</p>" for x in foot) + "</div>")
    return sheet(inner, page=page, cls="prof", draft="Draft text: check before publication")


def N_fig(n):
    return f"{n:,}"


PROF_SRC = {"ESCWA": "the Arab States, as in the earlier Arab States profile (22 members of the League of Arab States; ESCWA's own list differs slightly).",
            "ECE": "the 56 member States of the United Nations Economic Commission for Europe.",
            "ESCAP": "the 53 member States of ESCAP, including those outside the region; associate members are not included.",
            "AU": "the 55 member states of the African Union.",
            "ECLAC": "the 33 Latin American and Caribbean member States of ECLAC; its members outside the region are not included."}


def build_profiles(F, L, first_page):
    """[(code, html)] one page per body, and a console report of the name matching."""
    p, mem = load_bodies()
    rows_all = G.get("all", [])
    data_c = {_cty(r) for r in rows_all if _cty(r)}
    out, rep_ = [], [f"Regional profiles (members from {p}):"]
    page = first_page
    for k, (code, name, short, grp) in enumerate([b for b in BODIES if b[0] in mem]):
        members = mem[code]
        f = profile_figures(members, rows_all, F, L)
        DROPPED.clear()
        out.append((code, profile_page(code, name, short, grp, members, f, F, L, page, k == 0)))
        dropped = list(DROPPED)
        page += 1
        um = sorted(set(members) - data_c)
        rep_.append(f"  {code}: {len(members)} members, {len(set(members) & data_c)} matched to GAIN examples (any year); "
                    f"{len(um)} with no GAIN example or a name not in the data: {', '.join(um)}")
        rep_.append(f"     headline: {f['n']} examples in {L} ({f['cl']} country-led), {f['use']} using the Recommendations; "
                    f"{len(f['any_c'])} member countries with any example {F}-{L}; {len(f['rec_c'])} using the Recommendations country-led")
        rep_.append(f"     charts not shown (base under 3): {', '.join(dropped) if dropped else 'none'}")
    extra = sorted(c for c in data_c if not any(c in m for m in mem.values()))
    rep_.append(f"  GAIN countries in no regional body: {', '.join(extra) if extra else 'none'}")
    for c in [c for c in mem if c not in [b[0] for b in BODIES]]:
        qa("profiles", f"body {c} in the CSV has no header name in BODIES and is left out")
    return out, rep_


# ============================================================================
# 9. CSS
# ============================================================================
PCSS = r"""
/* regional profiles (1 Dec 2026, v2: maps and mini-charts) */
.prof { padding-top: 13mm; }
.pfband { padding-bottom: 2.4mm; padding-top: 9mm; }
.pfkick { color: var(--teal); font-weight: 800; letter-spacing: .08em; font-size: 7.6pt; text-transform: uppercase; position: relative; }
.pfname { position: relative; }
.pfband .ref { margin-bottom: 1.4mm; position: relative; font-size: 9.6pt; }
.pftext .key { font-weight: 500; font-size: 8.3pt; line-height: 1.37; margin: 0; position: relative; }
.tiles { display: grid; grid-template-columns: repeat(4, 1fr); column-gap: 4mm; margin: 2mm 0 1.8mm; }
.tile { border-top: .8mm solid var(--teal); padding: 1.2mm 0 0; }
.tile .big { font-family: var(--cond); font-stretch: condensed; font-weight: 700; font-size: 17pt; color: var(--navy); line-height: 1; }
.tile .lbl { font-size: 6.7pt; line-height: 1.25; color: #2c3550; margin-top: .6mm; }
.pfmaps { display: grid; grid-template-columns: 86mm 86mm; column-gap: 6mm; }
.pfmaps.wide { grid-template-columns: 1fr; row-gap: 1.6mm; }
.pfmaps h3, .pfc h3 { font-size: 7.6pt; color: var(--navy); margin: 0 0 .6mm; font-weight: 800; line-height: 1.2; }
.pfmaps svg { display: block; }
.dotkey .d { display: inline-block; width: 2.2mm; height: 2.2mm; border-radius: 50%; margin: 0 1mm 0 2.5mm; vertical-align: -0.3mm; }
.dotkey .d:first-child { margin-left: 0; }
.dotkey .d.hol { background: #fff; border: .25mm solid #3d6cc0; }
.pflg { font-size: 6.2pt; color: #3c4358; line-height: 1.5; margin-top: .6mm; }
.pflg i { display: inline-block; width: 2.8mm; height: 2.2mm; border-radius: .4mm; margin: 0 .8mm 0 2mm; vertical-align: -.4mm; }
.pflg i:first-of-type { margin-left: 0; }
.pflg b { font-weight: 700; color: var(--navy); }
.pflg .dot { display: inline-block; width: 1.5mm; height: 1.5mm; border-radius: 50%; background: #a9c6ec; border: .16mm solid #53627f; margin: 0 .8mm 0 2.4mm; vertical-align: -.2mm; }
.pflg .pin { display: inline-block; width: 2.9mm; height: 2.9mm; line-height: 2.9mm; border-radius: 50%; background: #e15b62; color: #fff; font-size: 5.6pt; font-weight: 700; text-align: center; margin-right: .8mm; vertical-align: -.5mm; }
.pflg .ring { display: inline-block; width: 3.4mm; height: 3.4mm; border-radius: 50%; border: .5mm solid #4cc3c9; margin: 0 .8mm 0 2.4mm; vertical-align: -.8mm; box-sizing: border-box; }
.pfgrid3 { display: grid; grid-template-columns: repeat(3, 1fr); column-gap: 5mm; row-gap: 1.6mm; margin-top: 1.8mm; }
.pfc { border-top: .25mm solid #c9d2e0; padding-top: 1mm; }
.pfc svg { display: block; }
.pfn { font-size: 6pt; color: #6b7385; margin: 0 0 .5mm; }
.pfsub { height: 1.6mm; }
.pfsech { font-size: 14pt; margin: -4.4mm 0 .2mm; line-height: 1.1; }
.pfn b { color: var(--navy); font-weight: 800; font-size: 6.6pt; }
.pfnone { font-size: 7pt; color: #6b7385; font-style: italic; padding: .8mm 0; }
.prof .foot { font-size: 5.9pt; line-height: 1.3; margin-top: 2mm; }
.prof .foot p { margin: 0 0 .4mm; }
"""
CSS = r"""
@page { size: A4; margin: 0; }
:root { --navy:#1d2c5b; --teal:#62c9cf; --blue:#3b6fc0; --band:#f3f7fd; --pink:#f3cccc; --lblue:#dde8f8;
  --cond: "Bebas Neue", "Oswald", "DIN Condensed", "Arial Narrow", "Helvetica Neue Condensed Bold", "Avenir Next Condensed", sans-serif;
  --body: "Avenir Next", Avenir, "Helvetica Neue", Arial, sans-serif; }
* { box-sizing: border-box; }
html, body { margin: 0; padding: 0; }
body { background: #7b818b; font-family: var(--body); color: #1f2230; -webkit-print-color-adjust: exact; print-color-adjust: exact; }
.sheet { width: 210mm; height: 297mm; margin: 10mm auto; background: #fff; position: relative; overflow: hidden;
  padding: 16mm 16mm 20mm; box-shadow: 0 2px 12px rgba(0,0,0,.35); break-after: page; page-break-after: always; }
.sheet:last-child { break-after: auto; page-break-after: auto; }
.pno { position: absolute; bottom: 9mm; left: 0; right: 0; text-align: center; font-size: 8pt; font-weight: 700; color: #111; }
.pno span { color: var(--blue); font-weight: 400; margin-right: .6mm; }
.cond { font-family: var(--cond); font-stretch: condensed; font-weight: 700; text-transform: uppercase; letter-spacing: .06em; line-height: 1.02; }
svg.waves { position: absolute; top: 0; left: 0; width: 210mm; height: 34mm; }
svg.waves.bottom { top: auto; bottom: 0; width: 40mm; height: 24mm; }
/* table page */
.bandwrap { margin: -16mm -16mm 0; padding: 14mm 16mm 5mm; background: var(--band); position: relative; }
.bandwrap.nob { background: transparent; }
.sech { color: var(--blue); font-size: 21pt; margin: 0 0 6mm; position: relative; }
.sech .big { display: block; color: var(--navy); font-size: 38pt; margin-bottom: 1mm; }
.ttl { font-size: 12.4pt; line-height: 1.22; font-weight: 800; color: var(--navy); margin: 0; }
.ref { font-size: 10.4pt; color: var(--navy); margin: 0.6mm 0 5mm; }
.ph { color: #b4541f; font-size: 7.4pt; font-weight: 600; background: #fff3e6; border-radius: 1mm; padding: 0 1mm; white-space: nowrap; }
.txt2 { display: grid; grid-template-columns: 96mm 76mm; column-gap: 6mm; align-items: start; }
.txt1 { margin-left: 52mm; width: 126mm; }
.strip { margin-top: 4mm; }
.strip svg { display: block; width: 178mm; height: auto; }
.txt1m { display: grid; grid-template-columns: 46mm 126mm; column-gap: 6mm; align-items: start; }
.txt1m.r { grid-template-columns: 126mm 46mm; }
.txt1m .mini svg { display: block; width: 46mm; height: auto; margin-top: 1mm; }
.key { font-size: 9.6pt; line-height: 1.42; font-weight: 700; color: #111; margin: 0 0 3.2mm; }
.body p { font-size: 9pt; line-height: 1.45; margin: 0 0 2.6mm; color: #1f2230; }
.xref { color: #2f7d84; font-weight: 700; text-decoration: none; }
.chart { margin-top: 2mm; }
.xvis { margin-top: 4mm; }
.xvis h3 { font-size: 8.6pt; font-weight: 800; color: var(--navy); margin: 0 0 1.5mm; }
.xvis h4 { font-size: 7.4pt; font-weight: 700; color: #4b5468; margin: 0 0 0.5mm; }
.xvis .two { display: grid; grid-template-columns: 1fr 1fr; column-gap: 6mm; }
.xvis p { font-size: 8.6pt; line-height: 1.45; margin: 0; }
.xvis p.note { font-size: 6.6pt; line-height: 1.35; color: #5b6478; margin-top: 1mm; }
.tblock { margin-top: 6mm; }
.cont { font-size: 8pt; color: #6b7385; margin: 0 0 2mm; font-weight: 600; }
table.gt { width: 100%; border-collapse: collapse; table-layout: fixed; line-height: 1.22; }
table.gt th { background: var(--teal); color: var(--navy); font-weight: 700; padding: 1.6mm 1mm; vertical-align: bottom; text-align: left;
  overflow-wrap: normal; hyphens: manual; }
table.gt th.num { text-align: center; }
table.gt th.grp { text-align: center; border-bottom: 0.3mm solid #fff; border-left: 0.6mm solid #fff; }
table.gt td { padding: var(--pad) 1.2mm; border-bottom: 0.2mm solid #d9dee7; vertical-align: middle; }
table.gt td.lab { color: #1f2230; }
table.gt td.grp { border-right: 0; border-bottom: 0.3mm solid #8d96a8; }
table.gt tr.gend td { border-bottom: 0.3mm solid #8d96a8; }
table.gt tbody tr:last-child td { border-bottom: 0.3mm solid #8d96a8; }   /* 2 Dec 2026 (Filip): every table closes with the same rule, across all columns */
table.gt td.num { text-align: center; font-variant-numeric: tabular-nums; }
table.gt td.cur { background: var(--pink); }
table.gt td.tot { background: var(--lblue); }
table.gt td.cur2 { background: #fbeeee; }
table.gt td.txt { text-align: left; }
table.gt tr.trow td:not(.grp) { background: var(--blue); color: #fff; font-weight: 600; }
table.gt tr.trow td.cur:not(.grp) { background: #5f86cf; }
table.gt tr.sub td { background: #e4e6ea; color: #1f2230; font-weight: 700; }
.foot { font-size: 6.6pt; line-height: 1.35; color: #2c3550; margin-top: 2.4mm; }
.foot p { margin: 0 0 .6mm; }
/* cover */
.cover { padding: 0; background: var(--navy); }
.cover .photo { position: absolute; left: 0; right: 0; top: 0; height: 172mm;
  background: radial-gradient(ellipse at 30% 60%, #eef2f8 0%, #dfe6f1 45%, #cdd8ea 100%); }
.cover .photo::after { content: ""; position: absolute; inset: 0;
  background: repeating-linear-gradient(115deg, rgba(255,255,255,.18) 0 6mm, rgba(255,255,255,0) 6mm 14mm); }
.cover .phlabel { position: absolute; top: 110mm; left: 0; right: 0; text-align: center; font-size: 10pt; color: #8b97ad; letter-spacing: .1em; z-index: 2; }
.cover svg.waves { height: 55mm; z-index: 1; }
.cover .logo { position: absolute; top: 40mm; right: 17mm; width: 78mm; z-index: 2; }
.cover .title { position: absolute; left: 20mm; bottom: 26mm; color: #fff; font-size: 74pt; letter-spacing: .07em; line-height: 1.04; }
.cover .title .yr { color: var(--teal); }
.cover .ed { position: absolute; right: 20mm; bottom: 30mm; color: #fff; font-size: 9pt; font-style: italic; font-weight: 700; text-align: right; line-height: 1.3; }
.inside { padding: 0; }
.inside .top { position: absolute; left: 0; right: 0; top: 0; height: 172mm; background: var(--navy); }
.inside .note { position: absolute; left: 20mm; top: 190mm; width: 105mm; font-size: 9.4pt; line-height: 1.5; }
.inside .rule { width: 12mm; height: .9mm; background: var(--teal); margin: 0 0 5mm; }
.inside .lbl { color: var(--teal); font-weight: 800; letter-spacing: .08em; font-size: 8.4pt; }
/* text pages */
.pghead { position: relative; margin: 26mm -16mm 12mm; padding: 4mm 16mm 4mm; background: linear-gradient(90deg, var(--band) 0 125mm, transparent 125mm); }
.pghead h1 { margin: 0; color: var(--navy); font-size: 36pt; }
.pghead h2 { margin: 2mm 0 0; color: var(--blue); font-size: 20pt; }
.toc { margin: 50mm 7mm 0 13mm; width: auto; border-collapse: collapse; font-size: 10pt; }
.toc td { padding: 1.5mm 0; }
.toc tr.top td { font-weight: 800; color: var(--navy); border-bottom: .3mm solid #e1e8f5; padding: 3mm 0; }
.toc tr.top.first td { border-top: 0; }
.toc tr.lvl2 td.t { padding-left: 11mm; color: #111; font-weight: 500; }
.toc tr.lvl2 td { padding: 1mm 0; }
.toc tr.lvl2.last td { padding-bottom: 3mm; border-bottom: .3mm solid #e1e8f5; }
.toc td.pg { text-align: right; font-weight: 800; color: var(--navy); width: 15mm; }
.prose p { font-size: 9.7pt; line-height: 1.5; margin: 0 0 3.6mm; }
.prose p.bold { font-weight: 800; }
.intro .prose { width: 122mm; position: relative; z-index: 2; }
.intro .prose p { font-size: 8.9pt; line-height: 1.42; margin-bottom: 2.6mm; }
.intro .pghead { margin-top: 12mm; margin-bottom: 6mm; }
.intro .pghead h1 { font-size: 32pt; } .intro .pghead h2 { font-size: 18pt; }
.dash { position: absolute; right: 9mm; top: 222mm; width: 44mm; text-align: center; }
.dash .blob { position: absolute; right: -40mm; top: -25mm; width: 110mm; height: 110mm; border-radius: 50%; background: var(--band); z-index: 0; }
.dash a { position: relative; z-index: 1; display: block; border: .5mm solid #2c4d9a; border-radius: 3mm; background: #fff; padding: 2mm; text-decoration: none; }
.dash .cap { position: relative; z-index: 1; font-size: 7.4pt; font-style: italic; color: #3c4358; margin-top: 2.2mm; }
/* maps */
.mapnote { position: absolute; top: 22mm; right: 14mm; width: 108mm; font-size: 8pt; line-height: 1.45; color: #2c3550; }
.mapttl { position: absolute; top: 24mm; left: 16mm; color: var(--navy); font-size: 26pt; }
.mapbox { position: absolute; left: 0; right: 0; top: 64mm; }
.mapcap { position: absolute; left: 16mm; top: 172mm; color: var(--navy); }
.mapcap .m1 { font-size: 15pt; line-height: 1.05; }
.mapcap .m2 { font-family: var(--body); font-size: 8.6pt; color: #3c4358; margin-top: 1mm; text-transform: none; letter-spacing: 0; font-weight: 400; }
.mapcap .tot { color: var(--blue); font-size: 22pt; margin-top: 5mm; }
.mapkey { position: absolute; left: 16mm; right: 16mm; top: 206mm; font-size: 7pt; line-height: 1.38; column-count: 4; column-gap: 6mm; color: #2c3550; }
.mapkey b { color: var(--navy); font-weight: 600; }
.mapkey div { break-inside: avoid; }
.maplegend { position: absolute; right: 16mm; top: 176mm; font-size: 7pt; color: #3c4358; }
.maplegend i { display: inline-block; width: 3.2mm; height: 3.2mm; border-radius: .6mm; margin: 0 1mm 0 3mm; vertical-align: -0.6mm; }
/* annexes */
.annex h2 { color: var(--blue); font-size: 17pt; margin: 0 0 5mm; }
.annex h3 { font-size: 11pt; color: var(--navy); margin: 0 0 3mm; }
.annex .gl p { font-size: 9pt; line-height: 1.48; margin: 0 0 2.6mm; }
.annex .gl ul { margin: 0 0 3mm; padding-left: 6mm; font-size: 9pt; line-height: 1.48; }
.ack { column-count: 2; column-gap: 8mm; font-size: 8pt; line-height: 1.6; }
.rr { border-collapse: collapse; width: 100%; font-size: 8pt; margin-bottom: 4mm; }
.rr th { background: var(--teal); color: var(--navy); text-align: left; padding: 1.6mm 2mm; }
.rr td { border-bottom: .2mm solid #d9dee7; padding: 1.4mm 2mm; }
.err p { font-size: 8.4pt; line-height: 1.45; margin: 0 0 2mm; }
.back { padding: 0; }
.back .low { position: absolute; left: 0; right: 0; bottom: 0; height: 74mm; background: var(--navy); }
.back .logo { position: absolute; left: 22mm; bottom: 24mm; width: 74mm; }
.back .soft { position: absolute; left: 0; right: 0; top: 0; height: 223mm; background: linear-gradient(180deg, #e9f1fb, #f6f9fd); }
/* draft marks: screen only */
.dm { display: none; }
html.show-dm .dm { display: block; }
.dmtag { position: absolute; top: 5mm; right: 8mm; z-index: 5; font-size: 7pt; font-weight: 700; color: #9a3412; background: #ffedd5;
  border: .3mm solid #fdba74; border-radius: 1.2mm; padding: .6mm 2mm; }
html.show-dm .gen { outline: .35mm dashed #fdba74; outline-offset: 1mm; }
.toolbar { position: fixed; top: 10px; right: 10px; z-index: 99; background: #fff; border-radius: 6px; padding: 6px 10px;
  font: 13px var(--body); box-shadow: 0 2px 8px rgba(0,0,0,.3); }
.overflow-flag { outline: 3px solid #d00; }
@media print {
  body { background: #fff; }
  .sheet { margin: 0; box-shadow: none; }
  .toolbar, .dm { display: none !important; }
  html.show-dm .gen { outline: none; }
}
"""

CSS += PCSS

JS = r"""<script>
(function(){
  var cb=document.getElementById('dmtoggle');var root=document.documentElement;
  function apply(){root.classList.toggle('show-dm',cb.checked);}
  try{var s=localStorage.getItem('gain26-dm');if(s!==null)cb.checked=s==='1';}catch(e){}
  apply();cb.addEventListener('change',function(){apply();try{localStorage.setItem('gain26-dm',cb.checked?'1':'0');}catch(e){}});
  window.addEventListener('load',function(){document.querySelectorAll('.sheet.tp, .sheet.intro, .sheet.annex, .sheet.prof').forEach(function(s){
    var lim=s.getBoundingClientRect().bottom-(16*96/25.4);var last=null;
    s.querySelectorAll(':scope > :not(.pno):not(.dm)').forEach(function(e){last=e;});
    if(!last)return;var slack=(lim-last.getBoundingClientRect().bottom)*25.4/96;s.setAttribute('data-slack',slack.toFixed(1));
    if(slack<-0.3){s.classList.add('overflow-flag');s.setAttribute('data-overflow','1');}});});
})();
</script>"""


def link_js():
    """2 Dec 2026 (Filip: "bubbles of examples, an elegant connection between the 2026 table values and the 2026 values
    in the graphs"): on Tables 1.1 and 1.2 the 2026 cells that the figure shows become bubbles in the figure's colours,
    and a thin line runs from each 2026 mark in the figure down a channel at the left of the 2026 column into its bubble."""
    L = str(G["L"])
    # each link: [row path (regex on "sub-header | groups | row label"), cell ('cur' = first 2026 cell, 'curL' = last, or the
    # index of the number cell), figure element (data-k), colour, 'fill' or 'ring']
    A = r"^All examples \| "
    cfg = {"1.1": [(A + "Country-led examples using", "cur", f"{L}|0|u", C_DARK, "fill"), (A + "All country-led", "cur", f"{L}|0|o", C_DARK, "ring"),
                   (A + "All institution-led", "cur", f"{L}|1|o", I_DARK, "ring"), (A + "Institution-led examples using", "cur", f"{L}|1|u", I_DARK, "fill")],
           "1.2": [(A + "IRRS$", "cur", "o|IRRS", "#1d2c5b", "fill"), (A + "IRIS$", "cur", "o|IRIS", "#0f4fae", "fill"), (A + "IROSS$", "cur", "o|IROSS", "#5a7cf2", "fill"),
                   (A + "Mixed$", "cur", "o|Mixed", "#9aa1ad", "fill")]}
    # 4 Dec 2026 (Filip: "fit the other illustrations agreed to pages and connect them with tables in this or similar manner")
    cfg["1.5"] = [(rf"^Countries reporting in the year \| {g}$", "cur", f"r|{g}", SF.NAVY, "fill") for g in ("Africa", "Americas", "Asia and Oceania", "Europe", "Middle East")]
    cfg["1.6"] = [(rf"^Country-led examples using the Recommendations \| {g}$", "cur", f"r|{g}", SF.CR, "fill") for g in ("Africa", "Americas", "Asia and Oceania", "Europe", "Middle East")]
    cfg["2.2"] = [(r"^Country-led examples \| Using the Recommendations \| Refugees", "cur", "Country-led|apart", "#e07a77", "fill"),
                  (r"^Country-led examples \| Using the Recommendations \| National", "cur", "Country-led|together", "#d9534f", "fill"),
                  (r"^Institution-led examples \| Using the Recommendations \| Refugees", "cur", "Institution-led|apart", "#4fb0b5", "fill"),
                  (r"^Institution-led examples \| Using the Recommendations \| National", "cur", "Institution-led|together", "#2f969c", "fill")]
    cfg["2.3"] = [(rf"^By main data source or tool \| {w}", 6, "s|" + w.lower(), SF.NAVY, "fill") for w in ("Survey", "Census", "Administrative", "Data", "Tools")]
    sh = (("8", "2.7"), ("9", "2.8")) if LEGACY else (("7", "2.7"), ("8", "2.8"))   # Tables 2.7 and 2.8 are shown as 2.8 and 2.9
    cfg["2." + sh[0][0]] = [(rf"^Types of challenge faced \| (Lack of )?{w}", "curL", "c|" + w.split()[-1].lower(), SF.CR, "fill")
                            for w in ("clarity", "further guidance", "technical", "organizational", "training", "peer")]
    cfg["2." + sh[1][0]] = [(rf"by region \| With partnerships \| {g}$", "cur", f"p|{g}", SF.CR, "fill") for g in ("Africa", "Americas", "Asia and Oceania", "Europe", "Middle East")]
    cfg["4.2"] = [(rf"^Type of impact reported \| \w+ (\w+ )?{w}", "cur", "i|" + w, SF.IT, "fill") for w in ("general knowledge", "data collection", "training", "data integration", "effective dissemination")]
    cfg["4.2"] = [(c[0], c[1], "i|" + c[2][2:].split()[-1], c[3], c[4]) for c in cfg["4.2"]]
    cfg["5.2"] = [(A + "Linked", 0, "l|2024", SF.NAVY, "fill"), (A + "Linked", "cur", f"l|{L}", SF.NAVY, "fill")]
    return "<script>var GAIN_LINKS=" + json.dumps(cfg) + ";var GAIN_LSTYLE=\"" + os.environ.get("GAIN_LINK_STYLE", "ribbon") + "\";</script>" + LINK_JS


LINK_JS = r"""<style>
.bub{font-weight:700}
.bdot{display:inline-block;width:1.7mm;height:1.7mm;border-radius:50%;box-sizing:border-box;margin-right:1.1mm;vertical-align:.1mm}
td.num.cur.lk{text-align:right}
svg.links path,svg.links circle{mix-blend-mode:multiply}
section.lnk table.gt th{position:relative;z-index:5}
svg.links{position:absolute;left:0;top:0;pointer-events:none;z-index:4;overflow:visible}
</style><script>
(function(){
function draw(){
  var MM=96/25.4;
  document.querySelectorAll('svg.links').forEach(function(e){e.remove();});
  document.querySelectorAll('h2.ttl').forEach(function(h){
    var m=h.textContent.match(/^Table (\d+\.\d+):/); if(!m||!GAIN_LINKS[m[1]])return;
    var cfg=GAIN_LINKS[m[1]], sec=h.closest('section'), tb=sec.querySelector('table.gt');
    if(!tb)return;
    var items=[], lev=[], sub='';
    tb.querySelectorAll('tbody tr').forEach(function(tr){   // each row's path: sub-header | groups (rowspans) | label
      var tds=tr.children;
      if(tds.length===1&&tds[0].colSpan>1){sub=tds[0].textContent.trim();lev=[];return;}
      lev=lev.filter(function(l){return l.n>0;}); var labs=[];
      Array.prototype.forEach.call(tds,function(td){ if(!td.classList.contains('lab'))return; var t=td.textContent.trim(); if(td.classList.contains('grp'))lev.push({t:t,n:td.rowSpan||1}); else labs.push(t); });
      var path=[sub].concat(lev.map(function(l){return l.t;}),labs).filter(Boolean).join(' | ');
      var nums=tr.querySelectorAll('td.num'), curs=tr.querySelectorAll('td.num.cur');
      cfg.forEach(function(c){ if(items.some(function(i){return i.c===c;})||!new RegExp(c[0],'i').test(path))return;
        var cell=c[1]==='cur'?curs[0]:c[1]==='curL'?curs[curs.length-1]:nums[c[1]];
        if(cell&&sec.querySelector('[data-k="'+c[2]+'"]'))items.push({c:c,td:cell,v:parseFloat(cell.textContent)||0}); });
      lev.forEach(function(l){l.n--;});
    });
    if(!items.length)return;
    var vmax=Math.max.apply(null,items.map(function(i){return i.v;}))||1;
    items.forEach(function(it){
      // 3 Dec 2026 (Filip: "you can't see the numbers well"): the number stays full size; a soft tint of the figure's colour sits behind it
      var col=it.c[3], ring=it.c[4]==='ring';
      var rgb=col.match(/\w\w/g).map(function(x){return parseInt(x,16);}), lum=(.299*rgb[0]+.587*rgb[1]+.114*rgb[2])/255;
      var tint='rgba('+rgb.join(',')+',.16)', ink=lum>.55?'#4b5468':col;
      it.td.classList.add('lk'); it.td.style.textAlign='left'; it.td.style.paddingLeft=(1.3+items.length*.45).toFixed(2)+'mm';   // 4 Dec 2026 (Filip): dot and number at the left of the cell, next to where the ribbon comes in
      it.td.innerHTML='<span class="bdot" style="'+(ring?'background:#fff;border:.25mm solid '+col:'background:'+col)+'"></span><span class="bub" style="color:'+ink+'">'+it.v+'</span>';
    });
    var sr=sec.getBoundingClientRect(), svg=document.createElementNS('http://www.w3.org/2000/svg','svg');
    svg.setAttribute('class','links'); sec.classList.add('lnk'); svg.setAttribute('width',sr.width); svg.setAttribute('height',sr.height);
    var osvg=function(e){var s0=e.closest('svg'),p0;while(s0&&s0.parentElement&&(p0=s0.parentElement.closest('svg')))s0=p0;return s0;};
    var tr0=tb.getBoundingClientRect(), n=items.length, halo='', ink='';
    // labels beside a ring: each line leaves its label sideways into a lane clear of the other labels, then drops
    var els=items.map(function(it){return sec.querySelector('[data-k="'+it.c[2]+'"]');});
    var lanes={}; [1,-1].forEach(function(sd){
      var ls=els.filter(function(e){return e&&e.getAttribute('data-side')==String(sd);}).sort(function(a,b){return a.getBoundingClientRect().top-b.getBoundingClientRect().top;});
      var rc=function(e){return e.getAttribute('data-lane')==='svg'?osvg(e).getBoundingClientRect():e.getBoundingClientRect();};
      var edge=sd>0?Math.max.apply(null,ls.map(function(e){return rc(e).right;})):Math.min.apply(null,ls.map(function(e){return rc(e).left;}));
      var dt=ls.length&&ls[0].tagName.toLowerCase()==='circle';
      ls.forEach(function(e,j){lanes[e.getAttribute('data-k')]=edge+sd*((dt?.75:1.2)+(ls.length-1-j)*(dt?.4:.5))*MM;});
    });
    items.forEach(function(it,i){
      var el=els[i]; if(!el)return;
      var cr=osvg(el).getBoundingClientRect(), er=el.getBoundingClientRect(), b=it.td.querySelector('.bdot').getBoundingClientRect(), td=it.td.getBoundingClientRect();
      var cx=td.left-sr.left+(.7+(n-1-i)*.45)*MM, ry=b.top+b.height/2-sr.top, bx=b.left-sr.left-.2*MM, r=Math.min(2.6*MM,(bx-cx)*.9), dd, sx, sy;
      var yb=tr0.top-sr.top-2.2*MM-i*.5*MM;
      if(el.getAttribute('data-side')){
        var sd=+el.getAttribute('data-side'), lx=lanes[el.getAttribute('data-k')]-sr.left;
        var dot=el.tagName.toLowerCase()==='circle', gap=(dot?.15:.7)*MM;
        sx=(sd>0?er.right+gap:er.left-gap)-sr.left; sy=er.top+er.height*(dot?.5:.55)-sr.top;
        var ya=Math.min(Math.max(sy+3*MM,yb-6*MM),yb-1*MM), k=(yb-ya)*.55;   // 4 Dec 2026: drop in the lane, sweep across only just above the table, clear of the text
        dd='M'+sx+','+sy+' L'+(lx-sd*r)+','+sy+' Q'+lx+','+sy+' '+lx+','+(sy+r)+' L'+lx+','+ya+' C'+lx+','+(ya+k)+' '+cx+','+(yb-k)+' '+cx+','+yb;
      } else {
        sx=er.left+er.width/2-sr.left; sy=er.bottom+.3*MM-sr.top;   // straight down from under the label
        var ya=Math.min(Math.max(sy+1.5*MM,yb-6*MM),yb-1*MM), k=(yb-ya)*.55;
        dd='M'+sx+','+sy+' L'+sx+','+ya+' C'+sx+','+(ya+k)+' '+cx+','+(yb-k)+' '+cx+','+yb;
      }
      dd+=' L'+cx+','+(ry-r)+' Q'+cx+','+ry+' '+(cx+r)+','+ry+' L'+bx+','+ry;
      var dash=it.c[4]==='ring'?' stroke-dasharray="'+(.9*MM)+' '+(.6*MM)+'"':'';
      ink+='<path class="cnt" data-n="'+it.v+'" data-ring="'+(it.c[4]==='ring'?1:0)+'" d="'+dd+'" fill="none" stroke="'+it.c[3]+'"/>';
    });
    svg.innerHTML=halo+ink; sec.appendChild(svg);
    // 3 Dec 2026: three styles for Filip to choose from (GAIN_LINK_STYLE): dots, ribbon, thread
    svg.querySelectorAll('path.cnt').forEach(function(p){
      var L=p.getTotalLength(), N=Math.max(+p.getAttribute('data-n'),1), col=p.getAttribute('stroke'), ring=p.getAttribute('data-ring')==='1', o='';
      var ease=function(t){return t*t*(3-2*t);};
      if(GAIN_LSTYLE==='ribbon'){   // a soft band, as wide as the number of examples it carries, widening into the table
        var W=(.35+2.1*N/vmax)*MM, S=40, pts=[], left=[], right=[];
        for(var k=0;k<=S;k++){var t=k/S, a=p.getPointAtLength(L*t), b=p.getPointAtLength(Math.min(L,L*t+.5)), c=p.getPointAtLength(Math.max(0,L*t-.5));
          var dx=b.x-c.x, dy=b.y-c.y, d=Math.hypot(dx,dy)||1, w=W*(.25+.75*ease(t))/2; left.push([a.x-dy/d*w,a.y+dx/d*w]); right.push([a.x+dy/d*w,a.y-dx/d*w]);}
        var poly=left.concat(right.reverse()).map(function(q){return q[0].toFixed(2)+','+q[1].toFixed(2);}).join(' ');
        o='<polygon points="'+poly+'" fill="'+col+'" opacity="'+(ring?.10:.17)+'"/>'
         +'<path d="'+p.getAttribute('d')+'" fill="none" stroke="'+col+'" stroke-width="'+(.12*MM)+'" opacity=".35"'+(ring?' stroke-dasharray="'+(.8*MM)+' '+(.5*MM)+'"':'')+'/>';
      } else if(GAIN_LSTYLE==='thread'){   // a hand-stitched thread: a gentle wave, stitches, a small knot where it starts
        var step=.5*MM, n=Math.max(2,Math.round(L/step)), q=[];
        for(var k=0;k<=n;k++){var t=k/n, a=p.getPointAtLength(L*t), b=p.getPointAtLength(Math.min(L,L*t+.5)), c=p.getPointAtLength(Math.max(0,L*t-.5));
          var dx=b.x-c.x, dy=b.y-c.y, d=Math.hypot(dx,dy)||1, env=Math.sin(Math.PI*t), off=.45*MM*env*Math.sin(L*t/(3.2*MM)*2*Math.PI);
          q.push((a.x-dy/d*off).toFixed(2)+','+(a.y+dx/d*off).toFixed(2));}
        var s0=p.getPointAtLength(0);
        o='<polyline points="'+q.join(' ')+'" fill="none" stroke="'+col+'" stroke-width="'+(.24*MM)+'" stroke-linecap="round" stroke-dasharray="'+(ring?.5:1.1)*MM+' '+(.55*MM)+'" opacity=".6"/>'
         +'<circle cx="'+s0.x+'" cy="'+s0.y+'" r="'+(.55*MM)+'" fill="none" stroke="'+col+'" stroke-width="'+(.2*MM)+'" opacity=".6"/>';
      } else {   // dots: one per example, growing from the figure to the table
        var big=N>80?.7:1;   // 4 Dec 2026 (Filip: "I don't see the dots well, go back to version 2"): the growing dots of option A again, tied to the number dots at both ends
        for(var k=0;k<N;k++){
          var t=N>1?k/(N-1):1, e=.25+.75*ease(t), pt=p.getPointAtLength(L*t);   // both ends tie into a dot, so the line is visible from the start
          o+='<circle cx="'+pt.x.toFixed(2)+'" cy="'+pt.y.toFixed(2)+'" r="'+((.08+.3*e)*big*MM).toFixed(2)+'" fill="'+(ring&&e>.6?'#fff':col)+'" stroke="'+col+'" stroke-width="'+(ring&&e>.6?.12*MM:0)+'" opacity="'+(.22+.45*e).toFixed(2)+'"/>';
        }
      }
      var g=document.createElementNS('http://www.w3.org/2000/svg','g'); g.innerHTML=o; p.replaceWith(g);
    });
  });
}
if(document.readyState==='complete')draw(); else window.addEventListener('load',draw);
if(document.fonts&&document.fonts.ready)document.fonts.ready.then(draw);
})();
</script>"""


# ============================================================================
# 10. Main
# ============================================================================
G = {}


def word_count(key, paras):
    return len(re.findall(r"[A-Za-z0-9’'’-]+", plain(key + " " + " ".join(paras))))


# English titles for 2026 examples reported in Arabic in the ESCWA Kobo form (translated by Claude, 1 Dec 2026)
TITLE_EN = {
    "تم تنفيذ مسح تتبع النزوح 2024 حسب الفئات العمرية وبلد الإقامة وفترة النزوح وتحديد أسباب النزوح": "Displacement tracking survey 2024 (by age group, place of residence, length of displacement and reasons for displacement)",
    "تم": "Displacement data collected at governorate level",
    "تم تنفيذ مسح تتبع النازحين بابريل2026": "IDP tracking survey, April 2026",
    "البحث الوطني حول الهجرة الداخلية 2027 – مرحلة التصميم والتخطيط": "National Internal Migration Survey 2027 (design and planning)",
    "التقرير الموضوعاتي حول الهجرة انطلاقًا من نتائج الإحصاء العام للسكان والسكنى 2024": "Thematic report on migration from the 2024 General Population and Housing Census",
    "المشاركة في الورشة الإقليمية للإسكوا حول إدماج مصادر البيانات في الإحصاءات الديموغرافية والاجتماعية (القاهرة، نونبر 2026)": "Participation in the ESCWA regional workshop on integrating data sources in demographic and social statistics (Cairo, November 2026)",
}


def main():
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    tdir, csvp = sys.argv[1], sys.argv[2]
    idx = json.load(open(os.path.join(tdir, "index.json"), encoding="utf-8"))
    roster = [r for r in csv.DictReader(open(csvp, encoding="utf-8-sig")) if r.get("g_exclude", "0") != "1"]
    yrs = sorted({int(r["year"]) for r in roster if r.get("year", "").isdigit()})
    G.update(L=yrs[-1], F=yrs[0], csv=csvp, tdir=tdir)
    L = G["L"]
    rl = [r for r in roster if r["year"] == str(L)]
    G["rows"] = rl   # current-year examples, for tables built straight from the data (2.12.a, 2.12.b, ...)
    for r in roster:   # 1 Dec 2026: English titles for examples reported in Arabic (ESCWA form), used in the draft texts
        for k in ("PRO02A", "PRO03", "project"):
            if r.get(k, "").strip() in TITLE_EN:
                r[k] = TITLE_EN[r[k].strip()]
    G["all"] = roster   # all years, for the regional profiles
    if LEGACY:
        LB.G = G   # the 30 Nov text generators read the same data
    n_cty = len({r["mcountry"] for r in rl if r["mcountry"].strip()})

    # --- tables -------------------------------------------------------------
    tables = []
    for meta in idx["tables"]:
        path = os.path.join(tdir, os.path.basename(meta.get("file") or f"ar.{meta['id']}.html"))
        num = meta["id"]   # 2 Dec 2026: the number shown; the text, charts and settings stay keyed by the earlier number
        meta = dict(meta, id=RENUM_IN.get(num, num))
        B.CUR_TABLE[0] = meta["id"]
        try:
            t = B.Table(meta, path)
            t.num = num
            keep_last(t)
            if meta["id"] in LISTING:
                as_listing(t, path)
            if meta["id"] in FORCE_NLAB:
                relabel(t, path, FORCE_NLAB[meta["id"]])
        except Exception as e:
            qa(meta["id"], f"table could not be parsed and is left out ({type(e).__name__}: {e})")
            FAILED.append((meta["id"], "table not parsed"))
            continue
        t.title = clean_title(t)
        gen = TEXT.get(t.id)
        try:
            if not gen:
                raise LookupError("no text generator for this table")
            key, paras = gen(t)
            key = fin(key) if "\x01" in key or not key.endswith(".") else key
            key = re.sub(r"\x01(\d+)\x02", lambda m: m.group(1), key)
            t._gen = True
        except Exception as e:
            FAILED.append((t.id, f"{type(e).__name__}: {e}"))
            qa(t.id, f"DRAFT TEXT NOT GENERATED ({type(e).__name__}: {e})")
            key, paras, t._gen = f"[Key message for Table {getattr(t, 'num', t.id)} to draft: the generator could not read this table]", ["[Body text to draft from the table figures.]"], False
        t._key, t._paras = key, paras
        t._words = word_count(key, paras)
        lo, hi = (60, 100) if t.id in SHORT else (120, 220)
        if t._gen and not (lo - 10 <= t._words <= hi + 30):
            qa(t.id, f"draft text has {t._words} words (target {lo}-{hi})")
        t._svg, hu = ((LB.chart_for(t) if LEGACY and t.id in LEG_IDS else chart_for(t)) if t.id in CHARTED else ("", 0))
        t._foot = footnote(t, bool(t._svg) and t.id not in NOT_REPLICA)
        t._pre = t._post = t._side = ("", 0)
        if t.id in EXTRAS:
            where, fx = EXTRAS[t.id]
            try:
                setattr(t, "_" + where, fx())
            except Exception as e:
                qa(t.id, f"{where} block left out ({type(e).__name__}: {e})")
        tables.append(t)

    if os.environ.get("GAIN_DUMP"):
        for t in tables:
            print("##", t.id, getattr(t, "num", t.id), "| cols:", t.cols, "| top:", (sorted(set(t.top)) if t.top else None), file=sys.stderr)
            for r in t.rows:
                print("   ", r.kind, "|", r.group, "|", r.labs, "|", r.vals[:8], file=sys.stderr)
    # --- layout ---------------------------------------------------------------
    sections = []
    for t in tables:
        m = re.match(r"Section (\d+)", t.section or "")
        no = m.group(1) if m else "?"
        if not sections or sections[-1][0] != no:
            sections.append((no, []))
        sections[-1][1].append(t)
    first_of_sec = {ts[0].id: no for no, ts in sections}
    for t in tables:
        sec_h = 0
        if t.id in first_of_sec:
            sec_h = 32 if first_of_sec[t.id] == "1" else 22
        title_h = nlines(t.title, CW, 12.4, 0.6) * 12.4 * PT * 1.22 + 10.4 * PT * 1.3 + 5.6
        if t._side[0]:   # a block in the right column instead of a chart
            m_, left, right = split_text(t._key, t._paras, 96, 76, t._side[1])
            t._left, t._right = left, right
            band = m_
        elif t._svg:
            ch = 76 * (re.search(r'viewBox="0 0 (\d+) ([\d.]+)"', t._svg).group(2) and float(re.search(r'viewBox="0 0 (\d+) ([\d.]+)"', t._svg).group(2))) / 300 + 2
            m_, left, right = split_text(t._key, t._paras, 96, 76, ch)
            t._left, t._right = left, right
            band = m_
            t._strip = ("", 0)
            if STORY_ON and t.id in STORY and STORY[t.id][0] == "strip":
                try:
                    body, h, w = STORY[t.id][1](t, band)
                    if h + 4 <= STORY_ROOM.get(t.id, 0) - 4:
                        t._strip = (SF.svg(w, h, body), h); band += h + 4
                    else:
                        qa(t.id, f"story figure left out: {h:.0f} mm does not fit")
                except Exception as e:
                    qa(t.id, f"story figure left out ({type(e).__name__}: {e})")
        else:
            band = text_h([plain(p) for p in t._paras], 126, plain(t._key))
            t._mini = ("", 0); t._strip = ("", 0)
            if STORY_ON and t.id in STORY:
                try:
                    kind, fx = STORY[t.id]
                    body, h, w = fx(t, band)
                    fig = SF.svg(w, h, body)
                    if kind == "col" and h <= band + max(0, STORY_ROOM.get(t.id, 0) - 8):
                        t._mini = (fig, h); band = max(band, h)
                    elif kind == "strip" and h + 4 <= STORY_ROOM.get(t.id, 0) - 4:
                        t._strip = (fig, h); band += h + 4
                    else:
                        qa(t.id, f"story figure left out: {h:.0f} mm does not fit")
                except Exception as e:
                    qa(t.id, f"story figure left out ({type(e).__name__}: {e})")
            if MINI_ON and t.id in MINI and not t._mini[0]:   # 2 Dec 2026: narrow chart in the empty left column, never taller than the text
                try:
                    t._mini = MINI[t.id](t, band + MINI_ROOM.get(t.id, 0))
                    if os.environ.get("GAIN_MINI_DBG"):
                        print("MINI", t.id, "band", round(band, 1), "chart", round(t._mini[1], 1), "fit3", round(MINI[t.id](t, 999)[1], 1), file=sys.stderr)
                except Exception as e:
                    qa(t.id, f"left-column chart left out ({type(e).__name__}: {e})")
        t._top_h = sec_h + title_h + band + 5 + 2 + t._pre[1]
        if t.id in PIVOT:
            pivot_lead(t)
        t._pages, t._pt, t._pad, t._widths = plan(t)

    page = 1  # TOC is |1 as in 2025
    pg = {"toc": 1, "intro": 2}
    page = 3
    pg["tables"] = page
    for no, ts in sections:
        pg["sec" + no] = page
        for t in ts:
            t._page = page
            page += len(t._pages)
    pg["profiles"] = page   # 1 Dec 2026: regional profiles after Section 6
    try:
        profs, prof_rep = build_profiles(G["F"], L, page)
    except Exception as e:
        profs, prof_rep = [], [f"Regional profiles left out ({type(e).__name__}: {e})"]
        qa("profiles", prof_rep[0])
    page += len(profs)
    pg["maps"] = page; page += 2
    pg["annexes"] = page; pg["a1"] = page; page += 1
    pg["a2"] = page; page += 1
    pg["a3"] = page; pg["a4"] = page; page += 1
    last_no = page - 1

    out = []
    # cover
    out.append(sheet(f"""<div class="photo"></div>{waves('cover')}<div class="phlabel">[cover photo]</div>{logo()}
<div class="title cond">GAIN<br>TABLES<br><span class="yr">{L}</span></div>
<div class="ed">Third Edition<br>[Month {L + 1}]</div>""", cls="cover"))
    # inside cover
    out.append(sheet(f"""<div class="top"></div><div class="note"><div class="rule"></div>
<div class="lbl">COVER IMAGE:</div><div>&copy; <span class="ph">[cover image credit]</span></div><div style="height:16mm"></div>
<div class="rule"></div><p style="margin:0">This document was produced by the Secretariat of the Expert Group on Refugee, IDP and Statelessness Statistics (EGRISS).
Thanks are extended to <span class="ph">[names]</span>, who led the project, as well as <span class="ph">[names]</span> for their contribution.
The design work done by <span class="ph">[names]</span> is appreciated. Financial support was made available by the World Bank–UNHCR Joint Data Center
on Forced Displacement (JDC) <span class="ph">[to confirm]</span>.</p></div>""", cls="inside"))
    # contents
    toc = [f'{waves()}<div class="pghead"><h1 class="cond">Table of<br>Contents</h1></div><table class="toc" style="width:calc(100% - 20mm)">']
    toc.append(f'<tr class="top first"><td class="t">Introduction</td><td class="pg">{pg["intro"]:02d}</td></tr>')
    toc.append(f'<tr class="top"><td class="t">Tables</td><td class="pg">{pg["tables"]:02d}</td></tr>')
    for k, (no, ts) in enumerate(sections):
        cl = "lvl2" + (" last" if k == len(sections) - 1 else "")
        toc.append(f'<tr class="{cl}"><td class="t">Section {no}. {esc(SEC_NAMES.get(no, ts[0].section))}</td><td class="pg">{ts[0]._page:02d}</td></tr>')
    if profs:
        toc.append(f'<tr class="top"><td class="t">Regional profiles</td><td class="pg">{pg["profiles"]:02d}</td></tr>')
        for k, (code, _) in enumerate(profs):
            nm_ = next(b[1] for b in BODIES if b[0] == code)
            toc.append(f'<tr class="lvl2{" last" if k == len(profs) - 1 else ""}"><td class="t">{esc(nm_)}</td><td class="pg">{pg["profiles"] + k:02d}</td></tr>')
    toc.append(f'<tr class="top"><td class="t">Maps of Examples</td><td class="pg">{pg["maps"]:02d}</td></tr>')
    toc.append(f'<tr class="top"><td class="t">Annexes</td><td class="pg">{pg["annexes"]:02d}</td></tr>')
    ann = [("Annex 1. GAIN Glossary", "a1"), ("Annex 2. Acknowledgements", "a2"), (f"Annex 3. Errata in GAIN Tables (2021–{L - 1})", "a3"), ("Annex 4. Response Rates", "a4")]
    for k, (nm, kk) in enumerate(ann):
        toc.append(f'<tr class="lvl2{" last" if k == 3 else ""}"><td class="t">{esc(nm)}</td><td class="pg">{pg[kk]:02d}</td></tr>')
    toc.append("</table>" + waves("bottom"))
    out.append(sheet("".join(toc), page=pg["toc"]))
    # introduction
    n_all = len(rl)
    out.append(sheet(f"""{waves()}<div class="pghead"><h1 class="cond">Introduction</h1><h2 class="cond">About the GAIN Survey and<br>GAIN Tables publication</h2></div>
<div class="prose">
<p>The Global Annual Inclusion (GAIN) Survey monitors statistical projects related to refugees, individuals in need of international protection, internally displaced persons and stateless persons within national data systems and/or using the International Statistical Recommendations developed by the Expert Group on Refugee, IDP and Statelessness Statistics (EGRISS).</p>
<p>The GAIN Survey is managed by the EGRISS Secretariat. Initiated in 2021, it first captured data on examples (see <span class="xref">Annex 1</span> for terminology) related to the IRRS and IRIS, seeking input from respondents within EGRISS’ existing membership base, and was administered only in English. In 2023, the survey was expanded to include statelessness and IROSS-related examples and to broaden coverage beyond EGRISS members, and was administered in English, French and Spanish. In 2025, Russian and Arabic were added, together with questions on the main data source, the inclusion of the national population and the use of results in policy practice.</p>
<p>In {L}, the survey was again administered in English, French, Spanish, Russian and Arabic. New questions were introduced on host communities covered by the reported examples <span class="ph">[to confirm]</span> and on examples that are ongoing or recurring activities, added as a new implementation phase <span class="ph">[to confirm]</span>. GAIN {L} results are based on {n_all} examples from {n_cty} countries and territories <span class="ph">[to confirm after data review]</span>, collected through a self-administered questionnaire shared with EGRISS members and focal points, participants in previous rounds of the GAIN Survey and participants in other EGRISS trainings and workshops (see <span class="xref">Annex 2</span> for acknowledgements). Following a data quality review conducted in {L}, historical data from 2021 to {L - 1} have been revised in selected tables; a full list of revisions is provided in the Errata (<span class="xref">Annex 3</span>) <span class="ph">[to confirm]</span>.</p>
<p class="bold">“GAIN Tables” is a publication developed in response to increased demand for GAIN data. As the survey has expanded in scope, use of the data produced has grown, now supporting methodological work, capacity-building efforts, stakeholder data needs and other workstreams. Following the scope and structure of the 2024 first edition and the 2025 second edition, this third edition is based on data published in the EGRISS {L} Annual Report and the <a class="xref" href="https://egrisstats.org/implementation/gain-survey/">GAIN dashboard</a>, but also provides additional tables, maps and snapshots of the GAIN Survey’s {L} results.</p>
<p>The publication is organized as follows: it begins with a series of tables displaying overall trends on examples and the use of IRRS, IRIS and IROSS, including new tables on the countries using the Recommendations over time (Section 1); followed by example implementation analysis, including country-led and institution-led examples disaggregated by policy use, inclusion of national population, components of IRRS, IRIS and IROSS most frequently used, as well as challenges (Section 2). The document continues with tables on methodological developments (Section 3), EGRISS publications and their visibility (Section 4), Global Refugee Forum pledges (Section 5) and future examples (Section 6). It continues with one-page profiles of the examples reported in the member countries of five regional bodies, and concludes with a maps section providing supplementary visual geographical information.</p>
</div>
<div class="dash"><div class="blob"></div><a href="https://egrisstats.org/implementation/gain-survey/">{dash_thumb()}</a><div class="cap">Click on the image to<br>access the dashboard</div></div>""",
                     page=pg["intro"], cls="intro", draft="Draft text: check before publication. Figures may change after the data review."))

    # tables
    for no, ts in sections:
        for t in ts:
            B.CUR_TABLE[0] = t.id
            ref, mark = ref_line(t.id)
            for pi, (kind, rs) in enumerate(t._pages):
                inner = []
                lastp = pi == max(i for i, (k, _) in enumerate(t._pages) if k != "post")
                if kind == "post":
                    out.append(sheet(t._post[0], page=t._page + pi, cls="tp"))
                    continue
                if pi == 0:
                    sec = ""
                    if t.id in first_of_sec:
                        nm = SEC_NAMES.get(no, t.section)
                        if no == "1":
                            sec = f'<div class="sech cond"><span class="big">Tables</span>Section {no}. {esc(nm)}</div>'
                        else:
                            sec = f'<div class="sech cond">Section {no}.<br>{esc(nm)}</div>'
                    head = f'<h2 class="ttl">Table {getattr(t, 'num', t.id)}: {esc(t.title)}</h2><div class="ref">{esc(ref)} <span class="ph">{esc(mark)}</span></div>'
                    keyh = f'<p class="key">{rich(t._key)}</p>'
                    if t._svg or t._side[0]:
                        lft = "".join(f"<p>{rich(p)}</p>" for p in t._left)
                        rgt = "".join(f"<p>{rich(p)}</p>" for p in t._right)
                        txt = (f'<div class="txt2 gen"><div>{keyh}<div class="body">{lft}</div></div>'
                               f'<div><div class="body">{rgt}</div><div class="chart">{t._svg or t._side[0]}</div></div></div>')
                    else:
                        txt = f'<div class="txt1 gen">{keyh}<div class="body">' + "".join(f"<p>{rich(p)}</p>" for p in t._paras) + "</div></div>"
                        if getattr(t, "_mini", ("", 0))[0]:
                            if STORY_ON:   # 4 Dec 2026 (Filip: long links from a left-hand figure distract): figure on the right, above the 2026 column
                                txt = '<div class="txt1m r">' + txt.replace('class="txt1 gen"', 'class="gen"', 1) + f'<div class="mini">{t._mini[0]}</div></div>'
                            else:
                                txt = f'<div class="txt1m"><div class="mini">{t._mini[0]}</div>' + txt.replace('class="txt1 gen"', 'class="gen"', 1) + '</div>'
                    wv = waves() if (t.id in first_of_sec and no == "1") else ""
                    strip = f'<div class="strip">{t._strip[0]}</div>' if getattr(t, "_strip", ("", 0))[0] else ""
                    inner.append(f'<div class="bandwrap">{wv}{sec}{head}{txt}{strip}</div>')
                    if t._pre[0]:
                        inner.append(t._pre[0])
                else:
                    inner.append(f'<div class="cont">Table {getattr(t, 'num', t.id)} (continued)</div>')
                if rs:
                    inner.append('<div class="tblock">' + render_table(t, rs, t._pt, t._pad, t._widths) + "</div>")
                if lastp:
                    inner.append('<div class="foot">' + "".join(f"<p>{esc(x)}</p>" for x in t._foot) + "</div>")
                    if t._post[0] and pi == len(t._pages) - 1:
                        inner.append(t._post[0])
                draft = ("Draft text: check before publication" if t._gen else "Draft text NOT generated: write by hand") if pi == 0 else None
                out.append(sheet("".join(inner), page=t._page + pi, cls="tp", draft=draft))

    # regional profiles
    out.extend(h for _, h in profs)

    # maps
    t11 = next((t for t in tables if t.id == "1.1"), None)
    try:
        tot1 = int(V(t11, find(t11, (["overall", "country-led"], ["using"])), L))
        tot2 = int(V(t11, find(t11, ["overall", "country-led", "using"]), L))
    except Exception as e:
        tot1 = tot2 = None
        qa("maps", f"map totals not read from Table 1.1 ({e})")
    cl = [r for r in rl if r.get("g_conled") == "1"]
    c1, c2 = {}, {}
    for r in cl:
        c = r["mcountry"].strip()
        if not c:
            continue
        c1[c] = c1.get(c, 0) + 1
        if r.get("PRO09") == "1":
            c2[c] = c2.get(c, 0) + 1
    for nm_, cc, tt in (("7.1", c1, tot1), ("7.2", c2, tot2)):
        if tt is not None and sum(cc.values()) != tt:
            qa("maps", f"Map {nm_}: roster gives {sum(cc.values())} country-led examples, Table 1.1 gives {tt}")
    maps = [("7.1", "Map of Overall Country-Led Examples", "(Not in the Annual Report)", "[2026 AR ref to confirm]", c1, tot1),
            ("7.2", "Map of Country-Led Examples Using the Recommendations", "(Annual Report: Figure 8, pg. 34)", "[2026 AR ref to confirm]", c2, tot2)]
    for k, (mid, mt, mref, mmark, cc, tt) in enumerate(maps):
        svg, mh, unplaced = svg_map(cc)
        if unplaced:
            qa("maps", f"Map {mid}: no position for {', '.join(unplaced)}")
        lst = "".join(f"<div><b>{esc(c.replace('*', ''))}</b> {v}</div>" for c, v in sorted(cc.items(), key=lambda x: (-x[1], x[0])))
        head = (f'<div class="mapttl cond">Maps of<br>Examples</div><div class="mapnote">The maps of examples display the total number of reported country-led examples in {L}. '
                f'The number in the pin symbol indicates how many examples have been reported for that country. Map 7.1 shows all examples, while Map 7.2 highlights those '
                f'that were using {REC1}. For more information on examples by region, please see <span class="xref">Table 1.5</span>.</div>') if k == 0 else ""
        out.append(sheet(f"""{waves() if k == 0 else ''}{head}<div class="mapbox">{svg}</div>
<div class="mapcap cond"><div class="m1">Map {mid}: {esc(mt)}</div><div class="m2">{esc(mref)} <span class="ph">{esc(mmark)}</span></div>
<div class="tot">TOTAL: {tt if tt is not None else '<span class="ph">[n]</span>'}</div></div>
<div class="maplegend">Examples per country<i style="background:#a9c6ec"></i>1<i style="background:#6f9ddc"></i>2–3<i style="background:#3b6fc0"></i>4 or more</div>
<div class="mapkey">{lst}</div>""", page=pg["maps"] + k))

    # annexes
    tools = "Strategy, Guidance/Toolkit, Workshop/Training and Other"
    for t in tables:
        m = re.search(r"Tools and Other\s*:\s*([^.]*)", " ".join(t._foot))
        if m:
            tools = m.group(1).strip()
            break
    out.append(sheet(f"""{waves()}<div class="pghead" style="margin-top:20mm"><h1 class="cond">Annexes</h1><h2 class="cond">Annex 1. GAIN Glossary</h2></div>
<div class="annex gl"><h3>Terms &amp; Definitions</h3>
<p><b>Example:</b> An example can either be a data source (like census, survey, administrative database, integration of different sources), or a tool (like a workshop or a training, strategic document, guidance or a toolkit). While previously reported examples were followed up on specifically, only examples that were not reported on in previous surveys were counted in the survey.</p>
<p><b>Example leads:</b></p><ul>
<li><b>Country-led:</b> Country-led data collection initiatives. Country-led examples include activities led by National Statistical Offices or another Government entity conducted in their national context, usually as part of the national statistical system.</li>
<li><b>Institution-led:</b> Data collection led by international organizations without explicit country leadership.</li>
<li><b>CSO-led or Other:</b> Data collection by civil society organizations (CSOs) or other entities. As in GAIN Tables 2025, the tables count these examples with institution-led examples; Table 5.2 leaves them out, as in the published 2024 and 2025 figures.</li></ul>
<p><b>The Recommendations:</b> This term refers collectively to the International Recommendations on Refugee Statistics (IRRS), the International Recommendations on Internally Displaced Persons Statistics (IRIS), and the International Recommendations on Statelessness Statistics (IROSS) developed by EGRISS.</p>
<p><b>Tools and Other:</b> In GAIN {L}, this category includes examples with data sources such as {esc(tools[0].upper() + tools[1:])}.</p>
<p><b>Implementation phase:</b> Design/planning, implementation, completed, and, from GAIN {L}, ongoing or recurring activity <span class="ph">[to confirm]</span>.</p>
<p><b>Host communities:</b> <span class="ph">[definition to confirm]</span></p>
<p><b>Partnerships:</b> A partnership includes involvement of a national, an international or an academic partner in the example implementation. Respondents could list multiple partners.</p>
<p><b>Multiple-choice questions:</b> Examples can use more than one data source, challenge or element; therefore the tables including data sources, challenges or elements are multiple choice, meaning a specific example can report more than one of these categories (for example, Table 1.4.a, Table 2.5, Table 2.6, Table 2.7, Table 3.2, Table 4.1, Table 4.2).</p>
</div>""", page=pg["a1"], cls="annex"))
    ack = "".join(f"<div><b>[Name]</b>, [Organization (acronym)], [Country]</div>" for _ in range(24))
    out.append(sheet(f"""<div class="annex"><h2 class="cond" style="margin-top:6mm">Annex 2. Acknowledgements</h2>
<p style="font-size:9.4pt;line-height:1.5;width:110mm">The EGRISS Secretariat would like to express our sincere gratitude to the individuals listed below for their participation in completing the GAIN {L} Survey.</p>
<p><span class="ph">[names from the {L} respondents' acknowledgement field]</span></p><div class="ack">{ack}</div></div>""", page=pg["a2"], cls="annex"))
    errs = []
    for t in tables:
        f = " ".join(t._foot)
        m = re.search(r"(\*?\s*(?:Errata|The method)[^*]*)", f)
        if m and re.search(r"revis|errata", m.group(1), re.I):
            errs.append(f"<p><b>Table {getattr(t, 'num', t.id)}:</b> {esc(m.group(1).strip(' *'))} <span class=\"ph\">[list the changed figures]</span></p>")
    errs.append('<p><span class="ph">[Table x.y: list changes to 2021–' + str(L - 1) + ' figures, as in GAIN Tables 2025]</span></p>')
    rr = (f'<table class="rr"><tr><th>NSSs</th><th>Number of Countries</th><th>Number of NSOs/Line Ministries in NSS</th><th>Number of Individual Respondents from NSS</th></tr>'
          f'<tr><td>Contacted</td><td>[n]</td><td>[n]</td><td>[n]</td></tr><tr><td>Responded</td><td>[n]</td><td>[n]</td><td>[n]</td></tr></table>'
          f'<table class="rr"><tr><th>Institutions</th><th>Number of Institutions</th><th>Number of Individual Respondents from Institutions</th></tr>'
          f'<tr><td>Contacted</td><td>[n]</td><td>[n]</td></tr><tr><td>Responded</td><td>[n]</td><td>[n]</td></tr></table>')
    rr = rr.replace("[n]", '<span class="ph">[n]</span>')
    out.append(sheet(f"""<div class="annex err"><h2 class="cond" style="margin-top:6mm">Annex 3. Errata in GAIN Tables (2021–{L - 1})</h2>
<p style="font-size:9pt">Following the data quality review conducted in {L}, historical data from 2021 to {L - 1} GAIN results were revised in the following tables in GAIN {L} <span class="ph">[to confirm]</span>:</p>
{''.join(errs)}
<h2 class="cond" style="margin-top:12mm">Annex 4. Response Rates</h2>
<p style="font-size:9pt">The response rates for GAIN {L} were as follows:</p>{rr}</div>""", page=pg["a3"], cls="annex"))
    out.append(sheet(f'<div class="soft"></div>{waves()}<div class="low"></div>{logo(dark=False)}', cls="back"))

    doc = f"""<!doctype html><html lang="en" class="show-dm"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>GAIN Tables {L}</title><style>{CSS}</style></head><body>
<label class="toolbar"><input type="checkbox" id="dmtoggle" checked> Show draft marks</label>
{''.join(out)}
{JS}{link_js() if STORY_ON else ""}
</body></html>"""
    doc = ren_ids(doc)   # 1 Dec 2026 (Filip): Table 1.4.a is called Table 1.4
    dest = os.path.join(tdir, "print.html")
    open(dest, "w", encoding="utf-8").write(doc)
    if profs:   # standalone page with the profile pages only, for the portal
        pdoc = f"""<!doctype html><html lang="en" class="show-dm"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>GAIN {L} regional profiles</title><style>{CSS}</style></head><body>
<label class="toolbar"><input type="checkbox" id="dmtoggle" checked> Show draft marks</label>
{''.join(h for _, h in profs)}
{JS}
</body></html>"""
        open(os.path.join(tdir, "profiles.html"), "w", encoding="utf-8").write(pdoc)
    n_sheets = len(out)
    print(f"wrote {dest}: {n_sheets} A4 pages ({len(tables)} tables)")
    print("\nDraft text (words; target 120-220, short tables 60-100):")
    for t in tables:
        flag = "" if t._gen else "  <-- NOT GENERATED"
        print(f"  {t.id:6} {t._words:4} words, {len(t._pages)} page(s), type {t._pt}pt{flag}")
    if FAILED:
        print("\nTABLES WITHOUT GENERATED TEXT:")
        for tid, why in FAILED:
            print(f"  [{tid}] {why}")
    print("")
    for x in prof_rep:
        print(x)
    print("\nQA log")
    for tid, msg in B.QA + QA:
        print(f"  [{tid}] {msg}")


def dash_thumb():
    bars = "".join(f'<rect x="{78 + i * 7}" y="{40 - h}" width="4" height="{h}" fill="{c}"/>'
                   for i, (h, c) in enumerate([(10, TEAL), (16, "#e86b6b"), (12, TEAL), (22, "#e86b6b"), (18, TEAL)]))
    return (f'<svg viewBox="0 0 120 74" width="100%" xmlns="http://www.w3.org/2000/svg">'
            f'<rect width="120" height="74" fill="#fff"/><rect x="4" y="4" width="112" height="6" fill="#eef2f8"/>'
            f'<circle cx="18" cy="28" r="10" fill="none" stroke="{NAVY}" stroke-width="5"/><circle cx="18" cy="28" r="10" fill="none" stroke="#e86b6b" stroke-width="5" stroke-dasharray="20 63"/>'
            + "".join(f'<rect x="38" y="{16 + i * 5}" width="{30 - i * 5}" height="3" fill="{NAVY if i < 2 else "#9aa5b8"}"/>' for i in range(5))
            + bars + f'<rect x="4" y="46" width="112" height="24" fill="#d7dce6"/>'
            f'<text x="60" y="61" font-size="6" fill="#5b6478" text-anchor="middle" {FONT}>[GAIN dashboard thumbnail]</text></svg>')


if __name__ == "__main__":
    main()
