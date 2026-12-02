#!/usr/bin/env python3
"""Build a print-ready A4 mock-up of the GAIN Tables.

Usage:  python3 build_print.py <tables dir> <analysis_ready_group_roster.csv>

Reads <tables dir>/index.json and the flextable files ar.<id>.html, re-renders
every table (year columns ascending, Total last; UNHCR wording), adds key
findings computed from the table figures, a simple inline SVG chart, a note and
a source line, and writes <tables dir>/print.html: one self-contained page with
no external requests. Standard library only.

A QA log (column re-ordering, blank or unlabelled rows, etc.) is printed to stdout.
"""
import csv, datetime, html, json, math, os, re, sys
from html.parser import HTMLParser

NAVY, TEAL, BLUE, LIGHT = "#1c2d5a", "#4cc3c9", "#3b71b3", "#f0f8ff"
SERIES = [NAVY, TEAL, BLUE, "#9aa5b8"]
QA = []


def qa(tid, msg):
    QA.append((tid, msg))


# ----------------------------------------------------------------------------
# 1. Parse flextable HTML (stdlib only)
# ----------------------------------------------------------------------------
class FT(HTMLParser):
    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.tables, self.cur, self.sec, self.row, self.cell = [], None, None, None, None
        self.incap = False
        self.skip = 0

    def handle_starttag(self, tag, a):
        a = dict(a)
        if tag in ("style", "script"):
            self.skip += 1
        if tag == "table":
            self.cur = {"caption": "", "thead": [], "tbody": [], "tfoot": []}
            self.sec = "tbody"
        if self.cur is None:
            return
        if tag == "caption":
            self.incap = True
        elif tag in ("thead", "tbody", "tfoot"):
            self.sec = tag
        elif tag == "tr":
            self.row = []
        elif tag in ("td", "th"):
            self.cell = {"t": "", "rs": int(a.get("rowspan", 1) or 1), "cs": int(a.get("colspan", 1) or 1)}
        elif tag == "br" and self.cell is not None:
            self.cell["t"] += " "

    def handle_endtag(self, tag):
        if tag in ("style", "script"):
            self.skip -= 1
        if self.cur is None:
            return
        if tag == "caption":
            self.incap = False
        elif tag in ("td", "th") and self.cell is not None:
            self.cell["t"] = re.sub(r"\s+", " ", self.cell["t"]).strip()
            self.row.append(self.cell)
            self.cell = None
        elif tag == "tr" and self.row is not None:
            self.cur[self.sec].append(self.row)
            self.row = None
        elif tag == "table":
            self.tables.append(self.cur)
            self.cur = None

    def handle_data(self, d):
        if self.skip or self.cur is None:
            return
        if self.incap:
            self.cur["caption"] += d
        elif self.cell is not None:
            self.cell["t"] += d


def expand(rows):
    """Expand rowspan/colspan into a rectangular grid of strings."""
    out, pend = [], {}
    for r, row in enumerate(rows):
        line, c, k = [], 0, 0
        while k < len(row) or (r, c) in pend:
            if (r, c) in pend:
                line.append(pend.pop((r, c)))
                c += 1
                continue
            cell = row[k]
            k += 1
            for j in range(cell["cs"]):
                line.append(cell["t"] if j == 0 else "")
                for i in range(1, cell["rs"]):
                    pend[(r + i, c)] = cell["t"]
                c += 1
        out.append(line)
    return out


# ----------------------------------------------------------------------------
# 2. Wording (UNHCR terminology, sentence case)
# ----------------------------------------------------------------------------
PROPER = {"Africa", "Asia", "Oceania", "Europe", "Middle", "East", "North", "South", "America",
          "Americas", "Arab", "GAIN", "EGRISS", "Recommendations", "Refugee", "Forum", "World",
          "Bank", "Annual", "Report", "Compilers'", "Manual", "Survey", "Palestine", "Syrian",
          "Republic", "Joint", "Data", "Center", "UNHCR"}
GEO = {"Africa", "Asia", "Oceania", "Europe", "Middle", "North", "South", "Americas", "Arab", "GAIN", "EGRISS", "UNHCR", "World"}
LOWER_AFTER_FIRST = {"Survey", "Data", "Report", "Annual", "Manual"}  # only proper in fixed names

EXACT = {
    # groups
    "overall": "All examples", "overall examples": "All examples",
    "cso led examples": "Civil society-led examples",
    "institutional-led examples": "Institution-led examples",
    "overall country-led examples": "All country-led examples",
    "overall institution-led examples": "All institution-led examples",
    "overall country-led examples using recommendations": "Country-led examples using the Recommendations",
    "institution-led examples using recommendations": "Institution-led examples using the Recommendations",
    "country-led example using egriss recommendations": "Country-led examples using the Recommendations",
    "institution-led examples using egriss recommendations": "Institution-led examples using the Recommendations",
    "institution-led examples not using egriss recommendations": "Institution-led examples not using the Recommendations",
    "no response": "Use of the Recommendations not reported",
    "country-led": "Country-led examples", "institution-led": "Institution-led examples",
    # use of the Recommendations
    "using egriss recommendations": "Using the Recommendations",
    "not using egriss recommendations": "Not using the Recommendations",
    "not using egriss recommendations and other*": "Not using the Recommendations, or unknown*",
    "don't know if egriss recommendations used": "Don't know if the Recommendations were used",
    "not reported use of egriss recommendations": "Use of the Recommendations not reported",
    "use of recommendations": "Use of the Recommendations",
    "use of recommendations - mixed category": "Combination used",
    "recommendations": "Recommendations used",
    "elements of egriss recommendations used": "Component of the Recommendations",
    "example lead/placement": "Example lead",
    "all 3 combined": "IRRS + IRIS + IROSS",
    "other (specify)": "Other",
    # populations
    "population type": "Population covered",
    "populations of interest only": "Forcibly displaced and stateless people only",
    "future example population of interest": "Population group",
    "idp only": "IDPs only", "refugee only": "Refugees only", "stateless only": "Stateless people only",
    "stateless": "Stateless people",
    # partnerships
    "partnership type": "Partnership type", "overall:": "Overview",
    "type of partnerships:": "Type of partnership",
    "total country-led projects": "All country-led examples",
    "total country-led projects with partnerships": "Country-led examples with partnerships",
    "academia partnerships": "With academia",
    "international organization partnerships": "With international organizations",
    "national organization partnerships": "With national organizations",
    "don't know or no response provided": "Don't know or no response",
    "8": "Code 8 (not labelled)",
    "partnership organization mention": "Partner organization mentioned",
    "mentions of unhcr": "UNHCR, the UN Refugee Agency",
    "mentions of iom": "International Organization for Migration (IOM)",
    "mentions of jdc": "World Bank–UNHCR Joint Data Center on Forced Displacement (JDC)",
    "mentions of unfpa": "United Nations Population Fund (UNFPA)",
    "mentions of world bank": "World Bank",
    # levels
    "example level": "Level",
    "guidance/toolkit": "Guidance or toolkit", "workshop/training": "Workshop or training",
    # challenges
    "count of examples facing challenges": "Examples facing challenges",
    "types of challenges faced in examples implementation": "Types of challenge",
    "types of challenges identified": "Types of challenge",
    "no response on challenges or don't know": "No response or don't know",
    "challenges in example implementation": "Challenge",
    "egriss recommendations implementation challenges": "Challenge",
    # durations
    "less than 1 year to finish": "Less than 1 year",
    "more than 1 year and up to 3 years to finish": "1 to 3 years",
    "more than 3 years and up to 5 years to finish": "3 to 5 years",
    "more than 5 years to finish": "More than 5 years",
    "other**": "Other duration",
    # respondents / questions
    "gain respondent position": "Respondent's position",
    "overview of surveys and census sources": "Survey and census sources",
    "overview of identification questions": "Identification questions used",
    "identification questions": "Identification question",
    # publications
    "response": "Response",
    "publications seen/received": "Saw or received EGRISS publications",
    "no publications seen/received": "Did not see or receive them",
    "no response or don't know": "No response or don't know",
    "iris recommendations": "IRIS", "irrs recommendations": "IRRS", "iross recommendations": "IROSS",
    "annual report": "EGRISS Annual Report",
    "revised compilers manual": "Revised Compilers' Manual",
    "methodological paper": "Methodological papers",
    "external publications showcasing recommendations": "External publications on the Recommendations",
    "act04.j": "Not labelled (code ACT04.J)", "act04.i": "Not labelled (code ACT04.I)",
    "act06.f": "Not labelled (code ACT06.F)",
    "egriss publications had an impact": "Publications had an impact",
    "egriss publication did not have an impact": "Publications had no impact",
    "no response or don't know about impact": "No response or don't know",
    "increased general knowledge on refugees, idps, and statelessness statistics":
        "Increased general knowledge of refugee, IDP and statelessness statistics",
    # GRF
    "updates on global refugee forum (grf) pledges progress": "Pledges",
    "implementation (in progress)": "In progress", "completed (fulfilled)": "Completed",
    "reported": "Status reported", "source": "Source", "region": "Region", "pledge lead": "Pledge lead",
    "grf database": "GRF pledge database", "gain survey data": "GAIN Survey",
    "no data available": "No update available",
    "region/country not reported": "Region or country not reported",
    "academics and researchers": "Academia and researchers",
    "private sector organizations": "Private sector",
    "example category": "Example lead",
    "relation of example to grf pledges of the organization": "Link to the organization's GRF pledges",
    "gain examples linked to grf pledge": "Linked to a GRF pledge",
    "gain examples not linked to grf pledge": "Not linked to a GRF pledge",
    "don't know or no response on linkage": "Don't know or no response",
    # future examples
    "reported for": "Example lead", "future example source": "Main data source or tool",
    "future examples (2026/2027)": "Future examples (2026–2027)",
    "civil society organization (cso)": "Civil society organizations",
    "country nss/nso/line ministry": "National statistical systems",
    "international organization": "International organizations",
    "future example": "Breakdown", "future example region": "Region",
    "future example lead": "Example lead",
    "country (nso or other in nss)": "Country-led (national statistical system)",
    "international (international organization or cso)": "Institution-led (international or civil society organization)",
    "mixed": "Mixed",
    "all years": "Total",
}


def sentence_case(s):
    words = s.split(" ")
    out = []
    for i, w in enumerate(words):
        core = w.strip("()[],.:;*'\"")
        keep = (any(sum(ch.isupper() for ch in part) >= 2 for part in core.split("-")) or any(ch.isdigit() for ch in core)
                or (core in PROPER and not (i > 0 and core in LOWER_AFTER_FIRST)))
        if i == 0 or keep:
            if i == 0 and not keep and core:
                parts = w.split("-")
                w = "-".join([parts[0][:1].upper() + parts[0][1:].lower()] + [p.lower() for p in parts[1:]])
            out.append(w)
        else:
            out.append(w.lower())
    return " ".join(out)


TABLE_EXACT = {"2.1": {"country": "National"},
               "2.12": {"response plan or programme": "Response plan", "other official purpose": "Other official", "not used for an official purpose": "Not used officially",
                        "at least one official use (%)": "Share (%)", "examples or updates": "Examples / updates"}}   # 2 Dec 2026: short print headers
CUR_TABLE = [None]


def disp(s, keep_case=False):
    s = s.replace("’", "'").strip()
    key = s.lower()
    if key in TABLE_EXACT.get(CUR_TABLE[0], {}):
        return TABLE_EXACT[CUR_TABLE[0]][key]
    if key in EXACT:
        return EXACT[key]
    if keep_case or re.fullmatch(r"20\d\d\*?", s) or CUR_TABLE[0] in ("2.9", "2.14.b") or re.search(r"\([A-Z]{2,}\)$", s):   # 2 Dec 2026: organization names keep their capitals
        return s
    s = re.sub(r"\bEGRISS Recommendations\b", "the Recommendations", s)
    s = re.sub(r"\s*:\s*$", "", s)
    return sentence_case(s)


def lc(s):
    """lower-case first letter for use mid-sentence, unless it starts an acronym or proper noun."""
    w = s.split(" ")[0].strip("(")
    if sum(c.isupper() for c in w) >= 2 or w in GEO:
        return s
    return s[:1].lower() + s[1:]


# ----------------------------------------------------------------------------
# 3. Table model
# ----------------------------------------------------------------------------
YEAR = re.compile(r"^(20\d\d)\*?$")
NUM = re.compile(r"^-?\d+(\.\d+)?\*?$")
REC_ORDER = ["IRRS", "IRIS", "IROSS", "Mixed", "Undetermined"]


def num(s):
    m = re.match(r"-?\d+(\.\d+)?", s or "")
    return float(m.group()) if m else None


SPACER_LABEL = {"4.1": "Publications seen or received", "4.2": "Type of impact"}


class Row:
    def __init__(self, kind, group, labs, vals):
        self.kind, self.group, self.labs, self.vals = kind, group, labs, vals

    @property
    def label(self):
        return " | ".join(l for l in self.labs if l)


class Table:
    def __init__(self, meta, path):
        self.id, self.title_src, self.section = meta["id"], meta["title"], meta["section"]
        p = FT()
        p.feed(open(path, encoding="utf-8").read())
        if not p.tables:
            raise ValueError("no table in " + path)
        if len(p.tables) > 1:
            qa(self.id, f"{len(p.tables)} tables in one file; only the first is used")
        tb = p.tables[0]
        self.caption = tb["caption"].strip()
        head = [[(c["t"], c["cs"]) for c in r] for r in tb["thead"]]
        hgrid = expand(tb["thead"])
        body = expand(tb["tbody"])
        foot = expand(tb["tfoot"])
        self.footnote = " ".join(x for r in foot for x in r if x).strip()
        width = max(len(r) for r in hgrid + body)
        cols = (hgrid[-1] + [""] * width)[:width]
        top = None
        if len(hgrid) > 1:  # two-level header: propagate group labels across colspans
            top = []
            for t, cs in head[0]:
                top += [t] + [t] * (cs - 1)
            top = (top + [""] * width)[:width]
        body = [(r + [""] * width)[:width] for r in body]
        # label columns = leading columns that are mostly non-numeric
        nlab = 0
        for i in range(width):
            cells = [r[i] for r in body if r[i]]
            numeric = sum(1 for c in cells if NUM.match(c) or c == "-")
            if cells and numeric / len(cells) >= 0.5:
                break
            if not cells and YEAR.match(cols[i] or ""):
                break
            nlab += 1
        nlab = max(1, min(nlab, width - 1))
        self.nlab = nlab
        vcols = list(range(nlab, width))
        # --- column order: years ascending, Total last; Recommendations IRRS, IRIS, IROSS
        labels = [cols[i] for i in vcols]
        years = [(int(YEAR.match(c).group(1)), i) for c, i in zip(labels, vcols) if YEAR.match(c)]
        order = vcols[:]
        if years and len({y for y, _ in years}) == len(years):   # 1 Dec 2026: a year repeated under several leads (leads as column groups) keeps the R order
            tot = [i for c, i in zip(labels, vcols) if c.strip().lower() in ("total", "all years")]
            other = [i for c, i in zip(labels, vcols) if not YEAR.match(c) and i not in tot]
            last_y = max(i for _, i in years)
            after = [i for i in other if i > last_y and (not tot or i > max(tot))]   # 2 Dec 2026: columns after Total (e.g. support in 2026) stay at the end
            order = [i for i in other if i not in after] + [i for _, i in sorted(years)] + tot + after
        order = self._rec_runs(order, cols, top)
        if order != vcols:
            before = ", ".join(cols[i] or "(blank)" for i in vcols)
            after = ", ".join(cols[i] or "(blank)" for i in order)
            qa(self.id, f"value columns re-ordered: [{before}] -> [{after}]")
        self.cols = [cols[i] for i in order]
        self.lab_heads = cols[:nlab]
        self.top = [top[i] for i in order] if top else None
        self.years = sorted({y for y, _ in years})
        self.rows = []
        group = None
        last_data_group = None
        for r in body:
            labs = [x.strip() for x in r[:nlab]]
            vals = [r[i].strip() for i in order]
            if not any(labs) and not any(vals):
                qa(self.id, "blank spacer row in the body")
                self.rows.append(Row("sub", None, [SPACER_LABEL.get(self.id, "")], []))
                group = None
                last_data_group = None
                continue
            if [v.lower() for v in vals] == [c.lower() for c in self.cols] and vals:
                lab = labs[0] + (" by " + labs[1].lower() if nlab > 1 and labs[1] else "")
                qa(self.id, f"repeated header row inside the body ('{' | '.join(labs + vals[:3])} ...') shown as sub-heading")
                self.rows.append(Row("sub", None, [lab], []))
                group = None
                continue
            numeric_vals = [v for v in vals if NUM.match(v) or v == "-"]
            if not numeric_vals:
                lab = next((l for l in labs if l), "")
                if lab and lab == last_data_group and not any(labs[1:]):
                    qa(self.id, f"empty row repeating group label '{lab}' dropped")
                    continue
                if any(v for v in vals):
                    qa(self.id, f"label text repeated in a value column of sub-heading '{lab}'")
                self.rows.append(Row("sub", None, [lab], []))
                group = None
                continue
            if nlab >= 2:
                g, rest = labs[0], labs[1:]
                if not any(rest):
                    if g == last_data_group:
                        qa(self.id, f"row with values but no label in group '{g}' (shown as 'Not labelled')")
                        self.rows.append(Row("data", g, ["Not labelled"] + [""] * (nlab - 2), vals))
                    else:
                        self.rows.append(Row("data", None, [g] + [""] * (nlab - 2), vals))
                        last_data_group = None
                    continue
                if not g:
                    g = last_data_group
                self.rows.append(Row("data", g, rest, vals))
                last_data_group = g
            else:
                self.rows.append(Row("data", None, labs, vals))
            if any(v == "-" for v in vals):
                pass
        # drop spacers next to sub-headings or at the ends
        rows = self.rows
        keep = []
        for k, r in enumerate(rows):
            if r.kind == "sub" and not r.labs[0]:
                nxt = rows[k + 1] if k + 1 < len(rows) else None
                prv = keep[-1] if keep else None
                if nxt is None or prv is None or nxt.kind == "sub" or prv.kind == "sub":
                    continue
            keep.append(r)
        self.rows = keep
        self._reorder_rows()

    @staticmethod
    def _rec_runs(order, cols, top):
        """Within runs of Recommendation columns, use the order IRRS, IRIS, IROSS."""
        out, run = [], []
        def flush():
            out.extend(sorted(run, key=lambda i: REC_ORDER.index(cols[i])))
            run.clear()
        for i in order:
            if cols[i] in REC_ORDER[:3] and (not run or not top or top[i] == top[run[0]]):
                run.append(i)
            else:
                flush()
                if cols[i] in REC_ORDER[:3]:
                    run.append(i)
                else:
                    out.append(i)
        flush()
        return out

    def _reorder_rows(self):
        # split into blocks separated by sub-headings
        blocks, cur = [], []
        for r in self.rows:
            if r.kind == "sub":
                blocks.append(cur); blocks.append([r]); cur = []
            else:
                cur.append(r)
        blocks.append(cur)
        changed = []
        out = []
        for b in blocks:
            if not b or b[0].kind == "sub":
                out += b
                continue
            # groups in order of appearance
            groups = []
            for r in b:
                if r.group not in groups:
                    groups.append(r.group)
            def grank(g):
                s = (g or "").lower()
                if s.startswith("cso") or s.startswith("civil"):
                    return 3
                return 1
            g2 = sorted(groups, key=grank)
            if g2 != groups:
                changed.append("civil society-led rows moved after country- and institution-led rows")
            nb = []
            for g in g2:
                rows = [r for r in b if r.group == g]
                labs = [disp(r.labs[-1]) for r in rows]
                recs = [r for r in rows if disp(r.labs[-1]) in REC_ORDER]
                if len(recs) > 1:
                    pos = [i for i, r in enumerate(rows) if r in recs]
                    srt = sorted(recs, key=lambda r: REC_ORDER.index(disp(r.labs[-1])))
                    s = rows[:]
                    for i, r in zip(pos, srt):
                        s[i] = r
                    if s != rows:
                        changed.append(f"rows in '{g}' re-ordered to IRRS, IRIS, IROSS, Mixed")
                    rows = s
                def tail(r):
                    l = disp(r.labs[-1] or "").lower()
                    if re.match(r"^total$", l): return 4
                    if l.startswith("not labelled"): return 3
                    if re.match(r"^don.?t know|^no response", l) and len(l) <= 30: return 2
                    if re.match(r"^other\b", l): return 1
                    return 0
                s2 = sorted(rows, key=tail)
                if s2 != rows:
                    changed.append("'Other', 'Don't know' and unlabelled rows moved to the end of their group")
                nb += s2
            out += nb
        if self.id == "2.9":
            data = [r for r in out if r.kind == "data"]
            ti = self.col_index("Total")
            s = sorted(data, key=lambda r: -(num(r.vals[ti]) or 0))
            if s != data:
                changed.append("rows ranked by total mentions, as the footnote states")
            out = s
        for c in dict.fromkeys(changed):
            qa(self.id, c)
        self.rows = out

    # --- lookups --------------------------------------------------------
    def col_index(self, col, top=None):
        if isinstance(col, int):
            col = str(col)
        for i, c in enumerate(self.cols):
            if (c.rstrip("*") == col or c.lower() == col.lower()) and (top is None or (self.top and self.top[i] == top)):
                return i
        raise KeyError(f"{self.id}: column {col}")

    def data(self, group=None):
        return [r for r in self.rows if r.kind == "data" and (group is None or re.search(group, r.group or "", re.I))]

    def row(self, label, group=None):
        for r in self.data(group):
            if re.search(label, r.labs[-1] if r.labs[-1] else r.label, re.I) or re.search(label, r.label, re.I):
                return r
        raise KeyError(f"{self.id}: row {label} / {group}")

    def v(self, r, col, top=None):
        return num(r.vals[self.col_index(col, top)])


# ----------------------------------------------------------------------------
# 4. Text helpers
# ----------------------------------------------------------------------------
def n(x):
    if x is None:
        return "–"
    return str(int(x)) if float(x).is_integer() else f"{x:.1f}"


def pc(a, b):
    return f"{round(100 * a / b)} per cent" if b else "– per cent"


def trend(c, p, py):
    if p is None:
        return ""
    if c > p:
        return f"up from {n(p)} in {py}"
    if c < p:
        return f"down from {n(p)} in {py}"
    return f"the same as in {py}"


def top_rows(t, rows, col, k=3, exclude=r"not labelled|don't know|^other|^total|undetermined"):
    rs = [r for r in rows if not re.search(exclude, r.labs[-1] or r.label, re.I)]
    rs = [(r, t.v(r, col)) for r in rs]
    rs = [x for x in rs if x[1] is not None]
    rs.sort(key=lambda x: -x[1])
    return rs[:k]


def L_of(t, G):
    return max(t.years) if t.years else G["latest"]


def name(r):
    return re.sub(r"\s*\([^)]*\)", "", lc(disp(r.labs[-1] or r.label))).rstrip("*")


# ----------------------------------------------------------------------------
# 5. Findings and charts, per table. Each returns (sentences, chart or None).
#    chart = ("line", caption, years, [(label, [values])])
#          | ("hbar", caption, [(label, value)], suffix)
# ----------------------------------------------------------------------------
def f_1_1(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    cu = t.row(r"^Overall Country-Led Examples Using"); ca = t.row(r"^Overall Country-Led Examples$")
    ia = t.row(r"^Overall Institution-Led Examples$"); iu = t.row(r"^Institution-Led Examples Using")
    s = [f"In {L}, {n(t.v(cu, L))} country-led examples reported using the Recommendations, {trend(t.v(cu, L), t.v(cu, P), P)}.",
         f"Country-led examples overall reached {n(t.v(ca, L))}, {trend(t.v(ca, L), t.v(ca, P), P)}, so {pc(t.v(cu, L), t.v(ca, L))} of them used the Recommendations.",
         f"Institution-led examples numbered {n(t.v(ia, L))}; {n(t.v(iu, L))} of them ({pc(t.v(iu, L), t.v(ia, L))}) used the Recommendations.",
         f"From {t.years[0]} to {L}, GAIN recorded {n(t.v(ca, 'Total'))} country-led and {n(t.v(ia, 'Total'))} institution-led examples."]
    ser = [(lab, [t.v(r, y) for y in t.years]) for lab, r in
           [("Country-led, all", ca), ("Country-led, using", cu), ("Institution-led, all", ia), ("Institution-led, using", iu)]]
    return s, ("line", f"Examples by lead and use of the Recommendations, {t.years[0]}–{L}", t.years, ser)


def rec_phrase(x):
    return "mixed use was most common" if x == "Mixed" else f"the {x} were used most"


def f_1_2(t, G):
    L = L_of(t, G)
    ov = t.data("^Overall")
    get = {r.labs[-1]: t.v(r, L) for r in ov}
    cl = top_rows(t, t.data("^Country"), L, 1)[0]; il = top_rows(t, t.data("^Institution"), L, 1)[0]
    tt = top_rows(t, ov, "Total", 1)[0]
    s = [f"In {L}, {n(get.get('IRRS'))} examples used the IRRS, {n(get.get('IRIS'))} the IRIS and {n(get.get('IROSS'))} the IROSS; {n(get.get('Mixed'))} combined more than one set.",
         f"Among country-led examples, {rec_phrase(cl[0].labs[-1])} ({n(cl[1])}); among institution-led examples, {rec_phrase(il[0].labs[-1])} ({n(il[1])}).",
         f"Since {t.years[0]}, the {tt[0].labs[-1]} account for the most examples ({n(tt[1])})." if tt[0].labs[-1] != "Mixed" else f"Since {t.years[0]}, mixed use accounts for the most examples ({n(tt[1])})."]
    items = [(disp(r.labs[-1]), t.v(r, L)) for r in ov]
    return s, ("hbar", f"All examples by Recommendations used, {L}", items, "")


def f_1_3(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    tot = t.row("^Total$", "^Overall"); ov = [r for r in t.data("^Overall") if r is not tot]
    tp = top_rows(t, ov, L, 2)
    clt = t.row("^Total$", "^Country"); ilt = t.row("^Total$", "^Institution")
    s = [f"In {L}, {n(t.v(tot, L))} examples used more than one set of Recommendations, {trend(t.v(tot, L), t.v(tot, P), P)}.",
         f"The most common combination was {disp(tp[0][0].labs[-1])} ({n(tp[0][1])}), followed by {disp(tp[1][0].labs[-1])} ({n(tp[1][1])}).",
         f"Of these examples, {n(t.v(clt, L))} were country-led and {n(t.v(ilt, L))} institution-led."]
    return s, ("hbar", f"Combinations used, all examples, {L}", [(disp(r.labs[-1]), t.v(r, L)) for r in ov], "")


def _sources(t, L, main):
    cu = [r for r in t.data("^Country") if r.labs[0].startswith("Using")]
    iu = [r for r in t.data("^Institution") if r.labs[0].startswith("Using")]
    a = top_rows(t, cu, L, 3, r"^$"); b = top_rows(t, iu, L, 1, r"^$")
    what = "main source" if main else "sources"
    s = [f"In {L}, country-led examples using the Recommendations most often reported {name(a[0][0])} ({n(a[0][1])}), {name(a[1][0])} ({n(a[1][1])}) and {name(a[2][0])} ({n(a[2][1])}) as their {what}.",
         f"Among institution-led examples using the Recommendations, {name(b[0][0])} led ({n(b[0][1])})."]
    return s, cu


def f_1_4_a(t, G):
    L = L_of(t, G)
    s, cu = _sources(t, L, False)
    s.append("An example can report more than one data source or tool, so the figures add up to more than the number of examples.")
    return s, ("hbar", f"Country-led examples using the Recommendations, by source, {L}", [(disp(r.labs[-1]), t.v(r, L)) for r in cu], "")


def f_1_4_b(t, G):
    L = L_of(t, G)
    s, cu = _sources(t, L, True)
    tot = sum(t.v(r, L) or 0 for r in t.data("^Country"))
    s.append(f"Each example has one main source, so the {n(tot)} country-led examples in this table are each counted once.")
    return s, ("hbar", f"Country-led examples using the Recommendations, by main source, {L}", [(disp(r.labs[-1]), t.v(r, L)) for r in cu], "")


def f_1_5(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    tot = t.row("^Total$"); regs = [r for r in t.data() if r is not tot]
    tp = top_rows(t, regs, L, 2)
    s = [f"In {L}, {n(t.v(tot, L))} countries reported a country-led example using the Recommendations, {trend(t.v(tot, L), t.v(tot, P), P)}.",
         f"{disp(tp[0][0].labs[-1])} had the most countries ({n(tp[0][1])}), followed by {disp(tp[1][0].labs[-1])} ({n(tp[1][1])}).",
         f"The total column adds up countries across rounds ({n(t.v(tot, 'Total'))}), so a country that reported in several rounds is counted more than once."]
    return s, ("line", f"Countries reporting, {t.years[0]}–{L}", t.years, [("Countries", [t.v(tot, y) for y in t.years])])


def f_1_6(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    ov = t.data("^Overall"); us = t.data("Using")
    sa = sum(t.v(r, L) for r in ov); su = sum(t.v(r, L) for r in us)
    tp = top_rows(t, ov, L, 2)
    rise = max(ov, key=lambda r: t.v(r, L) - t.v(r, P))
    s = [f"In {L}, {n(sa)} country-led examples were reported, most of them from {disp(tp[0][0].labs[-1])} ({n(tp[0][1])}) and {disp(tp[1][0].labs[-1])} ({n(tp[1][1])}).",
         f"Of these, {n(su)} ({pc(su, sa)}) used the Recommendations.",
         f"The largest rise from {P} was in {disp(rise.labs[-1])}, from {n(t.v(rise, P))} to {n(t.v(rise, L))} examples."]
    return s, ("hbar", f"All country-led examples by region, {L}", [(disp(r.labs[-1]), t.v(r, L)) for r in ov], "")


def f_1_7_a(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    ex, cy, cu = t.row("^Examples"), t.row("that year"), t.row("cumulative")
    s = [f"By {L}, {n(t.v(cu, L))} countries had reported at least one country-led example using the Recommendations since {t.years[0]}.",
         f"{n(t.v(cu, L) - t.v(cu, P))} of them reported such an example for the first time in {L}.",
         f"In {L} alone, {n(t.v(cy, L))} countries reported {n(t.v(ex, L))} examples; the number of countries was {trend(t.v(cy, L), t.v(cy, P), P).replace('up from', 'up from').replace('the same as in', 'unchanged from')}."]
    ser = [("Countries, cumulative", [t.v(cu, y) for y in t.years]), ("Countries that year", [t.v(cy, y) for y in t.years])]
    return s, ("line", f"Countries using the Recommendations, {t.years[0]}–{L}", t.years, ser)


def f_1_7_b(t, G):
    L = L_of(t, G)
    cu, cy = t.row("cumulative"), t.row("that year")
    c, sv, ad = t.row("census"), t.row("survey"), t.row("administrative")
    s = [f"By {L}, {n(t.v(cu, L))} countries had used the Recommendations in a census, national survey or administrative data source since {t.years[0]}.",
         f"In {L}, {n(t.v(cy, L))} countries did so: {n(t.v(ad, L))} through administrative data, {n(t.v(sv, L))} through a national survey and {n(t.v(c, L))} through a census.",
         "A country can use more than one source, so these figures add up to more than the number of countries."]
    ser = [("Administrative data", [t.v(ad, y) for y in t.years]), ("National survey", [t.v(sv, y) for y in t.years]), ("Census", [t.v(c, y) for y in t.years])]
    return s, ("line", f"Countries by type of source, {t.years[0]}–{L}", t.years, ser)


def f_1_7_c(t, G):
    tot = t.row("^Total$"); cs = [r for r in t.data() if r is not tot]
    a = top_rows(t, cs, "Examples", 2, r"^Total$")
    s = [f"From {G['first']} to {G['latest']}, {n(t.v(tot, 'Examples'))} GAIN examples came from {len(cs)} countries in the Arab States region; {n(t.v(tot, 'Country-led'))} were country-led.",
         f"{a[0][0].labs[0]} reported the most examples ({n(a[0][1])}), followed by {a[1][0].labs[0]} ({n(a[1][1])}).",
         f"{n(t.v(tot, 'Refugees'))} examples covered refugees, {n(t.v(tot, 'IDPs'))} internally displaced people (IDPs) and {n(t.v(tot, 'Stateless'))} stateless people; an example can cover more than one group."]
    return s, ("hbar", f"Examples by country, {G['first']}–{G['latest']}", [(r.labs[0], t.v(r, "Examples")) for r in cs], "")


def f_2_1(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    tot = t.row("^Total$", "^Overall"); ov = [r for r in t.data("^Overall") if r is not tot]
    ut = t.row("^Total$", "Using")
    g = {r.labs[-1]: t.v(r, L) for r in ov}
    s = [f"In {L}, {n(t.v(tot, L))} institution-led examples were reported, {trend(t.v(tot, L), t.v(tot, P), P)}.",
         f"{n(g.get('Country'))} were national, {n(g.get('Regional'))} regional and {n(g.get('Global'))} global.",
         f"{n(t.v(ut, L))} institution-led examples ({pc(t.v(ut, L), t.v(tot, L))}) used the Recommendations."]
    return s, ("hbar", f"Institution-led examples by level, {L}", [(disp(r.labs[-1]), t.v(r, L)) for r in ov], "")


def f_2_2(t, G):
    L = L_of(t, G)
    def pair(g):
        rs = [r for r in t.data(g) if r.labs[0].startswith("Using")]
        inc = sum(t.v(r, L) for r in rs if "National" in r.labs[-1]); tot = sum(t.v(r, L) for r in rs)
        return inc, tot, rs
    a, b, ra = pair("^Country"); c, d, rb = pair("^Institution")
    s = [f"In {L}, {n(a)} of {n(b)} country-led census, survey and administrative data examples using the Recommendations ({pc(a, b)}) also covered the national population.",
         f"For institution-led examples using the Recommendations, the figure was {n(c)} of {n(d)} ({pc(c, d)}).",
         "The other examples covered forcibly displaced and stateless people only."]
    items = [("Country-led: " + lc(disp(r.labs[-1])), t.v(r, L)) for r in ra] + [("Institution-led: " + lc(disp(r.labs[-1])), t.v(r, L)) for r in rb]
    return s, ("hbar", f"Examples using the Recommendations, by population covered, {L}", items, "")


def _policy(t, G, what):
    L = G["latest"]
    ov = t.data("^Overall")
    yes = sum(t.v(r, "Yes") for r in ov); tot = sum(t.v(r, "Total") for r in ov); na = sum(t.v(r, "No answer") for r in ov)
    sh = [(r, 100 * t.v(r, "Yes") / t.v(r, "Total")) for r in ov if t.v(r, "Total")]
    best = max(sh, key=lambda x: (x[1], t.v(x[0], "Total")))
    s = [f"In {L}, respondents for {n(yes)} of {n(tot)} examples using the Recommendations ({pc(yes, tot)}) knew of a policy use of the data.",
         f"The share was highest for {name(best[0])} ({round(best[1])} per cent of {n(t.v(best[0], 'Total'))} examples).",
         f"For {n(na)} examples there was no answer."]
    return s, ("hbar", f"Share aware of a policy use, by {what}, {L} (%)", [(disp(r.labs[-1]), round(v)) for r, v in sh], "%")


def f_2_3(t, G):
    return _policy(t, G, "Recommendations used")


def f_2_4(t, G):
    return _policy(t, G, "main data source")


def f_2_5(t, G):
    L = G["latest"]
    rs = t.data()
    ci = [i for i, c in enumerate(t.cols) if c == "Total"]
    def tops(i):
        x = [(r, num(r.vals[i])) for r in rs if not re.search(r"don't know|^other", r.labs[0], re.I)]
        return sorted(x, key=lambda z: -z[1])
    c, i_ = tops(ci[0]), tops(ci[1])
    s = [f"Country-led examples most often used the {lc(disp(c[0][0].labs[0]))} component ({n(c[0][1])} mentions), followed by {lc(disp(c[1][0].labs[0]))} ({n(c[1][1])}).",
         f"Institution-led examples showed the same pattern: {lc(disp(i_[0][0].labs[0]))} ({n(i_[0][1])}) and {lc(disp(i_[1][0].labs[0]))} ({n(i_[1][1])}).",
         "An example can use more than one component and more than one set of Recommendations, so the counts are mentions, not examples."]
    return s, ("hbar", "Country-led examples: mentions by component", [(disp(r.labs[0]), v) for r, v in c[:8]], "")


def _challenges(t, G, faced_label):
    L, P = L_of(t, G), L_of(t, G) - 1
    f, no, nr = t.row("^Challenges faced"), t.row("^No challenges"), t.row("^No response")
    types = [r for r in t.data("^Overall") if r not in (f, no, nr)]
    tp = top_rows(t, types, L, 3)
    s = [f"In {L}, {n(t.v(f, L))} examples reported challenges {faced_label}, {n(t.v(no, L))} reported none and {n(t.v(nr, L))} gave no answer or did not know.",
         f"The most common challenge was {name(tp[0][0])} ({n(tp[0][1])}, {trend(t.v(tp[0][0], L), t.v(tp[0][0], P), P)}).",
         f"It was followed by {name(tp[1][0])} ({n(tp[1][1])}) and {name(tp[2][0])} ({n(tp[2][1])}).",
         ]
    items = [(disp(r.labs[-1]), t.v(r, L)) for r, _ in top_rows(t, types, L, 10)]
    return s, ("hbar", f"Types of challenge, all examples, {L}", items, "")


def f_2_6(t, G):
    s, c = _challenges(t, G, "in implementation")
    s.append("An example can report more than one challenge.")
    return s, c


def f_2_7(t, G):
    return _challenges(t, G, "in applying the Recommendations")


def f_2_8(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    a, w = t.row("^Total Country-Led Projects$"), t.row("with Partnerships$")
    io, no, ac = t.row("^International organization"), t.row("^National organization"), t.row("^Academia")
    s = [f"In {L}, {n(t.v(w, L))} of {n(t.v(a, L))} country-led examples ({pc(t.v(w, L), t.v(a, L))}) involved a partnership, {trend(t.v(w, L), t.v(w, P), P)}.",
         f"Partnerships with international organizations were reported in {n(t.v(io, L))} examples and with national organizations in {n(t.v(no, L))}.",
         f"Only {n(t.v(ac, L))} examples involved academia."]
    ser = [("All country-led", [t.v(a, y) for y in t.years]), ("With partnerships", [t.v(w, y) for y in t.years])]
    return s, ("line", f"Country-led examples with partnerships, {t.years[0]}–{L}", t.years, ser)


SHORT = {"Mentions of UNHCR": "UNHCR", "Mentions of IOM": "IOM", "Mentions of JDC": "the JDC",
         "Mentions of UNFPA": "UNFPA", "Mentions of World Bank": "the World Bank"}


def f_2_9(t, G):
    L = L_of(t, G)
    rs = t.data()
    a = sorted(rs, key=lambda r: -t.v(r, L))
    tt = max(rs, key=lambda r: t.v(r, "Total"))
    sh = lambda r: SHORT.get(r.labs[0], disp(r.labs[0]))
    s = [f"In {L}, {sh(a[0])} was the partner mentioned most often in country-led examples ({n(t.v(a[0], L))}), followed by {sh(a[1])} ({n(t.v(a[1], L))}) and {sh(a[2])} ({n(t.v(a[2], L))}).",
         f"Over {t.years[0]}–{L}, {sh(tt)} was mentioned {n(t.v(tt, 'Total'))} times in all.",
         "IOM is the International Organization for Migration, UNFPA the United Nations Population Fund and the JDC the World Bank–UNHCR Joint Data Center on Forced Displacement."]
    return s, ("hbar", f"Mentions by partner, {L}", [(sh(r)[0].upper() + sh(r)[1:], t.v(r, L)) for r in a], "")


def f_2_10(t, G):
    rs = t.data()
    dur = [c for c in t.cols if c != "Total"]
    sums = [(disp(c), sum(num(r.vals[i]) or 0 for r in rs)) for i, c in enumerate(t.cols) if c != "Total"]
    best = max(sums, key=lambda x: x[1])
    srv = t.row("^Survey$", "^Country")
    s = [f"Across all data sources, the most common expected duration was {lc(best[0])} ({n(best[1])} source mentions).",
         f"For country-led surveys using the Recommendations, {n(t.v(srv, dur[0]))} of {n(t.v(srv, 'Total'))} were expected to finish within a year.",
         "An example can report more than one data source, so the counts are source mentions, not examples."]
    return s, ("hbar", "Expected duration, all source mentions", sums, "")


def f_3_1(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    ov = t.data("^Overall")
    tot = sum(t.v(r, L) for r in ov)
    gen, mig = t.row("^Generic", "^Overall"), t.row("^Migration and displacement", "^Overall")
    s = [f"In {L}, {n(t.v(gen, L))} of {n(tot)} examples ({pc(t.v(gen, L), tot)}) came from respondents whose job title did not show whether migration and displacement were in scope.",
         f"Titles with migration and displacement in scope fell to {n(t.v(mig, L))}, {trend(t.v(mig, L), t.v(mig, P), P)}, while generic focal-point titles rose from {n(t.v(gen, P))}.",
         "The change mostly reflects how job titles could be classified, not a change in who responds."]
    return s, ("hbar", f"All examples by respondent's position, {L}", [(disp(r.labs[-1]), t.v(r, L)) for r in ov], "")


def f_3_2(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    src, idq = t.row("^Survey and census sources$"), t.row("using identification")
    qs = [r for r in t.data("^Overall") if r not in (src, idq)]
    tp = top_rows(t, qs, L, 2)
    s = [f"In {L}, {n(t.v(idq, L))} of {n(t.v(src, L))} survey and census sources ({pc(t.v(idq, L), t.v(src, L))}) used identification questions, {trend(t.v(idq, L), t.v(idq, P), P)}.",
         f"The most common questions asked whether people were {lc(disp(tp[0][0].labs[-1]))} ({n(tp[0][1])}) and about {lc(disp(tp[1][0].labs[-1]))} ({n(tp[1][1])}).",
         "A source can use more than one identification question."]
    return s, ("hbar", f"Identification questions used, all examples, {L}", [(disp(r.labs[-1]), t.v(r, L)) for r, _ in top_rows(t, qs, L, 10)], "")


def f_4_1(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    seen, no = t.row("^Publications Seen"), t.row("^No Publications")
    pubs = [r for r in t.data() if r not in (seen, no) and not re.search(r"^No Response|^ACT|^Other|^Don", r.labs[0], re.I)]
    g = {r.labs[0].split()[0]: t.v(r, L) for r in pubs}
    s = [f"In {L}, respondents for {n(t.v(seen, L))} examples had seen or received EGRISS publications, {trend(t.v(seen, L), t.v(seen, P), P)}; for {n(t.v(no, L))} they had not.",
         f"The IRRS ({n(g.get('IRRS'))}) and the IRIS ({n(g.get('IRIS'))}) were seen most often, followed by the IROSS ({n(g.get('IROSS'))}).",
         "A respondent can report more than one publication."]
    return s, ("hbar", f"Publications seen or received, {L}", [(disp(r.labs[0]), t.v(r, L)) for r in sorted(pubs, key=lambda r: -t.v(r, L))], "")


def f_4_2(t, G):
    L, P = L_of(t, G), L_of(t, G) - 1
    yes, no, nr = t.row("Had an Impact"), t.row("Did Not Have"), t.row("^No Response")
    imp = [r for r in t.data() if r not in (yes, no, nr) and not re.search(r"^ACT|^Other|^Don", r.labs[0], re.I)]
    tp = top_rows(t, imp, L, 2)
    tot = t.v(yes, L) + t.v(no, L) + t.v(nr, L)
    s = [f"In {L}, respondents for {n(t.v(yes, L))} of {n(tot)} examples ({pc(t.v(yes, L), tot)}) said EGRISS publications had an impact on their work, {trend(t.v(yes, L), t.v(yes, P), P)}.",
         f"The impact most often reported was that publications {lc(disp(tp[0][0].labs[0]))} ({n(tp[0][1])}), followed by {lc(disp(tp[1][0].labs[0]))} ({n(tp[1][1])}).",
         f"Only {n(t.v(no, L))} said the publications had no impact."]
    return s, ("hbar", f"Type of impact reported, {L}", [(disp(r.labs[0]), t.v(r, L)) for r in sorted(imp, key=lambda r: -t.v(r, L))], "")


def f_5_1(t, G):
    tot = t.row("^Total$")
    T, R = t.v(tot, "Total"), t.v(tot, "Reported")
    st, io = t.row("^States$"), t.row("^International Organizations$")
    s = [f"Of {n(T)} Global Refugee Forum (GRF) pledges on statistical inclusion, {n(R)} have a reported status.",
         f"{n(t.v(tot, 'Implementation (In progress)'))} are being implemented, {n(t.v(tot, 'Completed (Fulfilled)'))} are completed and {n(t.v(tot, 'Planning stage'))} are at the planning stage.",
         f"States made {n(t.v(st, 'Total'))} of the pledges and international organizations {n(t.v(io, 'Total'))}."]
    items = [("Planning stage", t.v(tot, "Planning stage")), ("In progress", t.v(tot, "Implementation (In progress)")),
             ("Completed", t.v(tot, "Completed (Fulfilled)")), ("No update available", T - R)]
    return s, ("hbar", "All GRF pledges on statistical inclusion, by status", items, "")


def f_5_2(t, G):
    L = L_of(t, G)
    ov = t.data("^Overall")
    g = {r.labs[-1]: t.v(r, L) for r in ov}
    lk = t.row("^GAIN Examples Linked", "^Country"), t.row("^GAIN Examples Linked", "^Institution")
    s = [f"In {L}, {n(g['GAIN Examples Linked to GRF Pledge'])} examples were linked to a Global Refugee Forum (GRF) pledge on statistical inclusion, {n(g['GAIN Examples Not Linked to GRF Pledge'])} were not and for {n(g[next(k for k in g if k.startswith(chr(68)))])} it was not known.",
         f"{n(t.v(lk[1], L))} of the linked examples were institution-led and {n(t.v(lk[0], L))} country-led."]
    return s, ("hbar", f"All examples by link to a GRF pledge, {L}", [(disp(r.labs[-1]), t.v(r, L)) for r in ov], "")


def f_6_1(t, G):
    col = t.cols[0]
    rs = t.data()
    srcs = {}
    for r in rs:
        srcs[r.labs[-1]] = srcs.get(r.labs[-1], 0) + t.v(r, col)
    tot = sum(srcs.values())
    a = sorted(srcs.items(), key=lambda x: -x[1])
    nss = t.data("NSS")
    nt = sum(t.v(r, col) for r in nss); nb = max(nss, key=lambda r: t.v(r, col))
    L = G["latest"]
    s = [f"Respondents reported {n(tot)} future examples planned for {L}–{L + 1}.",
         f"The most common main sources were {lc(disp(a[0][0]))} ({n(a[0][1])}) and {lc(disp(a[1][0]))} ({n(a[1][1])}).",
         f"National statistical systems planned {n(nt)} examples, {n(t.v(nb, col))} of them based on {lc(disp(nb.labs[-1]))}."]
    return s, ("hbar", "Future examples by main source, all leads", [(disp(k), v) for k, v in a], "")


def f_6_2(t, G):
    pop = t.data("Population"); reg = t.data("Region"); lead = t.data("Lead")
    tot = sum(t.v(r, "Total") for r in pop)
    g = {r.labs[-1]: t.v(r, "Total") for r in pop}
    rg = {r.labs[-1]: t.v(r, "Total") for r in reg}
    ld = {r.labs[-1][:7]: t.v(r, "Total") for r in lead}
    s = [f"Of {n(tot)} planned future examples, {n(g.get('Mixed'))} cover more than one population group, {n(g.get('Refugee Only'))} refugees only and {n(g.get('IDP Only'))} internally displaced people (IDPs) only.",
         f"{n(ld.get('Interna'))} are institution-led and {n(ld.get('Country'))} country-led.",
         f"Africa accounts for {n(rg.get('Africa'))} future examples, but for {n(rg.get('Other'))} the region is recorded as 'Other'."]
    return s, ("hbar", "Future examples by population group", [(disp(r.labs[-1]), t.v(r, "Total")) for r in pop], "")


FINDINGS = {k.replace("f_", "").replace("_", "."): v for k, v in globals().items() if k.startswith("f_") and callable(v)}


def generic_findings(t, G):
    r = t.data()[0]
    if t.years and len(t.years) > 1:
        L, P = t.years[-1], t.years[-2]
        return [f"In {L}, the first row ({lc(disp(r.label))}) shows {n(t.v(r, L))}, {trend(t.v(r, L), t.v(r, P), P)}."], None
    return [f"The table shows {len(t.data())} categories."], None


# ----------------------------------------------------------------------------
# 6. Titles, notes, sections
# ----------------------------------------------------------------------------
TITLES = {
    "1.1": "Examples of IRRS, IRIS and IROSS implementation, by year, {range}",
    "1.2": "Examples by Recommendations used, {range}",
    "1.3": "Examples using more than one set of Recommendations, {range}",
    "1.4.a": "All data sources and tools reported in examples, {range}",
    "1.4.b": "Main data source or tool reported in examples, {L}",
    "1.5": "Countries reporting country-led examples using the Recommendations, by region, {range}",
    "1.6": "Country-led examples by region, {range}",
    "1.7.a": "Countries using the Recommendations in country-led examples, by year and cumulative, {range}",
    "1.7.b": "Countries using the Recommendations through a census, national survey or administrative data, {range}",
    "1.7.c": "Country profile: Arab States, {G0}–{GL}",
    "2.1": "Institution-led examples by level of implementation, {range}",
    "2.2": "Inclusion of the national population in census, survey and administrative data examples, {L}",
    "2.3": "Awareness of policy use, by Recommendations used, {GL}",
    "2.4": "Awareness of policy use, by main data source, {GL}",
    "2.5": "Components of the Recommendations used most often, by example lead, {GL}",
    "2.6": "Examples facing challenges in implementation, and types of challenge, {range}",
    "2.7": "Examples facing challenges in applying the Recommendations, and types of challenge, {range}",
    "2.8": "Country-led examples with implementation partnerships, {range}",
    "2.9": "Partner organizations mentioned in country-led examples, {range}",
    "2.10": "Expected time to complete examples, by data source and use of the Recommendations",
    "3.1": "GAIN respondents by position and whether migration is in the scope of their role, {range}",
    "3.2": "Identification questions used in survey and census sources, by example lead, {range}",
    "4.1": "Visibility of EGRISS publications, {range}",
    "4.2": "Impact of EGRISS publications on example implementation, {range}",
    "5.1": "Progress on Global Refugee Forum pledges on statistical inclusion, {GL}",
    "5.2": "Links between GAIN examples and Global Refugee Forum pledges, {range}",
    "6.1": "Planned future examples by main data source or tool and example lead, {GL}–{GN}",
    "6.2": "Planned future examples by population group, region, example lead and main data source, {GL}–{GN}",
}

D_RECS = ("IRRS: International Recommendations on Refugee Statistics. IRIS: International Recommendations on "
          "IDP Statistics. IROSS: International Recommendations on Statelessness Statistics.")
D_LEAD = ("Country-led examples are led by a national statistical office or another part of the national statistical "
          "system. Institution-led examples are led by an international or civil society organization.")
D_USE = "'Using the Recommendations' means the respondent reported applying the IRRS, IRIS or IROSS in the example."
D_YEAR = "Years are GAIN rounds: each example is counted in the year it was reported."
D_S1 = "* Includes examples that did not use the Recommendations, 'don't know' and not reported."
D_S2 = "** 'Tools and other' covers strategies, guidance and toolkits, workshops and training, and other tools."
D_MULTI = "An example can be counted in more than one row."
D_DASH = "– : not applicable (the IROSS were adopted in 2023)."

NOTES = {
    "1.1": [D_RECS, D_LEAD, D_USE, "All institution-led examples include civil society-led examples.", D_YEAR],
    "1.2": [D_RECS, "'Mixed' means the example used more than one set of Recommendations (see Table 1.3). 'Undetermined' means the set used could not be identified.", D_LEAD, D_DASH],
    "1.3": [D_RECS, "Includes only examples that used more than one set of Recommendations.", D_LEAD, D_DASH],
    "1.4.a": [D_LEAD, D_USE, "Examples report all data sources and tools they use, so a single example can appear in several rows.", D_S1, D_S2, D_YEAR],
    "1.4.b": [D_LEAD, D_USE, "Each example is counted once, under its main data source or tool. Non-traditional sources have no row in this table.", D_S1, D_S2],
    "1.5": ["Countries with at least one country-led example using the Recommendations in that round. Asia and Oceania are shown together.", "The total adds countries across rounds; for distinct countries see Table 1.7.a.", D_YEAR],
    "1.6": [D_LEAD, D_USE, "Asia and Oceania are shown together.", D_YEAR],
    "1.7.a": ["Country-led examples that report using the IRRS, IRIS or IROSS. Cumulative: distinct countries in any round from 2021 to that year.", D_RECS],
    "1.7.b": ["Country-led examples using the Recommendations whose data sources include a census, a national survey or administrative data. From 2021 to 2023 examples had no single main source, so any source reported counts. Examples that are only workshops, training, guidance or strategies are left out.", "A country can use more than one source, so the 'of which' rows do not add up."],
    "1.7.c": ["Arab States: all GAIN examples, 2021–2026. IRRS, IRIS and IROSS columns count examples that report using that set of Recommendations; an example can use more than one, and can cover more than one population group.", D_RECS, "IDPs: internally displaced people. Countries with no GAIN example are not listed."],
    "2.1": ["Level of implementation: global, regional or national.", D_USE, D_YEAR],
    "2.2": [D_LEAD, D_USE, "Covers examples whose main source is a census, survey or administrative data. 'National population included' means the source also covers host communities and the wider population, not only forcibly displaced and stateless people.", D_S1],
    "2.3": [D_RECS, D_LEAD, "Policy use awareness: the respondent knows the data have informed a policy, strategy or programme."],
    "2.4": [D_LEAD, "Policy use awareness: the respondent knows the data have informed a policy, strategy or programme.", D_S2],
    "2.5": [D_RECS, D_LEAD, "Counts are mentions: an example can use several components of several sets of Recommendations."],
    "2.6": [D_LEAD, "An example can report more than one type of challenge. The question was first asked in 2023; this table shows 2024 onwards.", D_YEAR],
    "2.7": [D_LEAD, "Challenges in applying the IRRS, IRIS or IROSS. An example can report more than one type of challenge.", D_RECS, D_YEAR],
    "2.8": ["Partnerships in country-led examples, by type of partner and by region.", "* The 2024 method was revised; figures differ from those published in 2025.", D_YEAR],
    "2.9": ["Number of country-led examples that mention each partner organization. Rows are ranked by total mentions.", "Mentions in languages other than English are included from this edition.", D_YEAR],
    "2.10": ["Expected time from reporting to completion of the example, by data source.", D_S1, D_S2, "An example can report more than one data source.", "The totals match Table 1.4.a, so this table covers all GAIN rounds, not only the latest."],
    "3.1": ["Position categories are based on the job title the respondent gave. Whether migration and displacement are in scope is inferred from the title where possible.", "The method for earlier rounds has been revised.", D_YEAR],
    "3.2": ["Covers survey and census sources only. The question was first asked in 2024. A source can use more than one identification question.", D_YEAR],
    "4.1": ["EGRISS publications that respondents saw or received. A respondent can report more than one publication. The question was first asked in 2023; this table shows 2024 onwards.", D_RECS, D_YEAR],
    "4.2": ["Impact of EGRISS publications on the respondent's work. A respondent can report more than one type of impact. The question was first asked in 2024; this table shows 2025 onwards.", D_YEAR],
    "5.1": ["Global Refugee Forum (GRF) pledges on statistical inclusion, by status, source of the update, region and type of pledging entity. 'Status reported' is the sum of planning, in progress and completed. The total includes pledges with no update."],
    "5.2": ["Whether a GAIN example is linked to a GRF pledge on statistical inclusion made by the same organization.", "* 2025 figures were compiled by hand."],
    "6.1": ["Future examples that respondents plan to start, by main data source or tool and type of lead."],
    "6.2": ["Future examples by population group, region, lead and main data source. 'Mixed' covers more than one population group. IDPs: internally displaced people."],
}

SECTION_INTRO = {
    "1": "How many examples of statistical work on refugees, asylum-seekers, internally displaced people (IDPs) and stateless people were reported each year, which Recommendations they used, which data sources they drew on and where they came from.",
    "2": "A closer look at the examples: the level at which institution-led work takes place, whether the national population is covered, policy use, the components of the Recommendations used, challenges, partnerships and expected duration.",
    "3": "Who responds to GAIN, and how surveys and censuses identify forcibly displaced and stateless people.",
    "4": "Whether respondents saw EGRISS publications, and what difference the publications made to their work.",
    "5": "Progress on pledges on statistical inclusion made at the Global Refugee Forum (GRF), and how GAIN examples link to them.",
    "6": "Examples that national statistical systems and international and civil society organizations plan to start next.",
}


def annual_ref(foot, L):
    m = re.search(r"supports (Figure \d+)(?: on page (\d+))?", foot)
    if m:
        return f"Used in the EGRISS Annual Report {L}: {m.group(1)}" + (f", page {m.group(2)}." if m.group(2) else ".")
    m = re.search(r"supports analysis on page (\d+)", foot)
    if m:
        return f"Used in the EGRISS Annual Report {L}: text on page {m.group(1)}."
    if re.search(r"not (featured )?in the", foot, re.I):
        return f"Not used in the EGRISS Annual Report {L}."
    return ""


def check_footnote(t, L):
    f = t.footnote
    if not f:
        qa(t.id, "no footnote")
        return
    for y in re.findall(r"\b(20\d\d)\b", f):
        pass
    if re.search(r"replicated above", f):
        qa(t.id, "footnote says the figure is 'replicated above', but no figure is in the tables file")
    if re.search(r"\bNOT\b", f):
        qa(t.id, "footnote uses capitals ('NOT')")
    if "`" in f:
        qa(t.id, "footnote contains code text with backticks: " + re.search(r"`[^`]*`", f).group())
    m = re.search(r"first introduced in GAIN in (20\d\d)", f)
    if m and t.years and int(m.group(1)) != min(t.years):
        qa(t.id, f"footnote says the question was first introduced in {m.group(1)}, but the table starts in {min(t.years)}")
    if m is None and re.search(r"\b2024 data\b", f) and t.years and 2024 not in t.years:
        qa(t.id, "footnote refers to 2024 data, but the table has no 2024 column")
    if "both international or CSO" in f:
        qa(t.id, "footnote wording 'both international or CSO' (ungrammatical, acronym not spelled out)")


# ----------------------------------------------------------------------------
# 7. SVG charts
# ----------------------------------------------------------------------------
KEEP_ORDER = {"1.2", "2.1", "2.2", "2.10", "5.1", "5.2", "1.7.c"}


def esc(s):
    return html.escape(str(s), quote=True)


def nice_max(v):
    if v <= 0:
        return 1
    e = 10 ** math.floor(math.log10(v))
    for m in (1, 1.2, 1.5, 2, 2.5, 3, 4, 5, 6, 8, 10):
        if m * e >= v:
            return m * e
    return 10 * e


def wrap(s, k):
    words, lines, cur = s.split(), [], ""
    for w in words:
        if len(cur) + len(w) + (1 if cur else 0) > k and cur:
            lines.append(cur); cur = w
        else:
            cur = (cur + " " + w).strip()
    if cur:
        lines.append(cur)
    return lines


def svg_line(years, series, W=340):
    l, r, tp, b = 30, 26, 10, 22
    H0 = 150
    legend_rows = math.ceil(len(series) / 2)
    H = H0 + legend_rows * 13 + 4
    vals = [v for _, vs in series for v in vs if v is not None]
    raw = (max(vals) if vals else 1) / 4
    e = 10 ** math.floor(math.log10(raw)) if raw > 0 else 1
    step = max(1, next(m * e for m in (1, 2, 2.5, 5, 10) if m * e >= raw))
    if step != int(step):
        step = math.ceil(step)
    nt = max(2, math.ceil((max(vals) if vals else 1) / step))
    ym = step * nt
    pw, ph = W - l - r, H0 - tp - b
    x = lambda i: l + (pw * i / (len(years) - 1) if len(years) > 1 else pw / 2)
    y = lambda v: tp + ph - ph * v / ym
    o = [f'<svg viewBox="0 0 {W} {H}" width="100%" role="img" xmlns="http://www.w3.org/2000/svg" font-family="Arial, Helvetica, sans-serif">']
    for k in range(nt + 1):
        v = step * k
        o.append(f'<line x1="{l}" x2="{W - r}" y1="{y(v):.1f}" y2="{y(v):.1f}" stroke="#e1e6ee" stroke-width="0.6"/>')
        o.append(f'<text x="{l - 4}" y="{y(v) + 3:.1f}" font-size="8" fill="#5b6478" text-anchor="end">{n(v)}</text>')
    for i, yr in enumerate(years):
        o.append(f'<text x="{x(i):.1f}" y="{H0 - b + 12}" font-size="8" fill="#5b6478" text-anchor="middle">{yr}</text>')
    for si, (lab, vs) in enumerate(series):
        c = SERIES[si % 4]
        pts = [(x(i), y(v)) for i, v in enumerate(vs) if v is not None]
        dash = ' stroke-dasharray="3 2"' if si % 2 == 1 else ""
        o.append(f'<polyline fill="none" stroke="{c}" stroke-width="1.8"{dash} points="{" ".join(f"{a:.1f},{b_:.1f}" for a, b_ in pts)}"/>')
        for a, b_ in pts:
            o.append(f'<circle cx="{a:.1f}" cy="{b_:.1f}" r="2" fill="{c}"/>')
        if pts:
            o.append(f'<text x="{pts[-1][0] + 4:.1f}" y="{pts[-1][1] + 3:.1f}" font-size="8" font-weight="bold" fill="{c}">{n(vs[-1])}</text>')
    for si, (lab, _) in enumerate(series):
        cx = l + (si % 2) * (pw / 2)
        cy = H0 + 4 + (si // 2) * 13
        c = SERIES[si % 4]
        dash = ' stroke-dasharray="3 2"' if si % 2 == 1 else ""
        o.append(f'<line x1="{cx}" x2="{cx + 14}" y1="{cy + 4}" y2="{cy + 4}" stroke="{c}" stroke-width="2"{dash}/>')
        o.append(f'<text x="{cx + 18}" y="{cy + 7}" font-size="8" fill="#333">{esc(lab)}</text>')
    o.append("</svg>")
    return "".join(o), H


def svg_hbar(items, suffix="", W=340, keep_order=False):
    items = [(a, b) for a, b in items if b is not None]
    if not keep_order:
        items = sorted(items, key=lambda x: -x[1])
    items = items[:10]
    labw, rh = 132, 17
    rows = [wrap(a, 30)[:2] for a, _ in items]
    H = len(items) * rh + 6
    vm = max([b for _, b in items] + [1])
    bw = W - labw - 30
    o = [f'<svg viewBox="0 0 {W} {H}" width="100%" role="img" xmlns="http://www.w3.org/2000/svg" font-family="Arial, Helvetica, sans-serif">']
    o.append(f'<line x1="{labw}" x2="{labw}" y1="0" y2="{H - 3}" stroke="#c8d0dc" stroke-width="0.6"/>')
    for i, ((lab, v), lines) in enumerate(zip(items, rows)):
        y0 = 3 + i * rh
        w = bw * v / vm
        c = NAVY if i == 0 else BLUE
        o.append(f'<rect x="{labw}" y="{y0 + 2}" width="{max(w, 0.5):.1f}" height="{rh - 6}" fill="{c}" rx="1"/>')
        o.append(f'<text x="{labw + w + 3:.1f}" y="{y0 + rh / 2 + 3:.1f}" font-size="8" fill="#1f2937">{n(v)}{suffix}</text>')
        if len(lines) == 1:
            o.append(f'<text x="{labw - 4}" y="{y0 + rh / 2 + 3:.1f}" font-size="8" fill="#333" text-anchor="end">{esc(lines[0])}</text>')
        else:
            l2 = lines[1] + ("…" if len(wrap(lab, 30)) > 2 else "")
            o.append(f'<text x="{labw - 4}" y="{y0 + 7.5:.1f}" font-size="7.5" fill="#333" text-anchor="end">{esc(lines[0])}</text>')
            o.append(f'<text x="{labw - 4}" y="{y0 + 15:.1f}" font-size="7.5" fill="#333" text-anchor="end">{esc(l2)}</text>')
    o.append("</svg>")
    return "".join(o), H


def svg_cover(years, counts):
    W, H, T = 300, 110, 16
    vm = max(counts) or 1
    bw = W / len(years)
    o = [f'<svg viewBox="0 -{T} {W} {H + 16 + T}" width="100%" xmlns="http://www.w3.org/2000/svg" font-family="Arial, Helvetica, sans-serif">']
    for i, (yr, c) in enumerate(zip(years, counts)):
        h = H * c / vm
        col = TEAL if i == len(years) - 1 else "#3b71b3"
        o.append(f'<rect x="{i * bw + 6:.1f}" y="{H - h:.1f}" width="{bw - 12:.1f}" height="{h:.1f}" fill="{col}"/>')
        o.append(f'<text x="{i * bw + bw / 2:.1f}" y="{H - h - 4:.1f}" font-size="10" fill="#fff" text-anchor="middle">{c}</text>')
        o.append(f'<text x="{i * bw + bw / 2:.1f}" y="{H + 12}" font-size="9" fill="#c9d6ea" text-anchor="middle">{yr}</text>')
    o.append("</svg>")
    return "".join(o)


# ----------------------------------------------------------------------------
# 8. Layout: height estimates (mm) and page splitting
# ----------------------------------------------------------------------------
CONTENT_H = 297 - 22 - 20   # sheet height minus top/bottom padding
CONTENT_W = 210 - 32
PT = 0.3528                 # mm per point


def lines_for(text, width_mm, pt):
    cpl = max(4, int(width_mm / (pt * PT * 0.52)))
    return max(1, sum(max(1, math.ceil(len(p) / cpl)) for p in [text]))


def table_font(t):
    nrows = len(t.rows)
    nv = len(t.cols)
    if nrows > 34 or nv >= 9:
        return 7.2
    if nrows > 24 or nv >= 8:
        return 7.6
    return 8.2


def label_cols(t):
    """displayed label columns -> index into r.labs"""
    return [0, 1] if t.nlab == 3 else [len(t.rows[0].labs) - 1 if t.rows else 0]


def col_widths(t, pt):
    cw = pt * PT * 0.5
    keep = t.id == "1.7.c"
    data = [r for r in t.rows if r.kind == "data"]
    labw = []
    for j in label_cols(t):
        texts = [disp(r.labs[j] if j < len(r.labs) else "", keep) for r in data if not (t.nlab >= 2 and r.group is None)]
        m = max([len(x) for x in texts] + [8])
        labw.append(min(75, max(24, m * cw + 3)))
    valw = []
    for i, c in enumerate(t.cols):
        vals = [r.vals[i] for r in data]
        text = any(v and not NUM.match(v) and v != "-" for v in vals)
        hw = max(len(w) for w in (disp(c) or "x").split()) * cw * 1.3 + 2.8
        vw = max(len(v) for v in vals + ["0"]) * cw + 2.6
        valw.append(min(40, max(26, vw * 0.55)) if text else min(26 if len(t.cols) <= 3 else 20, max(26 if len(t.cols) <= 3 else 10, hw, vw)))
    total = sum(labw) + sum(valw)
    if total > CONTENT_W:
        over = total - CONTENT_W
        room = sum(w - 24 for w in labw)
        if room > 0:
            cut = min(over, room)
            labw = [w - cut * (w - 24) / room for w in labw]
            over -= cut
        if over > 0:
            valw = [w * (sum(valw) - over) / sum(valw) for w in valw]
    else:
        labw[-1] += CONTENT_W - total
    return labw, valw


def row_h(t, r, pt, widths):
    labw, valw = widths
    lh = pt * PT * 1.22
    pad = 1.5
    if r.kind == "sub":
        return lh + pad + 1.3
    txt = disp(r.labs[-1] or r.label, t.id == "1.7.c")
    w = sum(labw) if (t.nlab >= 2 and r.group is None) else labw[-1]
    ln = lines_for(txt, w - 2.6, pt)
    for v, vw in zip(r.vals, valw):
        if v and not NUM.match(v):
            ln = max(ln, lines_for(v, vw - 2.6, pt))
    return ln * lh + pad + 0.35


def head_h(t, pt, widths):
    labw, valw = widths
    lh = pt * PT * 1.2
    heads = disp_lab_heads(t)
    ln = max([lines_for(disp(c), w - 2.6, pt) for c, w in zip(t.cols, valw)] +
             [lines_for(h, w - 2.6, pt) for h, w in zip(heads, labw)])
    h = ln * lh + 2.6
    if t.top:
        h += lh + 2.6
    return h


def disp_lab_heads(t):
    heads = t.lab_heads[1:] if t.nlab >= 2 else t.lab_heads[:1]
    heads = [disp(h) for h in heads]
    if not any(heads):
        heads[-1] = disp(t.lab_heads[0]) if t.lab_heads[0].strip() else "Category"
        if t.id == "6.2":
            heads[-1] = "Category"
    return heads


def plan_pages(t, title, finds, chart_h):
    base = table_font(t)
    first = None
    for pt in [base] + [x for x in (7.6, 7.2) if x < base]:
        res = _plan(t, title, finds, chart_h, pt)
        if len(res[0]) == 1:
            return res
        first = first or res
    if chart_h:  # a one-page table matters more than the chart
        res = _plan(t, title, finds, 0, 7.2, 0.95)
        if len(res[0]) == 1:
            qa(t.id, "chart left out so that the table fits on one page")
            t._svg = ""
            return res
    return first


def _plan(t, title, finds, chart_h, pt, SAFETY=1.02):
    widths = col_widths(t, pt)
    lw = widths[0][-1]
    title_h = 4.5 + lines_for(title, CONTENT_W, 14) * 6.4 + 3
    fw = CONTENT_W * 0.52 if chart_h else CONTENT_W
    find_h = 10 + sum(lines_for(s, fw - 5, 9) for s in finds) * 9 * PT * 1.4 + len(finds) * 1.2
    top_h = max(find_h, chart_h + 6) + 5
    note_h = 4 + sum(lines_for(x, CONTENT_W, 7.4) for x in t._notes) * 7.4 * PT * 1.35 + 7
    hh = head_h(t, pt, widths)
    # sequence of render items: band rows (when group changes) and rows
    items, g = [], object()
    for r in t.rows:
        if r.kind == "sub":
            items.append(("sub", r)); g = object(); continue
        if t.nlab >= 2 and r.group is not None and r.group != g:
            items.append(("band", r.group))
        if r.group is None and t.nlab >= 2:
            g = object()
        else:
            g = r.group
        items.append(("row", r))
    lh = pt * PT * 1.22 + 1.5
    heights = [(lh + 0.9 if k in ("band",) else row_h(t, x, pt, widths)) for k, x in items]
    pages, cur, used = [], [], 0
    cap = CONTENT_H - title_h - top_h - hh
    for it, h in zip(items, heights):
        if (used + h) * SAFETY > cap and cur:
            # do not leave a band or sub-heading at the bottom of a page
            carry = []
            while cur and cur[-1][0] in ("band", "sub"):
                carry.insert(0, cur.pop())
            pages.append(cur)
            cur = carry
            used = sum(heights[items.index(c)] for c in carry) if carry else 0
            cap = CONTENT_H - 12 - hh
        cur.append(it); used += h
    if (used + note_h) * SAFETY > cap and len(cur) > 4:
        pages.append(cur[:-4]); cur = cur[-4:]
    pages.append(cur)
    return pages, pt, widths


# ----------------------------------------------------------------------------
# 9. HTML rendering
# ----------------------------------------------------------------------------
def render_table(t, items, pt, widths, cont_group=None):
    labw, valw = widths
    L = max(t.years) if t.years else None
    ncols = (t.nlab - 1 if t.nlab >= 2 else 1) + len(t.cols)
    o = [f'<table class="gt" style="font-size:{pt}pt">']
    o.append("<colgroup>" + "".join(f'<col style="width:{w:.1f}mm">' for w in labw + valw) + "</colgroup>")
    o.append("<thead>")
    lab_head = disp_lab_heads(t)
    if t.top:
        o.append("<tr>" + f'<th colspan="{len(lab_head)}"></th>')
        i = 0
        while i < len(t.cols):
            j = i
            while j + 1 < len(t.cols) and t.top[j + 1] == t.top[i]:
                j += 1
            o.append(f'<th class="grp" colspan="{j - i + 1}">{esc(disp(t.top[i]))}</th>')
            i = j + 1
        o.append("</tr>")
    o.append("<tr>" + "".join(f'<th class="lab">{esc(h)}</th>' for h in lab_head))
    for c in t.cols:
        cls = "num" + (" cur" if L and c.startswith(str(L)) else "") + (" tot" if c == "Total" else "")
        o.append(f'<th class="{cls}">{esc(disp(c))}</th>')
    o.append("</tr></thead><tbody>")
    if cont_group:
        o.append(f'<tr class="band"><td colspan="{ncols}">{esc(disp(cont_group))} (continued)</td></tr>')
    # rowspans for the middle label column when nlab == 3
    spans = {}
    if t.nlab == 3:
        k = 0
        rows = [x for kind, x in items]
        while k < len(items):
            if items[k][0] != "row" or items[k][1].group is None:
                k += 1; continue
            j = k
            while (j + 1 < len(items) and items[j + 1][0] == "row" and items[j + 1][1].group == items[k][1].group
                   and items[j + 1][1].labs[0] == items[k][1].labs[0]):
                j += 1
            spans[k] = j - k + 1
            for m in range(k + 1, j + 1):
                spans[m] = 0
            k = j + 1
    for idx, (kind, x) in enumerate(items):
        if kind == "band":
            o.append(f'<tr class="band"><td colspan="{ncols}">{esc(disp(x))}</td></tr>')
            continue
        if kind == "sub":
            o.append(f'<tr class="sub"><td colspan="{ncols}">{esc(disp(x.labs[0]))}</td></tr>')
            continue
        r = x
        lab = r.labs[-1] if r.labs[-1] else r.label
        is_tot = bool(re.match(r"^(total|all )", disp(lab), re.I))
        o.append(f'<tr class="{"trow" if is_tot else ""}">')
        keep = t.id == "1.7.c"
        if t.nlab >= 2 and r.group is None:
            o.append(f'<td class="lab" colspan="{t.nlab - 1}">{esc(disp(r.labs[0], keep))}</td>')
        elif t.nlab == 3:
            if spans.get(idx, 1):
                o.append(f'<td class="lab mid" rowspan="{spans.get(idx, 1)}">{esc(disp(r.labs[0]))}</td>')
            o.append(f'<td class="lab">{esc(disp(r.labs[1]))}</td>')
        else:
            o.append(f'<td class="lab">{esc(disp(r.labs[-1], keep))}</td>')
        for c, v in zip(t.cols, r.vals):
            cls = "num" + (" cur" if L and c.startswith(str(L)) else "") + (" tot" if c == "Total" else "")
            if not NUM.match(v) and v not in ("", "-"):
                cls = "txt"
            vv = "–" if v == "-" else v
            o.append(f'<td class="{cls}">{esc(vv)}</td>')
        o.append("</tr>")
    o.append("</tbody></table>")
    return "".join(o)


CSS = """
@page { size: A4; margin: 0; }
* { box-sizing: border-box; }
html, body { margin: 0; padding: 0; }
body { background: #7b818b; font-family: Arial, Helvetica, sans-serif; color: #1f2937;
  -webkit-print-color-adjust: exact; print-color-adjust: exact; }
.sheet { width: 210mm; height: 297mm; margin: 10mm auto; background: #fff; position: relative;
  overflow: hidden; padding: 22mm 16mm 20mm; box-shadow: 0 2px 12px rgba(0,0,0,.35);
  break-after: page; page-break-after: always; }
.sheet:last-child { break-after: auto; page-break-after: auto; }
.rh { position: absolute; top: 9mm; left: 16mm; right: 16mm; display: flex; justify-content: space-between;
  font-size: 7.5pt; color: #1c2d5a; border-bottom: 0.5mm solid #4cc3c9; padding-bottom: 1.6mm; }
.rh b { letter-spacing: .02em; }
.rf { position: absolute; bottom: 9mm; left: 16mm; right: 16mm; display: flex; justify-content: space-between;
  font-size: 7.5pt; color: #5b6478; border-top: 0.25mm solid #d3dae5; padding-top: 1.6mm; }
.tno { font-size: 9pt; font-weight: bold; color: #3b71b3; letter-spacing: .03em; margin-bottom: 1mm; }
h2.ttl { font-size: 14pt; line-height: 1.25; color: #1c2d5a; margin: 0 0 4mm; font-weight: bold; }
h2.ttl.cont { font-size: 11pt; }
.top { display: flex; gap: 5mm; margin-bottom: 5mm; align-items: flex-start; }
.kf { flex: 1; background: #f0f8ff; border-left: 1.2mm solid #4cc3c9; padding: 2.5mm 3.5mm 2.5mm 3.5mm; }
.kf h3 { margin: 0 0 1.4mm; font-size: 9pt; color: #1c2d5a; }
.kf ul { margin: 0; padding-left: 4mm; }
.kf li { font-size: 9pt; line-height: 1.4; margin-bottom: 1.2mm; }
.chart { width: 80mm; margin: 0; flex: none; }
.chart figcaption { font-size: 7.8pt; font-weight: bold; color: #1c2d5a; margin-bottom: 1.5mm; }
table.gt { width: 100%; border-collapse: collapse; table-layout: fixed; line-height: 1.22; }
table.gt th { overflow-wrap: break-word; hyphens: auto; background: #1c2d5a; color: #fff; font-weight: bold; padding: 1.3mm 1.2mm; vertical-align: bottom; text-align: left; }
table.gt th.num { text-align: right; }
table.gt th.grp { text-align: center; border-bottom: 0.3mm solid #4cc3c9; border-left: 0.6mm solid #fff; }
table.gt th.cur { background: #3b71b3; }
table.gt th.tot { background: #14213f; }
table.gt td { padding: 0.75mm 1.2mm; border-bottom: 0.2mm solid #e1e6ee; vertical-align: top; }
table.gt td.num { text-align: right; font-variant-numeric: tabular-nums; }
table.gt td.txt { text-align: left; }
table.gt td.cur { background: #f0f8ff; }
table.gt td.tot { font-weight: bold; }
table.gt td.mid { color: #1c2d5a; border-right: 0.2mm solid #e1e6ee; }
table.gt tr.band td { background: #e4f5f6; color: #1c2d5a; font-weight: bold; border-bottom: 0.3mm solid #4cc3c9; padding-top: 1mm; }
table.gt tr.sub td { color: #3b71b3; font-weight: bold; padding-top: 1.8mm; border-bottom: 0.4mm solid #3b71b3; }
table.gt tr.trow td { font-weight: bold; border-top: 0.3mm solid #1c2d5a; }
.note { font-size: 7.4pt; line-height: 1.35; color: #374151; margin-top: 3.5mm; }
.note p { margin: 0 0 0.8mm; }
.src { font-size: 7.4pt; color: #374151; margin-top: 1.5mm; font-weight: bold; }
/* cover */
.cover { background: #1c2d5a; color: #fff; padding: 0; }
.cover .band { position: absolute; left: 0; right: 0; top: 0; height: 9mm; background: #4cc3c9; }
.cover .inner { position: absolute; left: 20mm; right: 20mm; top: 52mm; }
.cover .eyebrow { font-size: 11pt; letter-spacing: .12em; color: #4cc3c9; font-weight: bold; }
.cover h1 { font-size: 40pt; line-height: 1.05; margin: 5mm 0 4mm; }
.cover .sub { font-size: 16pt; color: #dfe8f5; margin-bottom: 10mm; }
.cover .desc { font-size: 10.5pt; line-height: 1.5; color: #c9d6ea; max-width: 140mm; }
.cover .spark { margin-top: 16mm; width: 120mm; }
.cover .spark p { font-size: 8.5pt; color: #c9d6ea; margin: 0 0 2mm; }
.cover .foot { position: absolute; left: 20mm; right: 20mm; bottom: 18mm; font-size: 9.5pt; line-height: 1.5; color: #dfe8f5;
  border-top: 0.4mm solid #4cc3c9; padding-top: 4mm; display: flex; justify-content: space-between; }
.cover .draft { position: absolute; right: 20mm; top: 18mm; font-size: 8pt; border: 0.3mm solid #4cc3c9; color: #4cc3c9; padding: 1mm 2.5mm; }
/* text pages */
h1.pg { font-size: 20pt; color: #1c2d5a; margin: 0 0 6mm; }
.prose p { font-size: 9.6pt; line-height: 1.5; margin: 0 0 3mm; }
.prose h3 { font-size: 10.5pt; color: #1c2d5a; margin: 5mm 0 2mm; }
.kpis { display: flex; gap: 3mm; margin: 4mm 0 5mm; }
.kpi { flex: 1; background: #f0f8ff; border-top: 1mm solid #4cc3c9; padding: 3mm; }
.kpi b { display: block; font-size: 18pt; color: #1c2d5a; }
.kpi span { font-size: 8pt; color: #374151; }
dl.defs { font-size: 9pt; line-height: 1.45; margin: 0; }
dl.defs dt { font-weight: bold; color: #1c2d5a; margin-top: 2mm; }
dl.defs dd { margin: 0 0 0 0; }
.toc { width: 100%; border-collapse: collapse; font-size: 9pt; }
.toc td { padding: 1.05mm 0; vertical-align: top; }
.toc tr.sec td { padding-top: 3.2mm; font-weight: bold; color: #1c2d5a; border-bottom: 0.4mm solid #4cc3c9; font-size: 9.6pt; }
.toc td.no { width: 19mm; color: #3b71b3; font-weight: bold; }
.toc td.pg { width: 12mm; text-align: right; }
.toc td.t span { background: #fff; padding-right: 1.5mm; }
.toc td.t { background-image: radial-gradient(circle, #9aa5b8 0.35px, transparent 0.6px); background-size: 1.6mm 1mm;
  background-repeat: repeat-x; background-position: 0 85%; }
.divider .num { font-size: 70pt; font-weight: bold; color: #4cc3c9; line-height: 1; margin-top: 40mm; }
.divider h1 { font-size: 26pt; color: #1c2d5a; margin: 3mm 0 6mm; }
.divider p.intro { font-size: 11pt; line-height: 1.5; color: #374151; max-width: 150mm; }
.divider ul { margin-top: 8mm; padding-left: 0; list-style: none; font-size: 9.5pt; }
.divider li { padding: 1.6mm 0; border-bottom: 0.2mm solid #e1e6ee; display: flex; }
.divider li b { color: #3b71b3; flex: none; width: 20mm; }
.overflow-flag { outline: 3px solid #d00; }
@media print {
  body { background: #fff; }
  .sheet { margin: 0; box-shadow: none; }
}
"""

CHECK_JS = """<script>
// screen-only check: marks any sheet whose content runs past its bottom margin
window.addEventListener('load',function(){document.querySelectorAll('.sheet:not(.cover)').forEach(function(s){
var lim=s.getBoundingClientRect().bottom-(20*96/25.4);var last=null;
s.querySelectorAll(':scope > :not(.rf):not(.rh)').forEach(function(e){last=e;});
if(!last)return;var slack=(lim-last.getBoundingClientRect().bottom)*25.4/96;s.setAttribute('data-slack',slack.toFixed(1));
if(slack<-0.3){s.classList.add('overflow-flag');s.setAttribute('data-overflow','1');}});});
</script>"""


def sheet(inner, head=None, page=None, cls=""):
    rh = f'<div class="rh"><b>GAIN Tables {G_["latest"]} · EGRISS</b><span>{esc(head)}</span></div>' if head else ""
    rf = (f'<div class="rf"><span>Global Annual Inclusion (GAIN) Survey {G_["latest"]}</span><span>Page {page}</span></div>'
          if page else "")
    return f'<section class="sheet {cls}">{rh}{inner}{rf}</section>'


G_ = {}


def main():
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    tdir, csvp = sys.argv[1], sys.argv[2]
    idx = json.load(open(os.path.join(tdir, "index.json"), encoding="utf-8"))
    rows = [r for r in csv.DictReader(open(csvp, encoding="utf-8-sig")) if r.get("g_exclude", "0") != "1"]
    years = sorted({int(r["year"]) for r in rows if r.get("year", "").isdigit()})
    G = G_
    G.update(latest=years[-1], first=years[0])
    L = G["latest"]
    byyear = [sum(1 for r in rows if r["year"] == str(y)) for y in years]
    rl = [r for r in rows if r["year"] == str(L)]
    n_cty = len({r["mcountry"] for r in rl if r["mcountry"].strip()})
    use = sum(1 for r in rl if r["PRO09"] == "1")
    cl = sum(1 for r in rl if r["g_conled"] == "1")
    il = sum(1 for r in rl if r["g_conled"] == "2")
    cso = sum(1 for r in rl if r["g_conled"] == "3")
    ex = idx.get("examples", {})
    if ex.get("kept") is not None and ex["kept"] != len(rl):
        qa("data", f"index.json says {ex['kept']} examples kept for {L}, the roster has {len(rl)}")

    # --- tables ---------------------------------------------------------
    tables = []
    for meta in idx["tables"]:
        path = os.path.join(tdir, os.path.basename(meta.get("file") or f"ar.{meta['id']}.html"))
        CUR_TABLE[0] = meta["id"]
        t = Table(meta, path)
        if not t.caption:
            qa(t.id, "no caption inside the flextable (title only in index.json)")
        yrs = t.years
        rng = f"{yrs[0]}–{yrs[-1]}" if len(yrs) > 1 else (str(yrs[0]) if yrs else str(L))
        tmpl = TITLES.get(t.id)
        t.title = (tmpl.format(range=rng, L=yrs[-1] if yrs else L, G0=G["first"], GL=L, GN=L + 1)
                   if tmpl else sentence_case(t.title_src))
        if re.search(r"\bin 20\d\d\b", t.title_src) and len(yrs) > 1:
            qa(t.id, f"title says '{re.search(r'in 20[0-9][0-9]', t.title_src).group()}' but the table covers {rng}")
        check_footnote(t, L)
        try:
            finds, chart = FINDINGS.get(t.id, generic_findings)(t, G)
        except Exception as e:  # keep the build going if a table's layout changes
            qa(t.id, f"key findings fell back to generic text ({type(e).__name__}: {e})")
            finds, chart = generic_findings(t, G)
        t._finds, t._chart = finds, chart
        notes = list(NOTES.get(t.id, [re.sub(r"\s+", " ", t.footnote)]))
        ar = annual_ref(t.footnote, L)
        if ar:
            notes.append(ar)
        t._notes = notes
        tables.append(t)

    # --- charts and page plans --------------------------------------------
    for t in tables:
        CUR_TABLE[0] = t.id
        svg, h = "", 0
        if t._chart:
            kind = t._chart[0]
            if kind == "line":
                svg, hu = svg_line(t._chart[2], t._chart[3])
            else:
                svg, hu = svg_hbar(t._chart[2], t._chart[3], keep_order=t.id in KEEP_ORDER)
            h = hu * 80 / 340 + 5
        t._svg, t._chart_h = svg, h
        t._pages, t._pt, t._widths = plan_pages(t, t.title, t._finds, h)

    # --- page numbering -----------------------------------------------------
    sections = []
    for t in tables:
        if not sections or sections[-1][0] != t.section:
            sections.append((t.section, []))
        sections[-1][1].append(t)
    page = 4  # 1 cover, 2 about, 3 contents
    for sec, ts in sections:
        page += 1  # divider
        for t in ts:
            t._page = page
            page += len(t._pages)
    total_pages = page - 1

    def sec_parts(s):
        m = re.match(r"Section (\d+)\.?\s*(.*)", s)
        no, nm = (m.group(1), m.group(2)) if m else ("", s)
        nm = {"GRF pledges": "Global Refugee Forum pledges"}.get(nm, nm)
        return no, sentence_case(nm)

    out = []
    # cover
    out.append(sheet(f"""<div class="band"></div><div class="draft">Mock-up for review</div>
<div class="inner"><div class="eyebrow">EGRISS</div><h1>GAIN Tables {L}</h1>
<div class="sub">Global Annual Inclusion (GAIN) Survey</div>
<div class="desc">Tables on examples of statistical work on refugees, asylum-seekers, internally displaced people (IDPs) and stateless people, {G['first']}–{L}, and on the use of the International Recommendations on Refugee Statistics (IRRS), on IDP Statistics (IRIS) and on Statelessness Statistics (IROSS).</div>
<div class="spark"><p>GAIN examples by year of reporting</p>{svg_cover(years, byyear)}</div></div>
<div class="foot"><div>Expert Group on Refugee, IDP and Statelessness Statistics (EGRISS)<br>Secretariat hosted by UNHCR, the UN Refugee Agency</div><div style="text-align:right">{datetime.date.today():%B %Y}<br>Annex to the EGRISS Annual Report {L}</div></div>""",
                     cls="cover"))
    # about
    excl = ex.get("excluded")
    reasons = ""
    if excl == 0:
        reasons = (f"<p>The EGRISS Secretariat reviews every example before analysis and excludes duplicates, repeats of examples "
                   f"already reported in earlier rounds and examples below the GAIN threshold. At the time of this build no {L} examples "
                   f"had been excluded yet, so all {ex.get('export')} examples submitted in {L} are counted. Figures for {L} will change "
                   f"when the review is complete.</p>")
    elif excl is not None:
        parts = sum(ex.get(k, 0) for k in ("dup", "repeat", "threshold"))
        reasons = (f"<p>The EGRISS Secretariat reviewed all {ex.get('export')} examples submitted in {L} before analysis. "
                   f"It excluded {excl}: {ex.get('dup')} duplicates, {ex.get('repeat')} repeats of examples reported in earlier rounds "
                   f"and {ex.get('threshold')} examples below the GAIN threshold"
                   + (" (some examples met more than one of these criteria)" if parts > excl else "")
                   + f". This leaves {ex.get('kept')} examples for {L}. Earlier rounds were reviewed in the same way when they were published.</p>")
    out.append(sheet(f"""<h1 class="pg">About the GAIN Tables</h1>
<div class="kpis"><div class="kpi"><b>{sum(byyear)}</b><span>examples reported, {G['first']}–{L}</span></div>
<div class="kpi"><b>{len(rl)}</b><span>examples reported in {L}</span></div>
<div class="kpi"><b>{n_cty}</b><span>countries and territories in {L}</span></div>
<div class="kpi"><b>{round(100 * use / len(rl))}%</b><span>of {L} examples used the Recommendations</span></div></div>
<div class="prose">
<p>The Global Annual Inclusion (GAIN) Survey is run each year by the Expert Group on Refugee, IDP and Statelessness Statistics (EGRISS). It collects examples of statistical work on refugees, asylum-seekers, internally displaced people (IDPs) and stateless people. It also asks whether this work uses the International Recommendations on Refugee Statistics (IRRS), on IDP Statistics (IRIS) and on Statelessness Statistics (IROSS). We refer to these together as the Recommendations.</p>
<p>These tables give the detailed figures behind the EGRISS Annual Report {L}. Each table has its own page, with key findings, a chart where it helps, the table itself and a note with definitions.</p>
<h3>Reporting period</h3>
<p>The {L} round collected examples reported to GAIN in {L}. Most tables also show earlier rounds, from {G['first']} to {L - 1}, so that trends can be compared. Each example is counted in the year it was reported.</p>
<h3>How examples are counted</h3>
<p>An example is one piece of statistical work, such as a census, a survey, an administrative data system, a data integration exercise, guidance, a strategy or a training. It is reported by the organization that leads it. In {L}, {cl} examples were country-led, {il} institution-led and {cso} led by civil society organizations. An example can use more than one data source, set of Recommendations or component, so some breakdowns add up to more than the number of examples.</p>
<h3>Data review</h3>{reasons}
<h3>Definitions</h3>
<dl class="defs"><dt>Country-led example</dt><dd>Led by a national statistical office or another part of the national statistical system, such as a line ministry.</dd>
<dt>Institution-led example</dt><dd>Led by an international organization or a civil society organization, at global, regional or national level. Some tables show civil society-led examples separately.</dd>
<dt>Using the Recommendations</dt><dd>The respondent reported that the example applies the IRRS, IRIS or IROSS. 'Mixed' means more than one set.</dd>
<dt>Forcibly displaced and stateless people</dt><dd>Refugees, asylum-seekers, IDPs and stateless people. 'National population included' means a source also covers host communities and the wider population.</dd></dl>
</div>""", head="About", page=2))
    # contents
    toc = ['<h1 class="pg">Contents</h1><table class="toc">']
    toc.append('<tr><td class="no"></td><td class="t"><span>About the GAIN Tables</span></td><td class="pg">2</td></tr>')
    for sec, ts in sections:
        no, nm = sec_parts(sec)
        toc.append(f'<tr class="sec"><td colspan="2">Section {no}. {esc(nm)}</td><td class="pg">{ts[0]._page - 1}</td></tr>')
        for t in ts:
            toc.append(f'<tr><td class="no">Table {t.id}</td><td class="t"><span>{esc(t.title)}</span></td><td class="pg">{t._page}</td></tr>')
    toc.append("</table>")
    out.append(sheet("".join(toc), head="Contents", page=3))
    # sections and tables
    for sec, ts in sections:
        no, nm = sec_parts(sec)
        lis = "".join(f"<li><b>Table {t.id}</b>{esc(t.title)}</li>" for t in ts)
        out.append(sheet(f'<div class="divider"><div class="num">{no}</div><h1>{esc(nm)}</h1><p class="intro">{esc(SECTION_INTRO.get(no, ""))}</p><ul>{lis}</ul></div>',
                         head=f"Section {no} · {nm}", page=ts[0]._page - 1))
        for t in ts:
            CUR_TABLE[0] = t.id
            for pi, items in enumerate(t._pages):
                last = pi == len(t._pages) - 1
                inner = []
                if pi == 0:
                    inner.append(f'<div class="tno">Table {t.id}</div><h2 class="ttl">{esc(t.title)}</h2>')
                    kf = "".join(f"<li>{esc(s)}</li>" for s in t._finds)
                    fig = (f'<figure class="chart"><figcaption>{esc(t._chart[1])}</figcaption>{t._svg}</figure>' if t._svg else "")
                    inner.append(f'<div class="top"><div class="kf"><h3>Key findings</h3><ul>{kf}</ul></div>{fig}</div>')
                    cg = None
                else:
                    inner.append(f'<div class="tno">Table {t.id} (continued)</div><h2 class="ttl cont">{esc(t.title)}</h2>')
                    prev = [x for k, x in t._pages[pi - 1] if k == "row"]
                    cg = prev[-1].group if prev and items and items[0][0] == "row" and items[0][1].group == prev[-1].group else None
                inner.append(render_table(t, items, t._pt, t._widths, cg))
                if last:
                    inner.append('<div class="note"><p><b>Note:</b> ' + "</p><p>".join(esc(x) for x in t._notes) + "</p></div>")
                    inner.append(f'<div class="src">Source: EGRISS GAIN Survey {G["first"]}–{L}.</div>')
                else:
                    inner.append('<div class="note"><p>Table continues on the next page.</p></div>')
                out.append(sheet("".join(inner), head=f"Section {no} · {nm}", page=t._page + pi))

    doc = f"""<!doctype html><html lang="en"><head><meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>GAIN Tables {L}</title><style>{CSS}</style></head><body>
{''.join(out)}
{CHECK_JS}
</body></html>"""
    dest = os.path.join(tdir, "print.html")
    open(dest, "w", encoding="utf-8").write(doc)
    print(f"wrote {dest}: {total_pages} A4 pages, {len(tables)} tables")
    for t in tables:
        if len(t._pages) > 1:
            print(f"  Table {t.id} runs over {len(t._pages)} pages")
    print("\nQA log")
    for tid, msg in QA:
        print(f"  [{tid}] {msg}")


if __name__ == "__main__":
    main()
