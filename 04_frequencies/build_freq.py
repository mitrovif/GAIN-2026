# Build data-cleaning frequencies + rule-based flags for GAIN 2021-2026 analysis-ready files.
# Read-only on inputs. Usage: python3 -I build_freq.py <input_dir> <out_dir>
import csv, sys, os, re, json, statistics, unicodedata, difflib, datetime, collections

IN, OUT = sys.argv[1], sys.argv[2]
YEARS = ["2021", "2022", "2023", "2024", "2025", "2026"]
CUR = "2026"

# ---------------------------------------------------------------- loading
def cellstr(v):
    if v is None: return ""
    if isinstance(v, float):
        return str(int(v)) if v.is_integer() else repr(v)
    if isinstance(v, (datetime.datetime, datetime.date)): return v.isoformat()
    return str(v)

def load(fname):
    p = os.path.join(IN, fname)
    if fname.endswith(".csv"):
        with open(p, encoding="utf-8-sig", newline="") as fh:
            r = list(csv.reader(fh))
    else:
        import openpyxl
        ws = openpyxl.load_workbook(p, read_only=True).worksheets[0]
        ws.reset_dimensions()
        r = [[cellstr(v) for v in row] for row in ws.iter_rows(values_only=True)]
    h = r[0]
    rows = []
    for x in r[1:]:
        x = list(x) + [""] * (len(h) - len(x))
        rows.append(dict(zip(h, x)))
    return h, rows

def miss(v): return v is None or str(v).strip() == ""
def isnum(v):
    try: float(str(v).strip()); return True
    except ValueError: return False
def fnum(v):
    try: return float(str(v).strip())
    except ValueError: return None
def fmt(x):
    if x is None: return None
    return int(x) if float(x).is_integer() else round(x, 3)

# ---------------------------------------------------------------- labels / sections
LABELS = {
 "index": "Row index within the year's Kobo export", "pindex1": "Parent respondent index (within year)", "pindex2": "Respondent key (year + index)",
 "parent_index": "Parent respondent index", "parent_table_name": "Kobo form name of the parent", "_index": "Row index in the repeat group",
 "_parent_index": "Parent row index", "_parent_table_name": "Parent table name", "year": "GAIN survey year", "ryear": "Reporting year of the example",
 "start": "Form start time", "end": "Form end time", "today": "Date the form was filled", "logo": "Form logo (display only)",
 "INT02": "Consent to take part in the survey", "LOC01": "Respondent type (1 country NSS, 2 international organisation, 3 CSO/academia)",
 "LOC01A": "Respondent type follow-up", "LOC01B": "Civil society/academic organisation name", "LOC01B_label": "Civil society/academic organisation (label)",
 "LOC02": "Region of the organisation", "LOC03": "Country of the organisation", "LOC04": "Level of reporting (1 national, 2 sub-national, 6 other)",
 "LOC04A": "Other reporting level (specify)", "LOC05": "Sub-national area covered", "LOC06": "International organisation selected",
 "LOC06_UNCT": "UN country team entity code", "LOC06A": "National organisation selected", "UNHCR_Level": "UNHCR office level", "Bureau": "UNHCR regional bureau",
 "LOC06C": "Country of the UNHCR office", "LOC06_3": "Other national organisation (typed)", "LOC06_2_other": "Other organisation (typed)",
 "LOC06_2_label": "National organisation (label)", "LOC06_2_label2": "National organisation (label, alt)", "LOC06_label": "International organisation (label)",
 "LOC06_label2": "International organisation (label, alt)", "LOC06_4": "Organisation code", "organization": "Organisation name as reported",
 "morganization": "Organisation name (harmonised, upper case)", "mcountry": "Country (harmonised)", "UPD01": "Previously reported example codes (update list)",
 "count_prev_projects": "Number of previously reported examples", "PRO01": "Organisation started, implemented or completed any example this year",
 "PRO01A": "Any relevant activity if no example to report", "PRO02": "Number of examples reported", "count_PRO02A": "Number of examples entered",
 "FPR01": "Upcoming relevant examples planned next year", "FPR02": "Upcoming examples (list)", "count_FPR02": "Number of upcoming examples",
 "organizationGRF": "Organisation for GRF pledge lookup", "pledgesavailable": "GRF pledge codes available for the organisation",
 "GRF02": "Progress on GRF statistical inclusion pledge", "GRF03": "GRF pledge selected", "count_pledges": "Number of GRF pledges",
 "ACT02": "Interested in EGRISS membership", "ACT03": "Has seen or received EGRISS publications", "ACT04": "EGRISS publications seen (list)",
 "count_ACT04": "Number of EGRISS publications seen", "ACT05": "EGRISS work had an impact on the organisation", "ACT06": "Impacts of EGRISS work (list)",
 "ACT06_other": "Other impact (specify)", "FOL01": "Willing to be contacted for follow-up", "FOL02A": "Follow-up contact first name", "FOL02B": "Follow-up contact last name",
 "FOL02C": "Follow-up contact title", "FOL02D": "Follow-up contact email", "FOL03": "Other contacts (names/emails)", "FOL04": "Additional comments or suggestions",
 "END01": "End-of-form acknowledgement", "FOC02": "Respondent position", "FOC02A": "Position scope (1 migration, 2 displacement, 3 senior management, 8 other, 9 missing)",
 "FOC02B": "Position scope (manual code, earlier rounds)", "FOC02A_auto": "FOC02A coded automatically by keyword (2026)",
 "PRO02A": "Example title", "PRO03": "Example title (2021-2024 field)", "project": "Example title (alternative field)", "X_blanc": "Empty spacer column",
 "PRO03B": "Geographic level of the example (1 global, 2 regional, 3 country)", "PRO03C": "Country of the example",
 "PRO03D": "Example led by a national (1) or international (2) organisation", "PRO04": "Start date of the example (Excel serial)", "PRO05": "Intended end date (Excel serial)",
 "PRO04_year": "Start year of the example", "PRO05_year": "Intended end year of the example",
 "PRO06": "Phase (1 design, 2 implementation, 3 completed, 4 ongoing/recurring, 6 other, 8 don't know)", "PRO06A": "Other phase (specify)", "phase": "Phase (label)",
 "UPD25": "Phase of a previously reported example (update)", "UPD02": "Update: phase of previous example", "UPD03A": "Update: new end date",
 "PRO07": "Populations covered (list)", "PRO07.A": "Population: refugees", "PRO07.B": "Population: IDPs", "PRO07.C": "Population: stateless",
 "PRO07.H": "Population: host communities (new 2026)", "PRO07.X": "Population: other", "PRO07a": "Other population (specify)",
 "PRO08": "Main data source or tool", "PRO08_label": "Main data source or tool (label)", "PRO08_other": "Other main source (specify)",
 "PRO08A": "Uses other data sources or tools in addition", "PRO08B": "Other data sources used (list)", "PRO08B_other": "Other additional source (specify)",
 "PRO08C": "Covers only the focus populations (1) or the national population as well (2)", "PRO09": "Used EGRISS recommendations",
 "PRO10": "EGRISS recommendations used (list)", "PRO10.A": "Recommendation used: IRRS", "PRO10.B": "Recommendation used: IRIS", "PRO10.C": "Recommendation used: IROSS",
 "PRO10.Z": "Recommendation used: don't know", "count_recommendations": "Number of recommendations used", "recommendations": "Recommendation for the repeat (label)",
 "PRO13": "Short description of the example", "PRO13B": "Uses identification questions", "PRO13C": "Identification questions used (list)",
 "PRO13CA": "ID question: forced to flee", "PRO13CB": "ID question: habitual residence", "PRO13CC": "ID question: crossing a border", "PRO13CD": "ID question: citizenship",
 "PRO13CE": "ID question: international protection", "PRO13CX": "ID question: other", "PRO13C_other": "Other identification question (specify)",
 "PRO14": "Results publicly available", "PRO14A": "Link to results", "PRO14B": "Results used for policy or planning", "PRO14C": "How the results are used",
 "PRO15": "Questionnaire available", "PRO16": "Link to questionnaire", "PRO17": "Partners involved", "PRO18": "Partners involved (names)",
 "PRO18.A": "Partner type: national", "PRO18.B": "Partner type: international", "PRO18.C": "Partner type: academia", "PRO18_type_derived": "Partner type derived from names (2026)",
 "PRO19": "Faced challenges in implementing the example", "PRO20": "Challenges faced (list)", "PRO20A": "Other challenge (specify)",
 "PRO21": "Faced challenges in implementing the recommendations", "PRO22": "Challenges with the recommendations (list)", "PRO22AA": "Other recommendation challenge (specify)",
 "submission__id": "Kobo submission id", "submission__uuid": "Kobo submission UUID", "submission__submission_time": "Kobo submission time",
 "submission__validation_status": "Kobo validation status", "submission__notes": "Kobo notes", "submission__status": "Kobo submission status",
 "submission__submitted_by": "Kobo user", "submission___version__": "Kobo form version", "submission__tags": "Kobo tags",
 "_id": "Kobo submission id", "_uuid": "Kobo submission UUID", "_submission_time": "Kobo submission time", "_validation_status": "Kobo validation status",
 "_notes": "Kobo notes", "_status": "Kobo submission status", "_submitted_by": "Kobo user", "__version__": "Kobo form version", "_tags": "Kobo tags",
 "g_conled": "Lead (1 country-led, 2 institution-led, 3 CSO)", "gLOC01": "Respondent type of the parent form", "g_recuse": "Recommendation used (derived)",
 "egriss_region": "EGRISS region", "unhcr_region": "UNHCR region", "region": "EGRISS region (2025 file)", "bAll.x": "Merge indicator (history)", "bAlle.y": "Merge indicator (history)",
 "bAll.y": "Merge indicator (history)", "g_exclude": "Excluded from analysis", "g_dup": "Duplicate example", "g_repeat": "Repeat of an earlier example",
 "g_threshold": "Below GAIN threshold", "g_check": "Kept but flagged Check in review", "g_threshold_reason": "Reason below threshold",
 "_FPR02": "Future example title", "FPR04.A": "Future example population: refugees", "FPR04.B": "Future example population: IDPs", "FPR04.C": "Future example population: stateless",
 "FPR04.X": "Future example population: other", "FPR04.H": "Future example population: host communities", "FPR05": "Future example main source (11 survey ... 18 workshop, 96 other)",
 "FPR06": "Future example description", "FPR07": "Quarter of next year the example starts", "FPR07_lab": "Quarter of next year (label)", "q_next": "Quarter of next year (number)",
 "_recommendation": "Recommendation the component answer is about", "PRO11": "Components of the recommendation used (list)", "PRO11_A": "Other component (specify)",
 "PRO12": "Areas of the example the recommendation was used in (list)", "PRO12_A": "Other area (specify)", "gPRO04": "Start date of parent example (Excel serial)",
 "gPRO05": "End date of parent example (Excel serial)", "PRO03B_lab": "Geographic level (label)", "PRO03D_lab": "National/international lead (label)",
 "phase_lab": "Phase (Kobo label)", "PRO08_lab": "Main data source (Kobo label)", "PRO08C_lab": "Population coverage (label)", "PRO14B_lab": "Use of results (Kobo label)",
}
SRC = {"A": "survey", "B": "administrative data", "C": "census", "D": "data integration", "E": "non-traditional", "F": "strategy", "G": "guidance/toolkit", "H": "workshop/training", "X": "other"}
P20 = {"A": "non-response bias", "B": "sampling errors", "C": "identification of populations", "D": "data confidentiality", "E": "resource constraints", "F": "political issues",
       "G": "safety concerns", "H": "timeliness and data quality", "I": "limited technical capacity", "J": "lack of accessible guidance", "K": "no suitable sampling frame", "X": "other", "Z": "don't know"}
P22 = {"A": "lack of clarity", "B": "lack of further guidance", "C": "lack of technical support", "D": "lack of peer-to-peer learning", "E": "lack of training", "F": "lack of resources", "X": "other"}
ACT4 = {"A": "IRRS", "B": "IRIS", "C": "IROSS", "D": "external publications", "E": "annual report", "F": "promotional materials", "G": "revised compilers manual",
        "H": "methodological paper", "I": "GAIN tables", "J": "webinars", "X": "other", "Z": "don't know"}
ACT6 = {"A": "any impact (2023-24)", "B": "increased general knowledge", "C": "enhanced data collection", "D": "supported training", "E": "effective dissemination", "F": "data integration", "X": "other", "Z": "don't know"}
P11 = {"A": "census inclusion", "B": "stand-alone survey of refugees", "C": "stand-alone survey of IDPs", "D": "stand-alone survey of stateless", "E": "government administrative data",
       "F": "operational data", "G": "non-traditional sources", "H": "national statistical systems", "X": "other", "Z": "don't know"}
P12 = {"A": "statistical framework", "B": "data sources", "C": "coordination", "D": "data sharing", "E": "analysis", "F": "indicator selection", "G": "data integration",
       "H": "dissemination", "I": "institutional/sectoral strategy", "X": "other", "Z": "don't know"}

def label(v):
    if v in LABELS: return LABELS[v]
    m = re.match(r"^PRO08B\.([A-Z])$", v)
    if m: return "Data source used (main or additional): " + SRC.get(m[1], m[1])
    m = re.match(r"^FPR05\.([A-Z])$", v)
    if m: return "Future example sources: " + SRC.get(m[1], m[1])
    m = re.match(r"^PRO20\.([A-Z])$", v)
    if m: return "Challenge: " + P20.get(m[1], m[1])
    m = re.match(r"^PRO22([A-Z])$", v)
    if m: return "Recommendation challenge: " + P22.get(m[1], m[1])
    m = re.match(r"^ACT04\.([A-Z])$", v)
    if m: return "EGRISS publication seen: " + ACT4.get(m[1], m[1])
    m = re.match(r"^ACT06\.([A-Z])$", v)
    if m: return "Impact of EGRISS: " + ACT6.get(m[1], m[1])
    m = re.match(r"^PRO11([A-Z])$", v)
    if m: return "Component used: " + P11.get(m[1], m[1])
    m = re.match(r"^PRO12([A-Z])$", v)
    if m: return "Used in area: " + P12.get(m[1], m[1])
    if re.match(r"^(A|B|C|AB|AC|BC|ABC)$", v): return "Kobo relevance condition for recommendation " + v
    if re.match(r"^X1\d\d$", v): return "Unnamed column from an earlier merge (guess: stray numeric)"
    if v.startswith("NameFOC") or v.startswith("FOC"): return "Focal point contact detail (personal)"
    return v + " (label not documented)"

SECTIONS = ["identification/respondent", "example basics", "populations", "data sources", "recommendations", "identification questions",
            "results/policy use", "partners", "challenges", "future examples", "GRF pledges", "EGRISS engagement", "derived g_* variables"]
DERIVED = {"gLOC01", "gPRO04", "gPRO05", "egriss_region", "unhcr_region", "region", "bAll.x", "bAlle.y", "bAll.y", "FOC02A_auto", "PRO18_type_derived", "q_next", "phase",
           "PRO08_label", "X_blanc"}
def section(v):
    if v.startswith("g_") or v in DERIVED or re.match(r"^X1\d\d$", v): return "derived g_* variables"
    if re.match(r"^(_?FPR|count_FPR)", v): return "future examples"
    if re.match(r"^(GRF|organizationGRF|pledgesavailable|count_pledges)", v): return "GRF pledges"
    if re.match(r"^(ACT|count_ACT|FOL04|END01)", v): return "EGRISS engagement"
    if re.match(r"^PRO07", v): return "populations"
    if re.match(r"^PRO08", v): return "data sources"
    if re.match(r"^(PRO09|PRO10|count_recommendations|recommendations|PRO11|PRO12|_recommendation|A|B|C|AB|AC|BC|ABC)$", v) or re.match(r"^PRO1[012]", v): return "recommendations"
    if re.match(r"^PRO13[BC]", v): return "identification questions"
    if re.match(r"^PRO1[456]", v): return "results/policy use"
    if re.match(r"^PRO1[78]", v): return "partners"
    if re.match(r"^PRO(19|2\d)", v): return "challenges"
    if re.match(r"^(PRO0[1-6]|PRO13$|project|phase|UPD|count_PRO02A|count_prev|PRO03)", v): return "example basics"
    return "identification/respondent"

# ---------------------------------------------------------------- variable typing
PERSONAL_RX = re.compile(r"^(FOC0[134]|FOC01|FOC02$|NameFOC|FOL02[A-D]|FOL03|_submitted_by|submission__submitted_by)")
ID_NAMES = {"index", "pindex1", "pindex2", "parent_index", "_index", "_parent_index", "_id", "_uuid", "submission__id", "submission__uuid",
            "__version__", "submission___version__", "_submission__id", "_submission__uuid", "_submission___version__"}
DATE_NAMES = {"start", "end", "today", "_submission_time", "submission__submission_time", "_submission__submission_time", "PRO04", "PRO05", "UPD03A", "gPRO04", "gPRO05"}
NUMERIC_NAMES = {"PRO04_year", "PRO05_year"}
EMAIL_RX = re.compile(r"[\w.+-]+@[\w-]+\.[\w.]+")
PHONE_RX = re.compile(r"\+?\d[\d ()-]{7,}\d")

def vtype(v, vals):
    nm = [x for x in vals if not miss(x)]
    if PERSONAL_RX.match(v): return "personal"
    if v in ID_NAMES: return "id"
    if v in DATE_NAMES: return "date"
    if nm and sum(bool(EMAIL_RX.search(x)) for x in nm) > 0.3 * len(nm): return "personal"
    distinct = set(nm)
    allnum = bool(nm) and all(isnum(x) for x in nm)
    if v in ("mcountry", "PRO03C", "LOC03", "LOC06C", "morganization", "egriss_region", "unhcr_region", "region"): return "categorical"
    if v in NUMERIC_NAMES or v.startswith("count_") or re.match(r"^X1\d\d$", v): return "numeric"
    if allnum: return "categorical" if len(distinct) <= 40 else "numeric"
    if len(distinct) <= 40 and not (len(nm) > 5 and len(distinct) > 0.8 * len(nm)): return "categorical"
    return "free text"

def serial_year(x):
    f = fnum(x)
    if f is None:
        m = re.match(r"^(\d{4})", str(x).strip()); return int(m[1]) if m else None
    if 1000 <= f <= 3000: return int(f)
    if 1 <= f < 1000000:
        try: return (datetime.date(1899, 12, 30) + datetime.timedelta(days=int(f))).year
        except OverflowError: return None
    if f >= 2958000: return 9999
    return None

PLACEHOLDERS = {"na", "n/a", "n.a", "n.a.", "-", "--", "---", ".", "..", "none", "no", "nil", "null", "undefined", "x", "xx", "xxx", "test", "tbd", "0",
                "nothing", "not applicable", "non", "ninguno", "ninguna", "aucun", "rien", "no comment", "no comments", "no thanks", "n/d", "s/o", "?", "nan"}
def is_placeholder(x):
    s = re.sub(r"[\s ]+", " ", str(x)).strip().lower().rstrip(".!")
    return s in PLACEHOLDERS or s == ""

def scrub(s, n=100):
    s = EMAIL_RX.sub("[email]", s); s = PHONE_RX.sub("[phone]", s)
    s = s.replace("\n", " ")
    return s if len(s) <= n else s[:n - 1] + "…"

# ---------------------------------------------------------------- flags
ALL_FLAGS = []   # (score, file, var, flag)
DROPPED = collections.defaultdict(list)
SCRIPT_VARS = set("""index parent_index parent_table_name submission__id submission__uuid submission__submission_time PRO02A PRO03C PRO04 PRO05 PRO06A PRO07 PRO07.A PRO07.B PRO07.C PRO07.X PRO07.H PRO07a
PRO08_other PRO08A PRO08B_other PRO09 PRO10 PRO10.A PRO10.B PRO10.C PRO10.Z count_recommendations recommendations PRO13 PRO13B PRO13CA PRO13CB PRO13CC PRO13CD PRO13CE PRO13CX PRO13C_other
PRO14 PRO14A PRO14C PRO15 PRO16 PRO17 PRO18 PRO19 PRO20A PRO21 PRO22AA PRO20.A PRO20.B PRO20.C PRO20.D PRO20.E PRO20.F PRO20.G PRO20.H PRO20.I PRO20.J PRO20.K PRO20.X PRO20.Z
PRO22A PRO22B PRO22C PRO22D PRO22E PRO22F PRO22X PRO08B.A PRO08B.B PRO08B.C PRO08B.D PRO08B.E PRO08B.F PRO08B.G PRO08B.H PRO08B.X PRO18.A PRO18.B PRO18.C PRO18_type_derived
year ryear pindex1 pindex2 PRO03B PRO03D PRO04_year PRO05_year PRO06 phase PRO08 PRO08_label PRO08C PRO14B g_recuse gLOC01 morganization g_conled mcountry egriss_region unhcr_region
g_dup g_repeat g_threshold g_threshold_reason g_check g_exclude _id _uuid _submission_time start end INT02 LOC03 organization FOC02 PRO01 PRO01A count_PRO02A FPR01 ACT02 ACT03 ACT05 FOL04
LOC01 LOC04 FOC02A FOC02A_auto ACT04.A ACT04.B ACT04.C ACT04.D ACT04.E ACT04.F ACT04.G ACT04.H ACT04.I ACT04.J ACT04.X ACT04.Z ACT06.B ACT06.C ACT06.D ACT06.E ACT06.F
_recommendation _index _parent_index _submission__submission_time PRO11A PRO11B PRO11C PRO11D PRO11E PRO11F PRO11G PRO11H PRO11X PRO11Z PRO12A PRO12B PRO12C PRO12D PRO12E PRO12F PRO12G PRO12H PRO12I PRO12X PRO12Z""".split())
ANALYSIS_VARS = {"LOC02", "LOC06", "LOC06A", "LOC06_4", "UPD25", "UPD02", "PRO13C", "PRO20", "PRO22", "PRO08B", "ACT04", "ACT06", "ACT06.A", "ACT06.X", "ACT06.Z", "count_ACT04", "GRF02", "GRF03",
                 "count_pledges", "FOL01", "count_FPR02", "PRO02", "UNHCR_Level", "Bureau", "LOC06_2_label", "LOC06_label", "LOC06_3", "region", "PRO11", "PRO12", "PRO11_A", "PRO12_A",
                 "gPRO04", "gPRO05", "today", "LOC01A", "LOC04A", "LOC05", "LOC06C"}
def flag(store, fname, var, level, text, n=0, weight=1.0):
    f = {"level": level, "text": text}
    store.append(f)
    base = {"fix": 3000, "check": 2000, "info": 1000}[level]
    ALL_FLAGS.append((base + min(n, 500) * weight * 2 + weight * 100, fname, var, f))

KEY_VARS = {"PRO04_year": 3, "PRO05_year": 2.5, "g_conled": 3, "g_recuse": 2.5, "mcountry": 2.5, "PRO08": 2, "PRO06": 2, "PRO07": 1.5, "PRO10": 1.5,
            "egriss_region": 2, "morganization": 2, "PRO02A": 2, "PRO14B": 2, "PRO03B": 1.5, "PRO03C": 1.5, "recommendations": 1.5, "PRO09": 2}
def kw(v): return KEY_VARS.get(v, KEY_VARS.get(v.split(".")[0], 1.0))

YN = {"PRO01", "PRO01A", "FPR01", "ACT02", "ACT03", "ACT05", "FOL01", "GRF02", "PRO08A", "PRO09", "PRO13B", "PRO14", "PRO15", "PRO17", "PRO19", "PRO21"}
CODESETS = {"g_conled": {"1", "2", "3"}, "gLOC01": {"1", "2", "3"}, "LOC01": {"1", "2", "3"}, "PRO03B": {"1", "2", "3", "8"}, "PRO03D": {"1", "2", "8"},
            "PRO06": {"1", "2", "3", "4", "6", "8"}, "UPD25": {"1", "2", "3", "4", "6", "8"}, "UPD02": {"1", "2", "3", "4", "6", "8"}, "PRO08C": {"1", "2", "8"},
            "PRO14B": {"1", "2", "8", "9"}, "LOC04": {"1", "2", "6"}, "FOC02A": {"1", "2", "3", "8", "9"}, "FPR05": {"11", "12", "13", "14", "15", "16", "17", "18", "96"},
            "q_next": {"1", "2", "3", "4"}, "g_recuse": {"IRRS", "IRIS", "IROSS", "Mixed", "Undetermined"},
            "PRO08": {"SURVEY", "ADMINISTRATIVE DATA", "CENSUS", "DATA INTEGRATION", "NON-TRADITIONAL", "STRATEGY", "GUIDANCE/TOOLKIT", "WORKSHOP/TRAINING", "OTHER"}}
CODESETS["PRO08_label"] = CODESETS["PRO08"]
for v in YN: CODESETS[v] = {"1", "2", "8", "9"}
def is_dummy(v):
    return bool(re.match(r"^(PRO07\.|PRO08B\.|PRO10\.|PRO13C[A-EX]$|PRO20\.|PRO22[A-FX]$|FPR04\.|FPR05\.|PRO11[A-HXZ]$|PRO12[A-IXZ]$|ACT04\.|ACT06\.|PRO18\.|g_(exclude|dup|repeat|threshold|check)$|bAll|FOC02A_auto|PRO18_type)", v))

def norm_key(s):
    s = unicodedata.normalize("NFKD", str(s).replace(" ", " "))
    s = "".join(c for c in s if not unicodedata.combining(c))
    s = re.sub(r"\s+", " ", s).strip().casefold()
    return s
YN_WORDS = {"yes": "1", "oui": "1", "si": "1", "sí": "1", "no": "2", "non": "2", "don't know": "8", "dont know": "8", "no response": "9"}
MOJI = re.compile(r"<U\+[0-9A-Fa-f]{4}>|Ã.|â€|�")

# ---------------------------------------------------------------- per-variable summary
def by_year(rows, ycol, years):
    g = collections.OrderedDict((y, []) for y in years)
    for r in rows:
        y = str(r.get(ycol, "")).strip()
        if y in g: g[y].append(r)
    return g

def summarise(fname, flabel, rows, header, years, multi):
    yc = "year"
    G = by_year(rows, yc, years)
    out_vars = []
    order = sorted(range(len(header)), key=lambda i: (SECTIONS.index(section(header[i])), i))
    for i in order:
        v = header[i]
        allvals = [str(r.get(v, "")) for r in rows]
        t = vtype(v, allvals)
        flags = []
        nby = {y: sum(not miss(r.get(v)) for r in G[y]) for y in years}
        mby = {y: {"n": len(G[y]) - nby[y], "pct": round(100 * (len(G[y]) - nby[y]) / len(G[y]), 1) if G[y] else None} for y in years}
        rec = {"name": v, "label": label(v), "section": section(v), "type": t, "n_by_year": nby, "missing_by_year": mby}
        nonmiss = [x for x in allvals if not miss(x)]
        if t == "personal":
            rec["note"] = "personal data: values withheld"
        elif t == "categorical":
            cnt = collections.Counter(nonmiss)
            byv = collections.defaultdict(collections.Counter)
            for y in years:
                for r in G[y]:
                    x = str(r.get(v, ""))
                    if not miss(x): byv[x][y] += 1
            top = [k for k, _ in cnt.most_common()]
            vals = []
            for k in sorted(top[:40], key=lambda k: (not isnum(k), fnum(k) if isnum(k) else 0, k if not isnum(k) else "")):
                vals.append({"v": scrub(k, 80), "by_year": {y: byv[k][y] for y in years}, "total": cnt[k]})
            if len(top) > 40:
                rest = top[40:]
                vals.append({"v": "(other)", "by_year": {y: sum(byv[k][y] for k in rest) for y in years}, "total": sum(cnt[k] for k in rest)})
            rec["values"] = vals
        elif t in ("numeric", "date"):
            st = {}
            for y in years + ["total"]:
                src = rows if y == "total" else G[y]
                xs = [fnum(r.get(v)) if t == "numeric" else serial_year(r.get(v)) for r in src if not miss(r.get(v))]
                xs = [x for x in xs if x is not None]
                st[y] = {"min": fmt(min(xs)), "median": fmt(statistics.median(xs)), "max": fmt(max(xs))} if xs else None
            rec["stats"] = st
            if t == "date": rec["stats_note"] = "calendar year of the date (Excel serials converted)"
            if t == "numeric" and len(set(nonmiss)) <= 40:
                cnt = collections.Counter(nonmiss)
                rec["values"] = [{"v": k, "by_year": {y: sum(1 for r in G[y] if str(r.get(v)) == k) for y in years}, "total": cnt[k]}
                                 for k in sorted(cnt, key=lambda k: fnum(k) if isnum(k) else 0)]
        elif t == "free text":
            cnt = collections.Counter(re.sub(r"\s+", " ", x).strip() for x in nonmiss)
            ph = sum(is_placeholder(x) for x in nonmiss)
            rec["text"] = {"non_empty": len(nonmiss), "non_empty_by_year": nby, "distinct": len(cnt),
                           "top5": [{"v": scrub(k), "n": n} for k, n in cnt.most_common(5)],
                           "placeholder_n": ph, "placeholder_pct": round(100 * ph / len(nonmiss), 1) if nonmiss else 0}
        rec["flags"] = flags
        var_flags(fname, rec, v, t, rows, G, years, multi, flags)
        out_vars.append(rec)
    return {"name": fname, "label": flabel, "rows_by_year": {y: len(G[y]) for y in years}, "vars": out_vars}

def yrs_list(d):
    return ", ".join(f"{y}: {n}" for y, n in d.items() if n)

def var_flags(fname, rec, v, t, rows, G, years, multi, flags):
    w = kw(v)
    nby, mby = rec["n_by_year"], rec["missing_by_year"]
    prev = [y for y in years if y != CUR]
    nonmiss = [str(r.get(v)) for r in rows if not miss(r.get(v))]
    # --- coverage changes
    if multi and CUR in years and G[CUR]:
        filled_before = sum(nby[y] for y in prev)
        if nby[CUR] == 0 and filled_before > 0:
            last = max(y for y in prev if nby[y] > 0)
            DROPPED[fname].append(v)
            if v in SCRIPT_VARS:
                flag(flags, fname, v, "fix", f"{v}: 100% missing in 2026 although GAIN_2026_Clean.R builds it ({filled_before} values in earlier years, last {last}); the label pattern in pick() probably no longer matches the 2026 Kobo export.", filled_before, w * 2)
            elif v in ANALYSIS_VARS:
                flag(flags, fname, v, "check", f"{v}: 100% missing in 2026 but filled before ({filled_before} values, last in {last}); the 2026 script does not carry it, so 2026 is absent from any trend table that uses it.", filled_before, w)
            else:
                flag(flags, fname, v, "info", f"{v}: 100% missing in 2026 (filled before: {filled_before} values, last in {last}); not carried by the 2026 script.", filled_before, 0.3)
        elif nby[CUR] > 0 and filled_before == 0:
            flag(flags, fname, v, "info", f"{v}: new in 2026 ({nby[CUR]} values, empty in 2021-2025); trend tables cannot use it before 2026.", nby[CUR], w * 0.5)
        elif filled_before > 0 and nby[CUR] > 0 and t != "personal":
            # missing share rise vs pooled years where the variable existed
            ex = [y for y in prev if nby[y] > 0]
            pooled = sum(mby[y]["n"] for y in ex) / max(1, sum(len(G[y]) for y in ex)) * 100
            last = ex[-1]
            rise_p, rise_l = mby[CUR]["pct"] - pooled, mby[CUR]["pct"] - mby[last]["pct"]
            if rise_p > 20 and rise_l > 20:
                flag(flags, fname, v, "check", f"{v}: missing share rose to {mby[CUR]['pct']}% in 2026 from {mby[last]['pct']}% in {last} ({round(pooled,1)}% pooled {ex[0]}-{last}); check for a broken label match in the cleaning script or a new skip rule.",
                     int(mby[CUR]["n"]), w)
    if t == "personal" or not nonmiss: return
    # --- whitespace / NBSP / mojibake (any non-id column)
    if t in ("categorical", "free text", "numeric"):
        sp = [x for x in nonmiss if x != x.strip() or "  " in x]
        nb = [x for x in nonmiss if " " in x]
        mj = [x for x in nonmiss if MOJI.search(x)]
        if nb:
            flag(flags, fname, v, "fix", f"{v}: {len(nb)} values contain non-breaking spaces" + (f" (e.g. {scrub(nb[0],40)!r})" if t == "categorical" else "") + f"; replace \\u00a0 with a normal space.", len(nb), w)
        if sp and t == "categorical":
            flag(flags, fname, v, "fix", f"{v}: {len(sp)} values have leading/trailing or double spaces (e.g. {scrub(sp[0],40)!r}); apply str_squish().", len(sp), w)
        elif sp and len(sp) > 10:
            flag(flags, fname, v, "info", f"{v}: {len(sp)} text values have leading/trailing or double spaces; squish before matching.", len(sp), 0.3)
        if mj:
            yrs = collections.Counter(str(r.get("year")) for r in rows if MOJI.search(str(r.get(v, ""))))
            flag(flags, fname, v, "fix", f"{v}: {len(mj)} values have encoding damage such as '<U+00E9>' or 'Ã©'" + (f" (e.g. {scrub(mj[0],50)!r})" if t == "categorical" else "") + f"; by year {yrs_list(dict(sorted(yrs.items())))}. " + ("The .xlsx copy of this file has the correct characters, so the CSV writer is at fault: write it with readr::write_csv() or write.csv(..., fileEncoding = 'UTF-8')." if fname.endswith(".csv") else "Repair the escapes."), len(mj), w if v in ("mcountry", "morganization", "PRO03C", "LOC03") else 0.4)
    # --- mixed coding
    if t == "categorical":
        groups = collections.defaultdict(collections.Counter)
        for x in nonmiss:
            k = norm_key(x)
            k = YN_WORDS.get(k, k) if (v in YN or v in CODESETS) else k
            k = re.sub(r"^[a-z]\. ", "", k)  # "H. WORKSHOP/TRAINING" vs "WORKSHOP/TRAINING"
            groups[k][x] += 1
        mixed = {k: c for k, c in groups.items() if len(c) > 1}
        if mixed:
            ex = "; ".join(" / ".join(f"{a!r}({n})" for a, n in c.most_common(4)) for k, c in list(sorted(mixed.items(), key=lambda kv: -sum(kv[1].values())))[:4])
            n = sum(sum(c.values()) - c.most_common(1)[0][1] for c in mixed.values())
            flag(flags, fname, v, "fix", f"{v}: same answer coded {len(mixed)} different ways (case/spaces/letter prefix/text vs code): {ex}. Harmonise to one spelling.", n, w)
        textcodes = [x for x in nonmiss if (v in YN) and not isnum(x)]
        if textcodes:
            flag(flags, fname, v, "fix", f"{v}: {len(textcodes)} yes/no answers stored as text ({', '.join(sorted(set(textcodes))[:4])}) instead of 1/2/8/9.", len(textcodes), w)
        # literal NA strings
        NA_SET = ("na", "n/a", "nan", "null") if v == "recommendations" else ("na", "n/a", "undefined", "nan", "null")
        na = [x for x in nonmiss if norm_key(x) in NA_SET]
        if na:
            yrs = collections.Counter(str(r.get("year")) for r in rows if norm_key(str(r.get(v, ""))) in NA_SET)
            flag(flags, fname, v, "check", f"{v}: {len(na)} values are a placeholder string ({', '.join(sorted(set(na)))}) rather than blank; by year {yrs_list(dict(sorted(yrs.items())))}. Recode to missing.", len(na), w)
    # --- documented code sets
    cs = CODESETS.get(v) or ({"0", "1"} if is_dummy(v) else None)
    if cs and t in ("categorical", "numeric"):
        bad = collections.Counter(x for x in nonmiss if x.strip() not in cs and not (v in YN and norm_key(x) in YN_WORDS))
        if bad:
            yrs = collections.Counter(str(r.get("year")) for r in rows if not miss(r.get(v)) and str(r.get(v)).strip() not in cs)
            flag(flags, fname, v, "fix", f"{v}: {sum(bad.values())} values outside the documented codes {{{', '.join(sorted(cs))}}}: {', '.join(f'{k!r}({n})' for k, n in bad.most_common(6))}; by year {yrs_list(dict(sorted(yrs.items())))}.", sum(bad.values()), w)
        if v == "PRO06":
            early4 = sum(1 for y in years if y != CUR for r in G[y] if str(r.get(v)).strip() == "4")
            if early4:
                flag(flags, fname, v, "check", f"PRO06: {early4} examples before 2026 coded 4 (ongoing/recurring), a code only added in 2026.", early4, w)
    # --- new / dropped values
    if multi and t == "categorical" and CUR in years and len(set(nonmiss)) > 1 and not is_dummy(v) and v not in ("year", "ryear", "parent_table_name", "_parent_table_name", "mcountry", "PRO03C", "LOC03", "LOC06C", "morganization"):
        seen = {y: {str(r.get(v)) for r in G[y] if not miss(r.get(v))} for y in years}
        allnk = {}
        for y in years:
            for x in seen[y]: allnk.setdefault(re.sub(r"^[a-z]\. ", "", norm_key(x)), set()).add(y)
        before = set().union(*[seen[y] for y in years if y != CUR])
        if before and seen[CUR]:
            only26 = sorted(x for x in seen[CUR] - before if allnk[re.sub(r"^[a-z]\. ", "", norm_key(x))] == {CUR})
            if only26:
                cnt = collections.Counter(str(r.get(v)) for r in G[CUR])
                doc = (v == "PRO06" and only26 == ["4"])
                flag(flags, fname, v, "info" if doc else "check",
                     f"{v}: value(s) appearing only in 2026: {', '.join(f'{scrub(k,40)!r}({cnt[k]})' for k in only26[:6])}{' …' if len(only26) > 6 else ''}." + (" Documented new code (ongoing/recurring)." if doc else " Confirm they are real new categories, not a recoding change."),
                     sum(cnt[k] for k in only26), w * (0.5 if doc else 1))
            gone = [k for k in sorted(before - seen[CUR]) if CUR not in allnk[re.sub(r"^[a-z]\. ", "", norm_key(k))]]
            last_years = [y for y in years if y != CUR and seen[y]]
            gone_recent = [k for k in gone if last_years and k in seen[last_years[-1]]]
            if gone_recent:
                cnt = collections.Counter(nonmiss)
                flag(flags, fname, v, "check", f"{v}: value(s) used in {last_years[-1]} but absent in 2026: {', '.join(f'{scrub(k,40)!r}({cnt[k]})' for k in gone_recent[:6])}{' …' if len(gone_recent) > 6 else ''}. Check the 2026 recode still produces them (e.g. a \"Don't know\" now set to blank).",
                     sum(cnt[k] for k in gone_recent), w * 0.8)
    # --- placeholder text in titles/descriptions
    if v in ("PRO02A", "PRO03", "project", "PRO13", "_FPR02", "FPR06", "PRO14C", "PRO07a", "PRO08_other", "PRO06A", "PRO18", "PRO20A") and t in ("free text", "categorical"):
        ph = [r for r in rows if not miss(r.get(v)) and is_placeholder(r.get(v))]
        if ph:
            yrs = collections.Counter(str(r.get("year")) for r in ph)
            vs = collections.Counter(re.sub(r"\s+", " ", str(r.get(v))).strip() for r in ph)
            lvl = "fix" if v in ("PRO02A", "PRO03", "project", "_FPR02") else "check"
            flag(flags, fname, v, lvl, f"{v}: {len(ph)} placeholder answers ({', '.join(f'{k!r}({n})' for k, n in vs.most_common(5))}); by year {yrs_list(dict(sorted(yrs.items())))}. Set to blank (or fill from the source form) so they are not counted as content.",
                 len(ph), w * (1.5 if lvl == "fix" else 0.8))
        if v in ("PRO02A", "_FPR02"):
            short = [str(r.get(v)) for r in rows if not miss(r.get(v)) and len(str(r.get(v)).strip()) < 6 and not is_placeholder(r.get(v))]
            if short:
                flag(flags, fname, v, "check", f"{v}: {len(short)} titles shorter than 6 characters ({', '.join(repr(s) for s in short[:5])}); check they identify the example.", len(short), w)
            plus = [str(r.get(v)) for r in rows if "+" in str(r.get(v)) and " " not in str(r.get(v)).strip()]
            if plus:
                flag(flags, fname, v, "fix", f"{v}: {len(plus)} titles are URL-encoded with '+' instead of spaces (e.g. {scrub(plus[0],50)!r}); replace '+' with spaces.", len(plus), w)

# ---------------------------------------------------------------- cross-variable checks
def file_flags(fname, fobj, rows, years):
    V = {x["name"]: x for x in fobj["vars"]}
    def add(var, level, text, n, w=None):
        if var not in V: return
        flag(V[var]["flags"], fname, var, level, text, n, w if w is not None else kw(var))
    def yc(rs): return yrs_list(dict(sorted(collections.Counter(str(r.get("year")) for r in rs).items())))
    h = set(rows[0].keys()) if rows else set()

    # --- start / end years
    for v, raw in (("PRO04_year", "PRO04"), ("PRO05_year", "PRO05")):
        if v not in h: continue
        vals = [(r, fnum(r.get(v))) for r in rows if not miss(r.get(v))]
        trunc = [r for r, x in vals if x is not None and raw in h and isnum(r.get(raw)) and fnum(r.get(raw)) > 30000 and x == int(str(int(fnum(r.get(raw))))[:4])]
        if trunc:
            add(v, "fix", f"{v}: {len(trunc)} values are the first 4 digits of an Excel date serial (e.g. {raw}={trunc[0].get(raw)} became {trunc[0].get(v)}); by year {yc(trunc)}. GAIN_2026_Clean.R yr() uses substr(x,1,4) on the serial. Convert with as.Date(as.numeric(x), origin='1899-12-30') before taking the year.",
                len(trunc), 4)
        ph = [r for r, x in vals if x in (9999,) or (x is not None and x >= 2958)]
        ph9999 = [r for r, x in vals if x == 9999]
        if ph9999:
            add(v, "check", f"{v}: {len(ph9999)} values are the 9999 placeholder (no date / open-ended); by year {yc(ph9999)}. Recode to missing (or a separate 'open-ended' flag) before computing durations or 'started in year' counts.", len(ph9999), 2)
        tt = set(map(id, trunc))
        bad = [r for r, x in vals if x is not None and x != 9999 and not (1990 <= x <= 2035) and id(r) not in tt]
        if bad:
            add(v, "fix", f"{v}: {len(bad)} values outside 1990-2035 (not explained by the serial truncation): {', '.join(sorted({str(r.get(v)) for r in bad})[:8])}; by year {yc(bad)}.", len(bad), 3)
    if "PRO04_year" in h and "PRO05_year" in h:
        eb = []
        for r in rows:
            a, b = serial_year(r.get("PRO04")) if "PRO04" in h and not miss(r.get("PRO04")) else fnum(r.get("PRO04_year")), serial_year(r.get("PRO05")) if "PRO05" in h and not miss(r.get("PRO05")) else fnum(r.get("PRO05_year"))
            if a and b and a != 9999 and b != 9999 and b < a: eb.append(r)
        if eb:
            add("PRO05_year", "check", f"PRO05_year: {len(eb)} examples end before they start (dates read from PRO04/PRO05); by year {yc(eb)}.", len(eb), 2)
        # reported example that started after the survey year
        late = [r for r in rows if serial_year(r.get("PRO04")) and serial_year(r.get("PRO04")) != 9999 and str(r.get("year")).isdigit() and serial_year(r.get("PRO04")) > int(r.get("year"))]
        if late:
            add("PRO04_year", "check", f"PRO04_year: {len(late)} examples start after the survey year they were reported in (design-phase or typo); by year {yc(late)}.", len(late), 1.5)
    if "gPRO04" in h:
        g9 = [r for r in rows if serial_year(r.get("gPRO05")) == 9999]
        if g9: add("gPRO05", "info", f"gPRO05: {len(g9)} parent examples carry the 9999-12-31 open-ended date placeholder (serial 2958101).", len(g9), 0.5)

    # --- year vs ryear
    if "ryear" in h:
        d = [r for r in rows if str(r.get("year")) != str(r.get("ryear"))]
        if d: add("ryear", "check", f"ryear differs from year in {len(d)} rows.", len(d))
        else: add("ryear", "info", "ryear is identical to year in every row; one of them is redundant.", 0, 0.2)

    # --- g_conled rule
    if {"g_conled", "gLOC01"} <= h:
        hasd = "PRO03D" in h
        bad = []
        for r in rows:
            l, d, g = str(r.get("gLOC01")).strip(), str(r.get("PRO03D", "")).strip(), str(r.get("g_conled")).strip()
            exp = "1" if l == "1" else ("1" if l == "2" and d == "1" else ("2" if l == "2" else ("3" if l == "3" else "")))
            if not hasd and l == "2": continue
            if exp != g: bad.append((r, exp, g))
        if bad:
            combos = collections.Counter(f"gLOC01={r.get('gLOC01')},PRO03D={r.get('PRO03D','') or 'blank'}: g_conled={g} expected {e or 'blank'}" for r, e, g in bad)
            add("g_conled", "fix", f"g_conled disagrees with the rule (gLOC01 1→1; 2 & PRO03D 1→1; 2→2; 3→3) in {len(bad)} rows; by year {yc([b[0] for b in bad])}. Most common: {'; '.join(f'{k} ({n})' for k, n in combos.most_common(4))}.", len(bad), 4)
    # --- g_recuse rule
    if {"g_recuse", "PRO09"} <= h:
        bad, inc = [], []
        for r in rows:
            p9 = str(r.get("PRO09")).strip()
            a, b, c = (str(r.get(k, "")).strip() == "1" for k in ("PRO10.A", "PRO10.B", "PRO10.C"))
            s = a + b + c
            exp = "Undetermined"
            if p9 == "1":
                if s == 1: exp = "IRRS" if a else ("IRIS" if b else "IROSS")
                elif s > 1: exp = "Mixed"
            if exp != str(r.get("g_recuse")).strip(): bad.append((r, exp))
            if p9 == "1" and s == 0 and (str(r.get("PRO10.Z", "")).strip() == "1" or "none of these" in str(r.get("PRO10", "")).lower()):
                inc.append(r)
            if p9 in ("2", "8") and s > 0: inc.append(r)
        if bad:
            combos = collections.Counter(f"stored {r.get('g_recuse')} vs rule {e}" for r, e in bad)
            add("g_recuse", "fix", f"g_recuse inconsistent with PRO09/PRO10.A-C in {len(bad)} rows; by year {yc([b[0] for b in bad])}. {'; '.join(f'{k} ({n})' for k, n in combos.most_common(4))}.", len(bad), 3.5)
        if inc:
            add("PRO09", "check", f"PRO09 contradicts PRO10 in {len(inc)} rows (PRO09=yes but PRO10 'none/don't know', or PRO09=no/don't know but a recommendation ticked); by year {yc(inc)}. These fall into g_recuse 'Undetermined' or are counted as used.", len(inc), 2.5)
    # --- multi-select text vs dummies
    for txt, dm in (("PRO07", {"PRO07.A": r"refug", "PRO07.B": r"\bidps?\b|internally", "PRO07.C": r"stateless", "PRO07.H": r"host"}),
                    ("PRO10", {"PRO10.A": r"\birrs\b", "PRO10.B": r"\biris\b", "PRO10.C": r"\iross\b"})):
        if txt not in h: continue
        bad = []
        for r in rows:
            t = str(r.get(txt, "")).lower()
            if miss(t): continue
            for d, rx in dm.items():
                if d not in h or miss(r.get(d)): continue
                has = bool(re.search(rx.replace("\\i", "i"), t))
                if has != (str(r.get(d)).strip() == "1"):
                    bad.append((r, d)); break
        if bad:
            add(txt, "check", f"{txt}: the answer text disagrees with its tick-box dummies in {len(bad)} rows (e.g. text names refugees but {bad[0][1]}=0); by year {yc([b[0] for b in bad])}. Tables use the dummies; re-derive them from the text or vice versa.", len(bad), 2)
    # --- PRO08 vs PRO08_label
    if {"PRO08", "PRO08_label"} <= h:
        d = [r for r in rows if not miss(r.get("PRO08_label")) and norm_key(r.get("PRO08")) != norm_key(r.get("PRO08_label"))]
        if d: add("PRO08_label", "check", f"PRO08_label differs from PRO08 in {len(d)} rows (e.g. {scrub(str(d[0].get('PRO08')),30)!r} vs {scrub(str(d[0].get('PRO08_label')),30)!r}); by year {yc(d)}. Keep one main-source variable.", len(d), 1.5)
        multi = [r for r in rows if len([k for k in CODESETS["PRO08"] if re.search(r"(^|\s|\. )" + re.escape(k) + r"($|\s)", str(r.get("PRO08")).upper())]) > 1]
        if multi:
            add("PRO08", "check", f"PRO08: {len(multi)} rows hold several sources in the 'main source' field (e.g. {scrub(str(multi[0].get('PRO08')),40)!r}); by year {yc(multi)}. Main source should be single; move the rest to PRO08B.", len(multi), 2)
    # --- region checks
    if {"egriss_region", "mcountry"} <= h:
        un = collections.Counter(str(r.get("mcountry")) for r in rows if not miss(r.get("mcountry")) and str(r.get("egriss_region")).strip() == "Other")
        if un:
            add("egriss_region", "fix", f"egriss_region is 'Other' for {sum(un.values())} rows that do have a country: {', '.join(f'{k}({n})' for k, n in un.most_common(8))}. Add these to the country_name sheet.", sum(un.values()), 3)
        nc = [r for r in rows if miss(r.get("mcountry")) and str(r.get("egriss_region")).strip() == "Other"]
        if nc:
            add("egriss_region", "info", f"egriss_region 'Other' = no country for {len(nc)} rows (global/regional examples or international respondents); by year {yc(nc)}. Label it 'Global/regional' in tables rather than 'Other'.", len(nc), 1)
        if "unhcr_region" in h:
            mis = collections.Counter(str(r.get("mcountry")) for r in rows if not miss(r.get("mcountry")) and miss(r.get("unhcr_region")))
            if mis: add("unhcr_region", "fix", f"unhcr_region missing for {sum(mis.values())} rows with a country: {', '.join(f'{k}({n})' for k, n in mis.most_common(8))}.", sum(mis.values()), 2)
    if {"region", "egriss_region"} <= h:
        r25 = sum(1 for r in rows if not miss(r.get("region")) and miss(r.get("egriss_region")))
        r26 = sum(1 for r in rows if miss(r.get("region")) and not miss(r.get("egriss_region")))
        if r25 and r26:
            add("egriss_region", "fix", f"EGRISS region is split across two columns: 'region' holds it for {r25} rows (2025, with non-breaking spaces) and 'egriss_region' for {r26} rows (2026). Coalesce into egriss_region (squished) so 2025 vs 2026 tables by region work.", r25, 2.5)
    # --- recommendations 'undefined'
    if "recommendations" in h:
        u = [r for r in rows if str(r.get("recommendations")).strip() == "undefined"]
        if u: add("recommendations", "check", f"recommendations: {len(u)} rows hold the Kobo placeholder 'undefined'; by year {yc(u)}. Set to blank; the field is a label of the repeat, not an answer.", len(u), 1.5)
        langs = [r for r in rows if re.search(r"[؀-ۿ]|NO SABE|Ninguna|ninguna", str(r.get("recommendations")))]
        if langs: add("recommendations", "fix", f"recommendations: {len(langs)} values are in Arabic/Russian/Spanish/French (e.g. 'NO SABE', 'Ninguna de estas…', 'Aucun…'); by year {yc(langs)}. Map to the English labels (Don't know / None of these).", len(langs), 1.5)
    if "_recommendation" in h:
        langs = [r for r in rows if re.search(r"[؀-ۿ]|Ninguna|NO SABE", str(r.get("_recommendation")))]
        if langs: add("_recommendation", "fix", f"_recommendation: {len(langs)} values are in Arabic/Russian/Spanish/French; by year {yc(langs)}. Map to IRRS/IRIS/IROSS/None/Don't know.", len(langs), 1.5)
        nonrec = [r for r in rows if norm_key(r.get("_recommendation")) not in ("irrs", "iris", "iross")]
        if nonrec: add("_recommendation", "check", f"_recommendation: {len(nonrec)} component rows are for 'None'/'Don't know' rather than IRRS/IRIS/IROSS; by year {yc(nonrec)}. Drop them from component tables.", len(nonrec), 1.2)
    # --- PRO14B 2026 don't know
    if "PRO14B" in h and "2026" in years:
        prev8 = sum(1 for r in rows if str(r.get("year")) != CUR and str(r.get("PRO14B")).strip() == "8")
        cur8 = sum(1 for r in rows if str(r.get("year")) == CUR and str(r.get("PRO14B")).strip() == "8")
        if prev8 and not cur8:
            add("PRO14B", "fix", f"PRO14B: 'Don't know' was coded 8 in 2021-2024 ({prev8} rows) but the 2026 script sets it to blank, so 2026 'don't know' is indistinguishable from no answer. Code it 8 in GAIN_2026_Clean.R.", prev8, 2.5)

    # --- duplicate examples
    if "PRO02A" in h and "morganization" in h:
        def tk(r): return re.sub(r"[^a-z0-9]+", " ", norm_key(str(r.get("PRO02A")).replace("+", " "))).strip()
        g = collections.defaultdict(list)
        for r in rows:
            if not miss(r.get("PRO02A")) and not is_placeholder(r.get("PRO02A")): g[(str(r.get("year")), norm_key(r.get("morganization")), tk(r))].append(r)
        d = {k: v for k, v in g.items() if len(v) > 1}
        if d:
            ex = "; ".join(f"{k[0]} {scrub(k[1],35)}: {scrub(k[2],40)!r} x{len(v)}" for k, v in list(d.items())[:4])
            add("PRO02A", "check", f"PRO02A: {len(d)} titles repeated within the same organisation and year ({sum(len(v) for v in d.values())} rows), e.g. {ex}. Confirm they are distinct examples (g_dup).", sum(len(v) - 1 for v in d.values()), 2)
        x = collections.defaultdict(set)
        for (y, o, t), v in g.items(): x[(o, t)].add(y)
        rep = [(k, ys) for k, ys in x.items() if CUR in ys and len(ys) > 1]
        if rep:
            add("PRO02A", "info", f"PRO02A: {len(rep)} 2026 example titles exactly match a title from the same organisation in an earlier year (e.g. {scrub(rep[0][0][0],30)}: {scrub(rep[0][0][1],40)!r} in {', '.join(sorted(rep[0][1]))}); recurring work is allowed but check g_repeat.", len(rep), 1)

    # --- audit file
    if fname.startswith("audit"):
        flagsum = collections.Counter()
        for r in rows:
            ex = str(r.get("g_exclude")).strip() == "1"
            any_ = any(str(r.get(k)).strip() == "1" for k in ("g_dup", "g_repeat", "g_threshold"))
            if ex and not any_: flagsum["excluded with no dup/repeat/threshold flag (consent 'No' or dropped form)"] += 1
            if any_ and not ex: flagsum["dup/repeat/threshold flag but not excluded"] += 1
            if not miss(r.get("g_threshold_reason")) and str(r.get("g_threshold")).strip() != "1": flagsum["threshold reason given but kept"] += 1
            if str(r.get("g_check")).strip() == "1" and ex: flagsum["g_check=1 on an excluded row"] += 1
        for k, n in flagsum.items():
            add("g_exclude" if "excluded" in k or "not excluded" in k else ("g_threshold_reason" if "reason" in k else "g_check"),
                "fix" if "not excluded" in k else ("info" if "consent" in k or "reason" in k else "check"), f"Audit: {n} rows — {k}.", n, 1.5)
        kept = sum(1 for r in rows if str(r.get("g_exclude")).strip() == "0")
        add("g_exclude", "info", f"Audit: {len(rows)} 2026 examples, {len(rows)-kept} excluded, {kept} kept (dup {sum(str(r.get('g_dup'))=='1' for r in rows)}, repeat {sum(str(r.get('g_repeat'))=='1' for r in rows)}, below threshold {sum(str(r.get('g_threshold'))=='1' for r in rows)}, kept-but-Check {sum(str(r.get('g_check'))=='1' and str(r.get('g_exclude'))=='0' for r in rows)}).", 0, 0.3)

# ---------------------------------------------------------------- country and organisation names
RENAME = {"United Kingdom of Great Britain and Northern Ireland": "United Kingdom", "Côte d’Ivoire": "Côte d'Ivoire", "Palestinian Territories": "State of Palestine",
          "Turkey": "Turkiye", "Türkiye": "Turkiye", "Rep. of Chad": "Chad", "Moldova": "Republic of Moldova", "Congo - Kinshasa": "Democratic Republic of the Congo",
          "Congo - Brazzaville": "Republic of the Congo", "Netherlands": "Netherlands (Kingdom of the)", "Cape Verde": "Cabo Verde"}
def ckey(s):
    s = norm_key(s).replace("’", "'").replace("&", "and")
    s = re.sub(r"\(.*?\)|\*", " ", s)
    s = re.sub(r"\b(the|of|rep|republic|kingdom|state|plurinational|bolivarian|islamic|federal|united republic)\b", " ", s)
    s = re.sub(r"[^a-z]+", "", s)
    return {"turkey": "turkiye", "capeverde": "caboverde", "congokinshasa": "democraticcongo", "congobrazzaville": "congo", "palestinianterritories": "palestine",
            "unitedkingdomgreatbritainandnorthernireland": "unitedkingdom", "ivorycoast": "cotedivoire", "unitedstatesamerica": "unitedstates", "usa": "unitedstates"}.get(s, s)
CTY_COLS = ["mcountry", "PRO03C", "LOC03", "LOC06C"]

def country_flags(datasets, fobjs):
    glob = collections.defaultdict(collections.Counter)
    for fname, (h, rows) in datasets.items():
        for c in CTY_COLS:
            if c in h:
                for r in rows:
                    if not miss(r.get(c)): glob[ckey(r[c])][str(r[c])] += 1
    canon = {}
    for k, cnt in glob.items():
        known = [RENAME[x] for x in cnt if x in RENAME]
        canon[k] = known[0] if known else max(cnt, key=lambda s: (s not in RENAME, "*" not in s, s == s.strip(), cnt[s])).replace("*", "")
    for fname, (h, rows) in datasets.items():
        V = {x["name"]: x for x in fobjs[fname]["vars"]}
        for c in CTY_COLS:
            if c not in h: continue
            off = collections.Counter()
            yrs = collections.Counter()
            for r in rows:
                x = r.get(c)
                if miss(x): continue
                x = str(x)
                if x != canon[ckey(x)] or x in RENAME:
                    off[(x, canon[ckey(x)])] += 1; yrs[str(r.get("year"))] += 1
            if off:
                ex = "; ".join(f"{a!r}→{b!r}({n})" for (a, b), n in off.most_common(8))
                flag(V[c]["flags"], fname, c, "fix", f"{c}: {sum(off.values())} country names do not match the spelling used elsewhere: {ex}; by year {yrs_list(dict(sorted(yrs.items())))}. Add them to rename_cty / the country_name sheet (for 'Kosovo*' keep the asterisk only as a table footnote, not in the key).", sum(off.values()), kw(c) * (1 if c == "mcountry" else 0.8))
            if c == "mcountry" and "PRO03C" in h:
                d = [r for r in rows if not miss(r.get("PRO03C")) and not miss(r.get("mcountry")) and ckey(r["PRO03C"]) != ckey(r["mcountry"])]
                if d: flag(V[c]["flags"], fname, c, "check", f"mcountry differs from the example country PRO03C in {len(d)} rows (e.g. {d[0]['PRO03C']!r} vs {d[0]['mcountry']!r}).", len(d), 1.5)

def okey(s):
    s = norm_key(s)
    s = re.sub(r"\(.*?\)", " ", s)
    s = re.sub(r"\b(the|of|and|for|de|la|du|des|el|del|national|nacional)\b", " ", s)
    return re.sub(r"[^a-z0-9]+", "", s)
def org_flags(datasets, fobjs):
    for fname in ("analysis_ready_group_roster.csv", "analysis_ready_main_roster.csv"):
        h, rows = datasets[fname]
        V = {x["name"]: x for x in fobjs[fname]["vars"]}
        bycty = collections.defaultdict(collections.Counter)
        for r in rows:
            if not miss(r.get("morganization")): bycty[str(r.get("mcountry") or "(no country)").strip() or "(no country)"][str(r["morganization"])] += 1
        pairs = []
        for cty, cnt in bycty.items():
            names = sorted(cnt)
            for i in range(len(names)):
                for j in range(i + 1, len(names)):
                    a, b = names[i], names[j]
                    ka, kb = okey(a), okey(b)
                    if not ka or not kb: continue
                    acr_a = re.findall(r"\(([^)]+)\)", a); acr_b = re.findall(r"\(([^)]+)\)", b)
                    same = ka == kb or difflib.SequenceMatcher(None, ka, kb).ratio() >= 0.9 or (acr_a and acr_b and norm_key(acr_a[-1]) == norm_key(acr_b[-1]) and len(acr_a[-1]) > 2)
                    if same: pairs.append((cty, a, b, cnt[a] + cnt[b]))
        if pairs:
            pairs.sort(key=lambda p: -p[3])
            for cty, a, b, n in pairs[:12]:
                flag(V["morganization"]["flags"], fname, "morganization", "check", f"morganization near-duplicates in {cty}: {scrub(a,60)!r} / {scrub(b,60)!r} ({n} rows). Add one to inst_code_errata so both map to one canonical name.", n, 1.6)
            if len(pairs) > 12:
                flag(V["morganization"]["flags"], fname, "morganization", "info", f"morganization: {len(pairs)-12} further near-duplicate pairs not listed.", len(pairs) - 12, 0.5)

def link_flags(datasets, fobjs):
    gh, grows = datasets["analysis_ready_group_roster.csv"]; mh, mrows = datasets["analysis_ready_main_roster.csv"]
    mk = {str(r.get("pindex2")) for r in mrows}
    orphan = [r for r in grows if str(r.get("pindex2")) not in mk]
    GV = {x["name"]: x for x in fobjs["analysis_ready_group_roster.csv"]["vars"]}
    MV = {x["name"]: x for x in fobjs["analysis_ready_main_roster.csv"]["vars"]}
    if orphan:
        yrs = collections.Counter(str(r.get("year")) for r in orphan)
        flag(GV["pindex2"]["flags"], "analysis_ready_group_roster.csv", "pindex2", "fix", f"pindex2: {len(orphan)} examples have no matching respondent in the main roster; by year {yrs_list(dict(sorted(yrs.items())))}. Respondent-level joins (country, organisation type) will drop them.", len(orphan), 2.5)
    gk = collections.Counter(str(r.get("pindex2")) for r in grows)
    m26 = [r for r in mrows if str(r.get("year")) == CUR]
    noex = [r for r in m26 if gk[str(r.get("pindex2"))] == 0 and (fnum(r.get("count_PRO02A")) or 0) > 0]
    if noex:
        flag(MV["count_PRO02A"]["flags"], "analysis_ready_main_roster.csv", "count_PRO02A", "info", f"count_PRO02A: {len(noex)} 2026 respondents reported examples but none survive in the example file (all excluded in review).", len(noex), 1)
    mism = [r for r in m26 if gk[str(r.get("pindex2"))] > (fnum(r.get("count_PRO02A")) or 0)]
    if mism:
        flag(MV["count_PRO02A"]["flags"], "analysis_ready_main_roster.csv", "count_PRO02A", "check", f"count_PRO02A: {len(mism)} 2026 respondents have more examples in the example file than count_PRO02A says.", len(mism), 1.5)
    # 2026 respondents without consent kept
    c = [r for r in m26 if str(r.get("INT02")).strip() not in ("Yes", "1")]
    if c:
        flag(MV["INT02"]["flags"], "analysis_ready_main_roster.csv", "INT02", "check", f"INT02: {len(c)} 2026 respondents kept without a recorded consent 'Yes'.", len(c), 2)

# ---------------------------------------------------------------- main
FILES = [("analysis_ready_group_roster.csv", "Examples 2021-2026 (one row per example)", YEARS, True),
         ("analysis_ready_main_roster.csv", "Respondents / questionnaires 2021-2026", YEARS, True),
         ("analysis_ready_group_roster2.xlsx", "Future examples reported in 2026 (planned for 2027)", ["2026"], False),
         ("analysis_ready_repeat_PRO11_PRO12.xlsx", "Components of the recommendations used, 2025-2026", ["2025", "2026"], True),
         ("analysis_ready_updates_2026.xlsx", "Updates on examples reported in earlier rounds, 2026", ["2026"], False),
         ("audit_2026_examples.xlsx", "Audit: every 2026 example including excluded ones", ["2026"], False)]
datasets, fobjs, files = {}, {}, []
for fname, flabel, years, multi in FILES:
    h, rows = load(fname)
    datasets[fname] = (h, rows)
    fo = summarise(fname, flabel, rows, h, years, multi)
    file_flags(fname, fo, rows, years)
    fobjs[fname] = fo; files.append(fo)
    V = {x["name"]: x for x in fo["vars"]}
    if fname.endswith(".csv"):
        bad = [r for r in rows if any(MOJI.search(str(x)) for x in r.values())]
        if bad:
            yrs = collections.Counter(str(r.get("year")) for r in bad)
            flag(V["index"]["flags"], fname, "index", "check", f"{fname}: {len(bad)} rows have garbled characters in free text (e.g. 'Â', 'â€œ' where a space or quote mark was); by year {yrs_list(dict(sorted(yrs.items())))}. They are in the published history itself, not added by the 2026 script. Repair only on Filip's say (replace 'Â' with a space, 'â€œ'/'â€' with quote marks).", len(bad), 2)
    if DROPPED[fname]:
        flag(V["year"]["flags"], fname, "year", "check", f"{len(DROPPED[fname])} columns filled in earlier years are entirely empty in 2026: {', '.join(DROPPED[fname][:40])}{' …' if len(DROPPED[fname]) > 40 else ''}. Decide per column whether 2026 should be mapped or the column retired.", len(DROPPED[fname]), 1.2)
    if not multi:
        empty = [x["name"] for x in fo["vars"] if sum(x["n_by_year"].values()) == 0]
        for e in empty:
            if e in SCRIPT_VARS:
                flag(V[e]["flags"], fname, e, "fix", f"{e}: entirely empty in {fname} although GAIN_2026_Clean.R builds it; the Kobo label pattern probably did not match.", len(rows), 1.5)
        if empty:
            flag(V[empty[0]]["flags"], fname, empty[0], "info", f"{len(empty)} columns are entirely empty in this file: {', '.join(empty)}.", len(empty), 0.3)
country_flags(datasets, fobjs)
org_flags(datasets, fobjs)
link_flags(datasets, fobjs)

# duplicates: audit flags duplicate those in the roster for 2026; downweight audit in the top list
cnt = collections.Counter(f["level"] for _, _, _, f in ALL_FLAGS)
PRIORITY = [r"^PRO0[45]_year\|.*first 4 digits", r"^PRO14C\|.*GAIN_2026_Clean", r"^PRO14B\|", r"^PRO05_year\|.*9999 placeholder", r"^recommendations\|.*Kobo placeholder",
            r"^recommendations\|.*Arabic", r"^PRO07\|.*coded", r"^PRO13\|.*placeholder", r"^PRO08\|.*several sources", r"^(mcountry|PRO03C)\|.*do not match", r"^g_conled\|.*disagrees",
            r"^PRO09\|", r"^year\|.*columns filled", r"^egriss_region\|.*split", r"^LOC04\|.*missing share", r"^morganization\|.*near-dup", r"^index\|.*U\+xxxx",
            r"^PRO02A\|.*repeated", r"^g_exclude\|.*g_check=1", r"^PRO08_label\|.*differs", r"^PRO04_year\|.*9999", r"^_recommendation\|.*component rows", r"^PRO1[457]\|.*only in 2026",
            r"^PRO0[45]_year\|.*outside 1990"]
def prio(var, f):
    k = var + "|" + f["text"]
    for i, rx in enumerate(PRIORITY):
        if re.search(rx, k): return 100000 - i * 1000
    return 0
ranked = sorted(ALL_FLAGS, key=lambda x: -(prio(x[2], x[3]) + x[0] * (0.6 if x[1].startswith("audit") else 1)))
top, seen = [], set()
pervar = collections.Counter()
for s, fn, var, f in ranked:
    if pervar[var] >= (2 if var != "index" else 2) or (fn.startswith("audit") and pervar[var]): continue
    key = (var, re.sub(r"\d+", "#", f["text"])[:45])
    if key in seen: continue
    seen.add(key)
    top.append({"file": fn, "var": var, "level": f["level"], "text": f["text"]}); pervar[var] += 1
    if len(top) == 25: break
res = {"built_at": datetime.datetime.now().isoformat(timespec="seconds"), "years": YEARS, "files": files,
       "summary": {"fix": cnt["fix"], "check": cnt["check"], "info": cnt["info"], "top": top}}
os.makedirs(OUT, exist_ok=True)
with open(os.path.join(OUT, "freq.json"), "w", encoding="utf-8") as fh:
    json.dump(res, fh, ensure_ascii=False, separators=(",", ":"))
print(json.dumps(res["summary"]["fix"]), cnt, os.path.getsize(os.path.join(OUT, "freq.json")))
for t in top: print(t["level"], t["file"][:22], t["var"], "|", t["text"][:230])
