"""Page count of the GAIN Tables 2026 print layout against the published GAIN Tables 2025 (second edition, May 2026).

usage: python3 pages_vs_2025.py <tables dir>      (reads <tables dir>/print.html, writes <tables dir>/pages.json)
The 2025 figures were counted from the published PDF (38 pages); they do not change.
"""
import json, os, re, sys
from collections import Counter

P2025 = {"total": 38, "tables": 27, "n_tables": 25, "profiles": 0, "maps": 2, "annexes": 4, "front": 4, "back": 1,
         "tables_list": ["1.1", "1.2", "1.3", "1.4.a", "1.4.b", "1.5", "1.6", "2.1", "2.2", "2.3", "2.4", "2.5", "2.6", "2.7", "2.8", "2.9",
                         "2.10", "3.1", "3.2", "4.1", "4.2", "5.1", "5.2", "6.1", "6.2"]}

tdir = sys.argv[1]
h = open(os.path.join(tdir, "print.html"), encoding="utf-8").read()
segs = re.split(r'<section class="sheet', h)[1:]
kinds = [re.match(r'([^"]*)"', s).group(1).strip() for s in segs]
c = Counter(kinds)
per_table = Counter()
for s, k in zip(segs, kinds):
    if k == "tp":
        m = re.search(r'Table (\d+\.\d+(?:\.[a-z])?)', s[:4000])
        if m:
            per_table[m.group(1)] += 1
two = sorted([t for t, n in per_table.items() if n > 1], key=lambda x: [int(p) if p.isdigit() else p for p in x.split(".")])
p26 = {"total": len(segs), "tables": c["tp"], "n_tables": len(per_table), "profiles": c["prof"], "maps": c[""] - 1, "annexes": c["annex"],
       "front": c["cover"] + c["inside"] + c["intro"] + 1, "back": c["back"], "two_page_tables": two}
p26["merged_away"] = [t for t in ("1.4.b", "2.4") if t in P2025["tables_list"] and t not in per_table]
p26["new_tables"] = sorted([t for t in per_table if t not in P2025["tables_list"] and not (t == "1.4" and "1.4.a" in P2025["tables_list"])],
                           key=lambda x: [int(p) if p.isdigit() else p for p in x.split(".")])
out = {"y2026": p26, "y2025": P2025, "diff": {k: p26[k] - P2025[k] for k in ("total", "tables", "n_tables", "profiles", "maps", "annexes")}}
json.dump(out, open(os.path.join(tdir, "pages.json"), "w"), indent=1)
d = out["diff"]
print(f"print {p26['total']} pages vs 2025 {P2025['total']} ({d['total']:+d}): tables {p26['tables']} ({d['tables']:+d}), profiles {p26['profiles']} ({d['profiles']:+d}), annexes {p26['annexes']} ({d['annexes']:+d})")
