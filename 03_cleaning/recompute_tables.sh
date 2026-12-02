#!/bin/bash
# Recompute the GAIN 2026 cleaning and tables from the Outreach Desk's Data review board.
# usage: recompute_tables.sh <dump dir> <work dir> <desk staging dir>
#   <dump dir>     ArtifactData dumps of the desk collections "cleaning" and "cleaning_dec" (<dump>/cleaning/*.json, <dump>/cleaning_dec/*.json)
#   <work dir>     a local folder (OneDrive is slow to accept writes, so everything runs locally first)
#   <desk staging> the folder whose tables/ subfolder is published with the desk (gets ar.*.html, all.html, index.json, print.html) and freq/ subfolder (freq.json)
# Afterwards publish the desk with the files in <desk staging>/tables, and the outputs are copied to OneDrive here.
set -e
export LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8   # R must read UTF-8 labels (rec_map translations)
DUMP="$1"; WORK="$2"; DESK="$3"
B="$HOME/Library/CloudStorage/OneDrive-SharedLibraries-UNHCR 2/EGRISS Secretariat - Documents/905 - Implementation of Recommendations/01_GAIN Survey/Integration & GAIN Survey/EGRISS GAIN Survey 2026"
Y="$WORK/EGRISS GAIN Survey 2026"
mkdir -p "$Y/10 Data/01 Analysis Ready Files" "$Y/08 Output/13 Export Tables" "$Y/05 Data Collection/Data Archive" "$DESK/tables"
cp "$B/05 Data Collection/Data Archive/"Global_Annual_Inclusion_Survey_2026*.xlsx "$Y/05 Data Collection/Data Archive/"
cp "$B/05 Data Collection/Data Archive/"GAIN_2026__ESCWA*.xlsx "$Y/05 Data Collection/Data Archive/" 2>/dev/null || true   # 1 Dec 2026: the ESCWA form (Table 5.2 reads its pledge links)
python3 -I "$B/06 Data Cleaning/11 Script/export_decisions.py" "$DUMP" "$B/06 Data Cleaning/01 Input/GAIN_2026_review_decisions.csv"
cd /tmp && GAIN_OUT="$Y/10 Data/01 Analysis Ready Files" Rscript "$B/06 Data Cleaning/11 Script/GAIN_2026_Clean.R" > "$WORK/clean.log" 2>&1
# 1 Dec 2026: two versions of the tables. TABLES=legacy (default): "GAIN Tables 2026 Legacy", one table per script as before
# the merges; TABLES=altA: "GAIN Tables 2026 Alternative A (merged)". The print layout follows the same choice.
TABLES="${TABLES:-legacy}"
if [ "$TABLES" = "altA" ]; then TDIR="GAIN Tables 2026 Alternative A (merged)"; PRINTV=""; else TDIR="GAIN Tables 2026 Legacy"; PRINTV="legacy"; fi
rm -rf "$WORK/scripts"; cp -R "$B/08 Output/11 Script/$TDIR" "$WORK/scripts"
cd "$WORK/scripts" && RSTUDIO_PANDOC=/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools/aarch64 GAIN_SCRIPTS_DIR="$WORK/scripts" GAIN_BASE_DIR="$Y" \
  Rscript -e 'source("AR.0.1 Intro_20260511TU.R")' > "$WORK/tables.log" 2>&1
rm -f "$DESK/tables/"ar.*.html; cp "$Y/08 Output/13 Export Tables/"ar.*.html "$DESK/tables/"
cp "$Y/08 Output/13 Export Tables/"aux_*.csv "$DESK/tables/" 2>/dev/null || true   # 1 Dec 2026: data for the print visuals (2.12.d text, 2.13 timeline, 6.1/6.2 charts)
N=$(python3 -c "import csv;print(sum(1 for r in csv.DictReader(open('$B/06 Data Cleaning/01 Input/GAIN_2026_review_decisions.csv')) if r['source']=='Filip'))")
python3 "$B/09 Dissemination/GAIN 2026 Outreach Desk/build_tables_index.py" "$DESK/tables" "$WORK/clean.log" "your Data review decisions ($N decided by you; every example you have not moved to Exclude stays in)"
python3 "$B/09 Dissemination/GAIN 2026 Outreach Desk/build_all_tables.py" "$DESK/tables"
# variable frequencies for the desk's Frequencies tab (counts only; personal fields withheld)
mkdir -p "$DESK/freq" && python3 -I "$B/06 Data Cleaning/11 Script/build_freq.py" "$Y/10 Data/01 Analysis Ready Files" "$DESK/freq" > "$WORK/freq.log" 2>&1 || echo "frequencies failed (see $WORK/freq.log)"
# question number + readable question text for every variable (2026 Kobo form; 2025 paper questionnaire for dropped questions)
python3 -I "$B/06 Data Cleaning/11 Script/add_questions.py" "$DESK/freq/freq.json" "$B/01 Annexes/03A Online Survey/2026 GAIN KoBo QRE/v26/GAIN 2026 - v43 arm 2.xlsx" "$B/06 Data Cleaning/11 Script/questionnaire_2025_plain.txt" > "$WORK/questions.log" 2>&1 || echo "question texts failed (see $WORK/questions.log)"
# a short data snippet per variable (first rows with an answer; never personal fields)
python3 -I "$B/06 Data Cleaning/11 Script/add_samples.py" "$DESK/freq/freq.json" "$Y/10 Data/01 Analysis Ready Files" > "$WORK/samples.log" 2>&1 || echo "data snippets failed (see $WORK/samples.log)"
# check each 2026 difference against the 2025 and 2026 Kobo forms, and value types
python3 -I "$B/06 Data Cleaning/11 Script/add_qc.py" "$DESK/freq/freq.json" "$Y/10 Data/01 Analysis Ready Files" "$B/../EGRISS GAIN Survey 2025/14 Evaluation/03 Evaluation Implementation/Kobo Survey/GAIN_2026_Kobo_File.xlsx" "$B/01 Annexes/03A Online Survey/2026 GAIN KoBo QRE/v26/GAIN 2026 - v43 arm 2.xlsx" > "$WORK/qc.log" 2>&1 || echo "form check failed (see $WORK/qc.log)"
[ -f "$B/09 Dissemination/GAIN 2026 Outreach Desk/build_print2026.py" ] && GAIN_PRINT_VERSION="$PRINTV" python3 "$B/09 Dissemination/GAIN 2026 Outreach Desk/build_print2026.py" "$DESK/tables" "$Y/10 Data/01 Analysis Ready Files/analysis_ready_group_roster.csv" > "$WORK/print.log" 2>&1 || true
# copy to OneDrive, retrying (OneDrive times out on files it is still syncing)
[ "$TABLES" = "altA" ] && echo "note: Alternative A outputs are copied to the top level of 13 Export Tables; move them to its subfolder if Legacy stays the main set"
for sub in "10 Data/01 Analysis Ready Files" "08 Output/13 Export Tables"; do
  for f in "$Y/$sub"/*; do for t in 1 2 3 4; do cp "$f" "$B/$sub/" 2>/dev/null && break; sleep 3; done; done
done
grep -E "2026 examples|Dropped|Examples by year" "$WORK/clean.log"
python3 "$B/09 Dissemination/GAIN 2026 Outreach Desk/add_back.py" "$DESK/tables"
python3 "$B/09 Dissemination/GAIN 2026 Outreach Desk/pages_vs_2025.py" "$DESK/tables" || true   # 2 Dec 2026: print pages against GAIN Tables 2025 (portal)   # Close bar on every sub-page
