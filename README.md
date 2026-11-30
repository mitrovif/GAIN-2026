# GAIN 2026: from the tracker to the GAIN Tables

The code for the **Global Annual Inclusion (GAIN) Survey 2026** of the Expert Group on Refugee, IDP and Statelessness Statistics (EGRISS). It covers the full path: from outreach and the submissions tracker, through data review and cleaning, to the GAIN Tables 2026 and their print layout.

**This repository holds code and documentation only.** No survey data, tracker or review data, or contact details are stored here. The Kobo export, the cleaned files and all outputs stay on the EGRISS Secretariat's OneDrive (`EGRISS GAIN Survey 2026/`). The scripts read from there and write back there.

## The pipeline, in the order the work happens

| Step | Folder | What it does | OneDrive home of the script |
|---|---|---|---|
| 1. Tracker | `01_tracker/` | Builds the Tracker view. `build_tracker.py` merges the pre-identified examples, the alignment review and the outreach threads. `build_kobo.py` cross-references Kobo submissions (the public GAIN 2026 dashboard feed) with the outreach threads. | `09 Dissemination/GAIN 2026 Outreach Desk/` |
| 2. Data review | `02_data_review/` | Flags duplicate questionnaires, duplicate and repeated examples (2026 against 2021–2025) and examples below the GAIN threshold. It drafts a verdict and English translation for each (`dup_check_2026.py`, `dup_all_years.py`, `build_review_items.py`, `enrich_items.py`). `export_decisions.py` turns the review board into the decisions file. **Rule:** an example leaves GAIN only when the Secretariat moves it to *Exclude*; Claude's verdicts never exclude anything. | `06 Data Cleaning/03 Duplicate Check/`, `06 Data Cleaning/11 Script/` |
| 3. Cleaning | `03_cleaning/` | `GAIN_2026_Clean.R` reads the Kobo export by question label, codes 2026 the way 2021–2025 were coded, and appends it to the 2021–2025 history. It writes the analysis-ready files (main roster, group roster, components, future examples) and an audit file. `recompute_tables.sh` runs steps 2–6 in one go. | `06 Data Cleaning/11 Script/` |
| 4. Frequencies | `04_frequencies/` | `build_freq.py` counts every variable by year from 2021 to 2026 and flags what to fix or check. Its main question: is 2026 presented the same way as earlier years? Personal fields are withheld. | `06 Data Cleaning/11 Script/` |
| 5. Tables | `05_tables/` | `r/AR.*.R` are the GAIN Tables scripts, Tim's 2025 set patched for 2021–2026, plus the new AR.1.7 country tables. `AR.0.1` runs them all and `AR.0.2` writes the Word file. The Python helpers index the HTML tables for the portal and add a Close bar to each page. | `08 Output/11 Script/GAIN Tables 2026/`, `09 Dissemination/GAIN 2026 Outreach Desk/` |
| 6. Print layout | `06_print/` | Builds the page-by-page print version of GAIN Tables 2026, with charts, in the layout of GAIN Tables 2025. | `09 Dissemination/GAIN 2026 Outreach Desk/` |
| Portal | `portal/` | The GAIN Survey Portal page: Home, Outreach, Tracker, Data review, GAIN tables and Frequencies. Its data lives in the portal's own private database, not in this repository. | `09 Dissemination/GAIN 2026 Outreach Desk/outreach-desk.html` |
| Docs | `docs/` | The cleaning plan, the GAIN Tables 2026 layout and language spec (taken from GAIN Tables 2025), and the writing rules for numbers and terms (UN Editorial Manual). | `06 Data Cleaning/`, `08 Output/` |

## Running it

**Requirements:**
- R with readxl, dplyr, stringr, openxlsx, readr, flextable and officer;
- Python 3 (standard library);
- pandoc (RStudio's bundled copy works);
- a UTF-8 locale.

From a local working copy (OneDrive is slow to accept writes, so work locally and copy the results back):

```bash
export LANG=en_US.UTF-8 LC_ALL=en_US.UTF-8
bash 03_cleaning/recompute_tables.sh <review-board dump dir> <local work dir> <portal staging dir>
```

**Environment variables used by the R scripts:**
- `GAIN_OUT`: where cleaning writes the analysis-ready files.
- `GAIN_BASE_DIR`: the `EGRISS GAIN Survey 2026` folder the tables read from.
- `GAIN_SCRIPTS_DIR`: the folder holding `AR.*.R`.
- `RSTUDIO_PANDOC`: pandoc.

## Conventions
- **Codes:** 1 yes, 2 no, 8 don't know, 9 no response.
- **Labels:** upper-case English labels for lists, as in 2021–2025.
- **Orders:**
  - recommendations: IRRS, IRIS, IROSS;
  - leads: country-led, institution-led, CSO-led or other.
- **Changes:** every 2026 change in a script carries a comment: `# 2026 fix:`, `# 2026 align:` or `# 2026 recode:`.
- **Past rounds:** published 2021–2025 figures change only on a Secretariat decision.
