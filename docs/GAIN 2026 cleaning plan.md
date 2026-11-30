# GAIN 2026: from Kobo to clean datasets (plan, 29 Nov 2026)

Order of work: **duplicates → Data Clean workbook → adapt the R script → run → anonymise → GAIN tables.**
Base script: `EGRISS GAIN Survey 2025/06 Data Cleaning/11 Script/R Clean and Align May25_20260204huae_Tim.R` (Tim's version: it adds the organisation crosswalk).

## 1. Duplicates (done as a first pass, needs your decisions)

File: `03 Duplicate Check/GAIN_2026_Duplicate_Check_20261129.xlsx` (script `dup_check_2026.py` beside it, rerun on the final export).
Source: Kobo main sheet of 27 Nov (307 forms) + the dashboard feed (240 examples, to 27 Nov 17:14).

| Rule | What | Result | Proposal |
|---|---|---|---|
| R0 | Consent = No (INT02) | 62 forms, all empty | None: the R script already drops them |
| R1 | Same organisation (and country, or same person for agencies without a country), several forms, none with examples | Bangladesh, Myanmar, Gambia, Moscow State Univ., Armenia, Angola, Mongolia, Samoa, Uzbekistan, UNFPA (same person, 3 min apart) | Keep the latest, delete the rest |
| R2 | Same organisation: a blank form plus a form with examples | Norway, Cyprus, Serbia, Moldova, Azerbaijan, South Africa, Burkina Faso, Nigeria NBS (3 blanks), UNHCR Mauritania | Delete the blank form |
| Check | The blank or earlier form says it has **future** examples | Ecuador INEC, UNHCR India | Keep if its future-examples group has content |
| R3 | Several real forms from one organisation | UNHCR offices, IOM, Burkina Faso, Swiss FSO, COMESA, Peru, Burundi, STATAFRIC | Keep all (they count as one organisation in the tables) |
| Example | Same example twice | Burkina Faso malaria/hepatitis survey (forms of 19 and 20 Nov) | Delete the earlier group row |
| Example | One operation, two organisations | Nigeria Forced Displacement Survey (NBS "planned" + UNHCR "2027 FDS") | Decide: keep both as joint, or count once under the producer |
| Earlier rounds | Dashboard's repeat check | 23 examples: 10 repeat, 8 update, 5 new round | Repeats go to `errata_gain` (action Delete, reason Duplicate), as in 2025 |

Confirmed submission deletions → sheet `del_main` (index = Kobo `_index`, already laid out in the workbook's `del_main (proposed)` sheet).
Example deletions → `del_group_roster` (needs the group `_index` from the full export).

## 2. What is needed before the script can run

1. **Full Kobo export** of the final data: XLS, labels, all sheets (main + example repeat group + future examples + PRO11/PRO12 repeat). Save in `05 Data Collection/Data Archive` (empty now). The 27 Nov copy in the pre-identified tracker has the main sheet only.
2. **2025 outputs as history**: copy `10 Data/01 Analysis Ready Files` from 2025 (main, group, group2, PRO11_PRO12T) into `06 Data Cleaning/01 Input/01 Historical Data/`.
3. **Data Clean workbook**: `EGRISS_GAIN_2026_-_Data Clean.xlsx` has only `How to fill`, `Data Cleaning` and `Lists`. Add the sheets R reads:
   - `var_main`, `var_group` with a `newg_2026` / `newgr_2026` column built from the **2026 form** (the script renames by position, so a changed form silently mislabels columns);
   - `del_main`, `del_group_roster` (from section 1);
   - `title_group`, `errata_gain` (empty to start);
   - `inst_code_errata`, `iso_mapping`, `country_name` (copy from 2025, then add new organisations).

## 3. Script changes (line numbers in the 2025 _Tim script)

- **Year and paths:** `year <- 2026` (L30); input files (L35–36); history files (L439–440); 2024 CSVs at L1892, L2007, L2980 become the 2025 outputs; drop the 2023 read at L3029 (the 2025 `_PRO11_PRO12T.csv` already holds the history); pledge and output paths L3192, L3208/3212, L3334, L3588. Add a `setwd()` or `here::here()` at the top.
- **Sheet and column names:** `"GAIN Survey 2025"` (L96–123, L244, L254, L275, L321, L359); `newg_2025`/`newgr_2025` (L267, L283, L340); `q2025` (L2412); Kobo label strings used as names (PRO03C at L142, FPR05 L2425, GRF04 L3111, PRO11/12 L2998–3011, `_PRO08B_*`/`_PRO07_*` helpers L394–423). Check each against the 2026 form.
- **History already clean:** the ACT04 shift (L462–473), ACT06 shift (L1313–1319) and Excel-serial date conversion (L536–545) assume raw 2024 files. On the 2025 outputs they shift twice or turn dates to NA: skip them for history.
- **Row-level 2025 fixes to remove or re-check:** pindex2 20240115/20230138 (L2502–2512), debug filter 20250055 (L2466), `SOM_DI` (L1146), Netherlands revert (L2615).
- **Duplicates:** keep the existing `del_main`/`del_group_roster`/`errata_gain` mechanism; add a step that reads the confirmed decisions from the duplicate-check workbook so they are not copied by hand.
- **Alignment review:** the 2026 `PRO09_reviewed`/`PRO10_reviewed` decisions live in the Alignment Review page and the Data Clean log, not in R. Either apply them in Kobo before the final export, or add a step that reads them and creates `PRO09_reviewed` next to `PRO09` (never overwriting PRO09).

## 4. Bugs to fix while adapting

- L830, L914, L949, L3366: `file.exists()` checks stop the script on a fresh 2026 folder when `bExport = 0`.
- L2471: inside `mutate`, `year` is the data column, so `ryear == year` is almost always TRUE and the PRO03/PRO02A swap misfires.
- L2983, L3033: `year - 1` / `year - 2` break once history files carry a `year` column (the 2025 outputs do).
- L1756: PRO14B's "don't know" branch tests PRO06.
- L2568, L2596: `merge(..., all = TRUE)` adds phantom rows when an errata key matches nothing (use a left join).
- L2826–2831: NA comparisons push cases into "Undetermined", and non-users are labelled "Undetermined" too.
- L3147–3162: previous-projects join matches only 8 of 424 rows.
- Machine translation (gtranslate) needs a network and changes between runs: cache translations to a file.
- Anonymisation script: Windows path with `$USERNAME` (fails on a Mac), "2025" hard-coded, column lists duplicated from steps 53–54, and it keeps `morganization`/`mcountry`/`pindex2` (only partly anonymised).
