# ======================================================
# R Script for the GAIN 2026 Tables (Word) — adapted 29 Nov 2026 from the 2025 set (TU, 20260511)
# ======================================================

# Load required libraries
library(dplyr)
library(flextable)
library(readr)
library(readxl)
library(writexl)
library(officer)
library(tidyr)
library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(patchwork)
library(magick)
library(grid)
library(zoo)
library(openxlsx)

# TO EXPORT TABLES
# = 1 export tables
# = 2 export word doc
# = 0 don't export
bExport = 1

# ======================================================
# Survey Configuration — update these each cycle
# ======================================================

survey_year <- 2026   # Year of the GAIN survey round

# Annual Report figure / page references, keyed by table number.
# Tables not in the AR are handled directly in AR.0.2 as "(Not in AR)".
# 2026 fix: these are the 2025 Annual Report figures/pages (kept here for reference only). The 2026 Annual
# Report is not laid out yet, so AR.0.2 no longer prints them; fill in ar_refs_2026 once it is.
ar_refs <- c(
  "1.1"   = "Figure 2, pg. 25",
  "1.2"   = "Figure 3, pg. 26",
  "1.3"   = "pg. 25",
  "1.4.a" = "Figure 5, pg. 28",
  "1.6"   = "Figure 4, pg. 26",
  "2.1"   = "pg. 30",
  "2.3"   = "pg. 30",
  "2.5"   = "pg. 28",
  "2.6"   = "Figure 6, pg. 29",
  "2.8"   = "pg. 29",
  "2.9"   = "pg. 29",
  "6.1"   = "Figure 7, pg. 31"
)
ar_refs_2026 <- c()   # e.g. "1.1" = "Figure 2"

# EGRISS Color Scheme
primary_color    <- "#4cc3c9"
secondary_color  <- "#3b71b3"
accent_color     <- "#072d62"
background_color <- "#f0f8ff"

# ======================================================
# Define all paths from a single base
# ======================================================

base_dir <- Sys.getenv("GAIN_BASE_DIR", unset = file.path(
  path.expand("~"), "Library", "CloudStorage", "OneDrive-SharedLibraries-UNHCR 2",
  "EGRISS Secretariat - Documents", "905 - Implementation of Recommendations",
  "01_GAIN Survey", "Integration & GAIN Survey", "EGRISS GAIN Survey 2026"
))

# Set working directory one level above base_dir
# so that "EGRISS GAIN Survey 2026/..." paths in all scripts resolve correctly
setwd(dirname(base_dir))

# Verify
message("Working directory set to: ", getwd())
message("Test path resolves: ", file.exists(
  file.path(getwd(), "EGRISS GAIN Survey 2026", "08 Output", "13 Export Tables")
))

working_dir <- file.path(base_dir, "10 Data", "01 Analysis Ready Files")
output_dir  <- file.path(base_dir, "08 Output", "13 Export Tables")

# scripts_dir resolves to the folder containing this script, so it works
# regardless of which version/copy folder you run from.
scripts_dir <- if (nzchar(Sys.getenv("GAIN_SCRIPTS_DIR"))) Sys.getenv("GAIN_SCRIPTS_DIR") else tryCatch(
  dirname(normalizePath(sys.frame(1)$ofile)),          # works when source()'d
  error = function(e) tryCatch(
    dirname(rstudioapi::getSourceEditorContext()$path), # works in RStudio interactive
    error = function(e2) file.path(                    # hard-coded fallback
      base_dir, "08 Output", "11 Script", "GAIN Tables 2026"
    )
  )
)

# Verify paths exist
message("Base directory exists: ",    dir.exists(base_dir))
message("Working directory exists: ", dir.exists(working_dir))
message("Scripts directory exists: ", dir.exists(scripts_dir))
message("Output directory exists: ",  dir.exists(output_dir))

# ======================================================
# Load datasets
# ======================================================

group_roster_file  <- file.path(working_dir, "analysis_ready_group_roster.xlsx")
group_roster_file2 <- file.path(working_dir, "analysis_ready_group_roster2.xlsx")

message("group_roster exists: ",  file.exists(group_roster_file))
message("group_roster2 exists: ", file.exists(group_roster_file2))

group_roster  <- read.xlsx(group_roster_file)
group_roster2 <- read.xlsx(group_roster_file2)

# ======================================================
# Helper function to create styled flextables
# ======================================================

create_flextable <- function(data, title) {
  flextable(data) %>%
    theme_booktabs() %>%
    fontsize(size = 10) %>%
    bold(part = "header") %>%
    color(color = primary_color, part = "header") %>%
    bg(bg = background_color, part = "body") %>%
    border_outer(border = fp_border(color = accent_color, width = 2)) %>%
    border_inner_h(border = fp_border(color = secondary_color, width = 1)) %>%
    autofit() %>%
    add_footer_lines(values = paste0("Source: GAIN ", survey_year, " Data")) %>%
    set_caption(caption = title)
}

# ======================================================
# 2026 fix: shared house conventions for all tables (Nov 2026)
#   Terms follow the published GAIN Tables 2025 and the GAIN 2026 writing rules
#   ("08 Output/GAIN 2026 writing rules - numbers and terms.md"): sentence case,
#   "the Recommendations", leads in the order country-led, institution-led, CSO-led or other,
#   Recommendations in the order IRRS, IRIS, IROSS, combinations, then none / don't know.
# ======================================================

lab_country <- "Country-led examples"
lab_inst    <- "Institution-led examples"
lab_cso     <- "CSO-led or other examples"
house_lead_levels <- c("Overall examples", "Overall", lab_country, lab_inst, lab_cso)   # use with factor() to sort rows
rec_levels  <- c("IRRS", "IRIS", "IROSS", "Mixed", "Undetermined")
mix_levels  <- c("IRRS + IRIS", "IRRS + IROSS", "IRIS + IROSS", "IRRS + IRIS + IROSS", "Total")
src_levels  <- c("Survey", "Census", "Administrative data", "Data integration", "Non-traditional", "Tools and Other**", "Unknown")

# Year spans in titles use an en dash ("2021–2026"); prose uses "from 2021 to 2026"
span <- function(from, to = survey_year) paste0(from, "\u2013", to)   # 2026 fix: escaped en dash, so captions do not depend on the R locale

# Regions: one rule for all tables (1.5, 1.6, 2.8, 6.2).
# Asia and Oceania are shown together. The 2025 tables showed North and South America together as
# "Americas"; in 2026 tables 1.5/1.6 split them only because their recode used non-breaking spaces
# that the cleaned data no longer has. Set split_americas <- TRUE to show North America / South America.
split_americas <- FALSE
gain_region <- function(x) {
  x <- gsub(" ", " ", x)
  x <- ifelse(x %in% c("Asia", "Oceania"), "Asia and Oceania", x)
  if (!split_americas) x <- ifelse(x %in% c("North America", "South America"), "Americas", x)
  x
}

# Shared footnote sentences
note_recs  <- "IRRS: International Recommendations on Refugee Statistics; IRIS: International Recommendations on Internally Displaced Persons Statistics; IROSS: International Recommendations on Statelessness Statistics (together, the Recommendations)."
note_leads <- "Country-led examples are led by a national statistical office or another part of the national statistical system; institution-led examples are led by an international organization; CSO-led or other examples are led by a civil society organization (CSO) or another entity."
note_inst_incl_cso <- "Institution-led examples include CSO-led or other examples."
note_other <- "* 'Not using the Recommendations and other' also includes examples where the respondent did not know or did not report whether the Recommendations were used."
note_tools <- "** Tools and Other: strategy, guidance/toolkit, workshop/training and other."
note_year  <- "Examples are counted in the year they were reported in GAIN."
note_multi <- "Multiple-choice question: an example can be counted in more than one row."
notes <- function(...) paste(c(...), collapse = " ")

# 1 Dec 2026: files of earlier GAIN rounds (5.1, 6.1, 6.2 compare years). Looked up next to this round's folder
# (EGRISS GAIN Survey <year>, a sibling of base_dir), then in the shared OneDrive folder.
gain_hist_file <- function(yr, ...) {
  rel <- file.path(paste("EGRISS GAIN Survey", yr), ...)
  cands <- c(file.path(dirname(base_dir), rel),
             file.path(path.expand("~"), "Library", "CloudStorage", "OneDrive-SharedLibraries-UNHCR 2",
                       "EGRISS Secretariat - Documents", "905 - Implementation of Recommendations",
                       "01_GAIN Survey", "Integration & GAIN Survey", rel))
  hit <- cands[file.exists(cands)][1]
  if (is.na(hit)) stop("GAIN ", yr, " file not found: ", rel)
  hit
}

# Section heading row inside a table: the text fills every column so merge_h() makes one cell
heading_row <- function(df, text) {
  as_tibble(setNames(as.list(rep(text, ncol(df))), names(df)))
}

# ======================================================
# Sequentially Source Additional Scripts
# ======================================================

# Overall files
source(file.path(scripts_dir, "AR.1.1 Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.1.2 Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.1.3 Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.1.4.a Overall_20260511TU.R"))
# 1 Dec 2026: AR.1.4.b removed, merged into AR.1.4.a (column "Main source, 2026")
source(file.path(scripts_dir, "AR.2.2 Overall_20260511TU.R"))   # 1 Dec 2026: 2025 column added
source(file.path(scripts_dir, "AR.2.3 Overall_20260511TU.R"))   # 1 Dec 2026: includes the former Table 2.4 (second block)
# 1 Dec 2026: AR.2.4 removed, merged into AR.2.3 (block "By main data source or tool")
# source(file.path(scripts_dir, "AR.2.4 Overall_20260511TU.R"))

# Analysis files
source(file.path(scripts_dir, "AR.1.5 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.1.6 Analysis_20260511TU.R"))
# 1 Dec 2026 (review note): Table 1.7.b cut; AR.1.7 is no longer run (1.7.a is in Table 1.5, 1.7.c replaced by the regional profiles; no other script uses it)
# source(file.path(scripts_dir, "AR.1.7 Countries_20261129.R"))
source(file.path(scripts_dir, "AR.2.1 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.5 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.6 Analysis_NewVersion_long_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.7 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.14.0 Partner_Map_2026_20261130.R"))       # new in 2026: shared partner names for Table 2.9 (no table); moved before 2.8/2.9 on 1 Dec 2026
source(file.path(scripts_dir, "AR.2.8 Analysis_20260511TU.R"))   # 1 Dec 2026: includes the former Table 2.14.a (type of support, 2026)
source(file.path(scripts_dir, "AR.2.9 Analysis_20260511TU.R"))   # 1 Dec 2026: includes the former Tables 2.14.b and 2.14.c (2026 columns)
source(file.path(scripts_dir, "AR.2.10 Analysis_20260511TU.R"))
# 1 Dec 2026: AR.2.11 removed, merged into AR.2.12.b (2026 block split by use of the Recommendations)
# 1 Dec 2026 (review note): Tables 2.12.a and 2.12.b merged into one Table 2.12 (ar.2.12.html); the two scripts are kept but not run
# source(file.path(scripts_dir, "AR.2.12.a Uses_Updates_2026_20261130.R"))
# source(file.path(scripts_dir, "AR.2.12.b Uses_All_2026_20261130.R"))
source(file.path(scripts_dir, "AR.2.12 Uses_2026_20261201.R"))                 # new on 1 Dec 2026: uses of the results (former 2.12.a and 2.12.b)
source(file.path(scripts_dir, "AR.2.12.c Uses_Other_Themes_2026_20261130.R"))  # new in 2026: other official purposes, by theme (1 Dec 2026: by use of the Recommendations and by round added)
source(file.path(scripts_dir, "AR.2.12.d Uses_Other_Answers_2026_20261130.R")) # 1 Dec 2026: no table; writes aux_2.12.d.csv (the answers, shown as text in the print) (needs 2.12.c)
source(file.path(scripts_dir, "AR.2.13 Updates_Status_2026_20261130.R"))       # 1 Dec 2026: no table; writes aux_2.13.csv (one row per update, for a timeline in the print)
# 1 Dec 2026 (review note): 2.14.a merged into Table 2.8, 2.14.b and 2.14.c into Table 2.9 (AR.2.14.0 now runs before 2.8)
# source(file.path(scripts_dir, "AR.2.14.a Partnerships_2026_20261130.R"))
# source(file.path(scripts_dir, "AR.2.14.b Financial_Partners_2026_20261130.R"))
# source(file.path(scripts_dir, "AR.2.14.c Technical_Partners_2026_20261130.R"))
source(file.path(scripts_dir, "AR.2.15 Financing_2026_20261130.R"))            # new in 2026

# Methodological files
# REMOVED: AR.3.1 Methodological_20251219huae.R never existed in this folder and would cause a runtime error
source(file.path(scripts_dir, "AR.3.1 Methodological_20260511TU_rev_cat.R"))
# REMOVED: AR.3.2 Methodological_20251219huae.R superseded by AR.3.2.b (now AR.3.2 [was AR.3.2.b]); moved to _OBSOLETE
source(file.path(scripts_dir, "AR.3.2 Surveys_AllSources_Methodological_20260511TU.R"))

# Publication files
source(file.path(scripts_dir, "AR.4.1 Publications_20260511TU.R"))
source(file.path(scripts_dir, "AR.4.2 Publications_20260511TU.R"))


source(file.path(scripts_dir, "AR.5.1 GRF_20260511TU.R"))   # 1 Dec 2026: 2024 and 2025 shown next to 2026 (reads the GAIN 2024 and 2025 pledge files)
source(file.path(scripts_dir, "AR.5.2 GRF_20260511TU.R"))   # 1 Dec 2026: 2025 column added

source(file.path(scripts_dir, "AR.6.1 LOC01_Future_20260511TU.R"))   # 1 Dec 2026: all sources column added; writes aux_6.1_planned_vs_reported.csv
source(file.path(scripts_dir, "AR.6.2 Future_20260511TU.R"))         # 1 Dec 2026: writes aux_6.2_compare.csv

# Final Output Script
source(file.path(scripts_dir, "AR.0.2 Output_20260511TU.R"))

message("All scripts executed successfully!")

