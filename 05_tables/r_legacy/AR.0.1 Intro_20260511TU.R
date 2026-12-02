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
      base_dir, "08 Output", "11 Script", "GAIN Tables 2026 Legacy"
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

# 2 Dec 2026 (Filip): as in GAIN Tables 2021-2025, CSO-led or other examples are counted as institution-led in every
# table (lead code 3 -> 2 when a table script reads the analysis-ready files; the cleaned files keep code 3).
# Future examples (group_roster2) use the respondent's organization type LOC01, recoded the same way. Set merge_cso <- FALSE to show CSO-led separately again.
merge_cso <- TRUE
cso_to_inst <- function(d, file = "") {
  if (!merge_cso || !is.data.frame(d)) return(d)
  if ("g_conled" %in% names(d)) d$g_conled[d$g_conled %in% c(3, "3")] <- 2
  if (grepl("group_roster2", file) && "LOC01" %in% names(d)) d$LOC01[d$LOC01 %in% c(3, "3")] <- 2
  d
}
read.xlsx <- function(xlsxFile, ...) cso_to_inst(openxlsx::read.xlsx(xlsxFile, ...), as.character(xlsxFile))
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
note_leads <- "Country-led examples are led by a national statistical office or another part of the national statistical system; institution-led examples are led by an international organization, a civil society organization (CSO) or another entity (as in GAIN Tables 2025, CSO-led and other examples are counted as institution-led)."
note_inst_incl_cso <- "Institution-led examples include CSO-led or other examples."
note_other <- "* 'Not using the Recommendations and other' also includes examples where the respondent did not know or did not report whether the Recommendations were used."
note_tools <- "** Tools and Other: strategy, guidance/toolkit, workshop/training and other."
note_year  <- "Examples are counted in the year they were reported in GAIN."
note_multi <- "Multiple-choice question: an example can be counted in more than one row."
notes <- function(...) paste(c(...), collapse = " ")
# Alignment review (2 Dec 2026, Filip): examples counted as using the Recommendations after the respondent agreed with the
# EGRISS Secretariat's review; the answer as given is kept in PRO09_reported. Empty when no change has been applied.
note_review <- local({
  rv <- if ("review_source" %in% names(group_roster)) group_roster[group_roster$ryear == survey_year & !is.na(group_roster$review_source) & group_roster$review_source != "", ] else group_roster[0, ]
  n <- nrow(rv); nc <- sum(rv$g_conled %in% c(1, "1")); ni <- n - nc
  num_w <- function(k) if (k <= 10) c("no", "one", "two", "three", "four", "five", "six", "seven", "eight", "nine", "ten")[k + 1] else as.character(k)
  if (n == 0) character(0) else
    paste0("In ", survey_year, ", ", num_w(n), " example", if (n > 1) "s" else "", " (", num_w(nc), " country-led and ", num_w(ni), " institution-led) reported as not using the Recommendations, ",
           "or where the respondent did not know, ", if (n > 1) "are" else "is", " counted as using them: the EGRISS Secretariat found that ", if (n > 1) "they follow" else "it follows",
           " the Recommendations in practice and the respondent agreed.")
})

# Section heading row inside a table: the text fills every column so merge_h() makes one cell
heading_row <- function(df, text) {
  as_tibble(setNames(as.list(rep(text, ncol(df))), names(df)))
}

# ======================================================
# LEGACY VERSION (1 Dec 2026, Filip): the GAIN 2026 tables as before the table merges of 1 Dec 2026,
# one table per script as in GAIN Tables 2025. Kept from later work: the data fixes (2026 GRF pledge file
# built in the cleaning, newest Kobo export in 5.2), Table 1.7.b cut, Table 1.7.c replaced by the regional
# profiles of the print layout. Each table keeps its own colours (e.g. the coloured rows of 1.1 and 1.2)
# and no Total rows or columns are added; only the borders are made the same for every table:
# black outer frame, black rule under the header, thin grey lines between rows, no vertical lines.
# The merged version is kept in "GAIN Tables 2026 Alternative A (merged)".
# ======================================================
# House style (2 Dec 2026, Filip: polish S1): the print look in the Word file and the portal too, as in GAIN Tables 2025.
# Avenir Next, teal #62c9cf header with navy text, no frame, thin grey rules, a navy rule under the header and at the
# end of the table; one pink, one blue, one grey and one dark blue everywhere. The row colours kept in 1.1 and 1.2 stay.
s1_navy <- "#1D2C5B"
s1_map <- c("#4CC3C9" = "#62C9CF", "#F4CCCC" = "#F3CCCC", "#C9DAF8" = "#DDE8F8", "#D9D9D9" = "#E4E6EA", "#BEBEBE" = "#E4E6EA",
            "GRAY" = "#E4E6EA", "GREY" = "#E4E6EA", "#3B71B3" = "#3B6FC0", "#3B71B9" = "#3B6FC0")
s1_recolour <- function(ft, part) {
  m <- tryCatch(ft[[part]]$styles$cells$background.color$data, error = function(e) NULL)
  if (is.null(m) || !length(m)) return(ft)
  u <- toupper(m); hit <- !is.na(u) & u %in% names(s1_map)
  m[hit] <- unname(s1_map[u[hit]])
  ft[[part]]$styles$cells$background.color$data <- m
  ft
}
legacy_borders <- function(ft) {
  if (!inherits(ft, "flextable")) return(ft)
  ft <- s1_recolour(ft, "header"); ft <- s1_recolour(ft, "body")
  ft <- ft %>%
    font(fontname = "Avenir Next", part = "all") %>%
    color(part = "header", color = s1_navy) %>%
    border_remove() %>%
    border_inner_h(part = "body", border = fp_border(color = "#D9DEE7", width = 0.5)) %>%
    hline_bottom(part = "header", border = fp_border(color = s1_navy, width = 1.5)) %>%
    hline_bottom(part = "body", border = fp_border(color = s1_navy, width = 1.5)) %>%
    fix_border_issues()
  if (nrow_part(ft, "header") > 1) ft <- hline(ft, i = seq_len(nrow_part(ft, "header") - 1), part = "header", border = fp_border(color = "#FFFFFF", width = 1))
  ft <- tryCatch({ if (!is.null(ft$caption$value) && "font.family" %in% names(ft$caption$value)) ft$caption$value$font.family <- "Avenir Next"; ft }, error = function(e) ft)
  ft
}
# Leads as columns (version 2 review, 1 Dec 2026: V3, V5, V10). long: one row per lead x label (x block), columns
# `Example lead`, the label column `lab`, optional `block` (sub-heading rows), and the value columns `vals`.
# Result: one row per label, a column group per lead (Country-led, Institution-led, CSO-led or other, All examples);
# `tot_vals` are shown only under All examples (e.g. Total). Missing lead x label cells count 0.
lead_short <- c("Country-led examples" = "Country-led", "Institution-led examples" = "Institution-led",
                "CSO-led or other examples" = "CSO-led or other", "Overall" = "All examples", "Overall examples" = "All examples")
lead_wide_ft <- function(long, lab, vals, caption, footer, tot_vals = character(0), fill = 0) {
  long <- as.data.frame(long, check.names = FALSE)
  if (!"block" %in% names(long)) long$block <- NA_character_
  long$lead_s <- unname(lead_short[long$`Example lead`])
  leads <- intersect(c("Country-led", "Institution-led", "CSO-led or other", "All examples"), unique(long$lead_s))
  keys <- unique(long[, c("block", lab)])
  cols <- unlist(lapply(leads, function(l) paste(l, if (l == "All examples") c(vals, tot_vals) else vals, sep = "_")))
  rows <- list(); blk <- NULL
  for (k in seq_len(nrow(keys))) {
    b <- keys$block[k]
    if (!is.na(b) && !identical(b, blk)) { rows[[length(rows) + 1]] <- c(setNames(b, "Label"), setNames(rep(NA, length(cols)), cols)); blk <- b }
    r <- c(Label = keys[[lab]][k])
    for (l in leads) for (v in if (l == "All examples") c(vals, tot_vals) else vals) {
      x <- long[long$lead_s == l & long[[lab]] == keys[[lab]][k] & (is.na(long$block) & is.na(b) | long$block %in% b), v]
      r[paste(l, v, sep = "_")] <- if (length(x)) as.character(x[1]) else as.character(fill)
    }
    rows[[length(rows) + 1]] <- r
  }
  w <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE, check.names = FALSE)
  for (cc in cols) w[[cc]] <- suppressWarnings(as.numeric(w[[cc]]))
  sub_rows <- which(rowSums(!is.na(w[, cols, drop = FALSE])) == 0)
  hdr <- data.frame(col_keys = c("Label", cols), top = c(lab, sub("_.*$", "", cols)), bottom = c(lab, sub("^[^_]*_", "", cols)), stringsAsFactors = FALSE)
  ft <- flextable(w, col_keys = c("Label", cols)) %>%
    set_header_df(mapping = hdr, key = "col_keys") %>%
    merge_h(part = "header") %>% merge_v(part = "header") %>%
    theme_vanilla() %>% fontsize(size = 9, part = "all") %>% bold(part = "header") %>%
    bg(part = "header", bg = "#4cc3c9") %>% align(j = cols, align = "center", part = "all") %>%
    colformat_double(j = cols, digits = 0, na_str = "")
  tc <- cols[sub("^[^_]*_", "", cols) %in% c(tot_vals, "Total")]
  if (length(tc)) ft <- bg(ft, j = tc, bg = "#c9daf8", part = "body")
  y26 <- cols[sub("^[^_]*_", "", cols) == as.character(survey_year)]
  if (length(y26)) ft <- bg(ft, j = y26, bg = "#f4cccc", part = "body")
  if (length(sub_rows)) ft <- ft %>% merge_h(i = sub_rows, part = "body") %>% bg(i = sub_rows, bg = "#d9d9d9", part = "body") %>% bold(i = sub_rows, part = "body")
  ft %>% add_footer_row(values = footer, colwidths = length(cols) + 1) %>% fontsize(size = 7, part = "footer") %>%
    set_caption(caption = as_paragraph(as_chunk(caption, props = fp_text(font.family = "Helvetica", font.size = 10)))) %>%
    autofit() %>% fix_border_issues()
}

# every save_as_html() in the table scripts goes through the border rule
save_as_html <- function(..., path) {
  args <- lapply(list(...), legacy_borders)
  do.call(flextable::save_as_html, c(args, list(path = path)))
}

# ======================================================
# Sequentially Source Additional Scripts
# ======================================================

# Overall files
source(file.path(scripts_dir, "AR.1.1 Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.1.2 Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.1.3 Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.1.4.a Overall_20260511TU.R"))
# Legacy, 1 Dec 2026 (proposal 1): AR.1.4.b merged into AR.1.4.a (column "Main source, 2026"); not run
# source(file.path(scripts_dir, "AR.1.4.b Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.2 Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.3 Overall_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.4 Overall_20260511TU.R"))

# Analysis files
source(file.path(scripts_dir, "AR.1.5 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.1.6 Analysis_20260511TU.R"))
# Legacy, 1 Dec 2026 (version 2 review V2): Table 1.7.a merged into Table 1.5; 1.7.b cut; 1.7.c replaced by the regional profiles. AR.1.7 not run.
# source(file.path(scripts_dir, "AR.1.7 Countries_20261129.R"))   # new in 2026
source(file.path(scripts_dir, "AR.2.1 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.5 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.6 Analysis_NewVersion_long_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.7 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.8 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.9 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.10 Analysis_20260511TU.R"))
source(file.path(scripts_dir, "AR.2.11 Uses_2026_20261130.R"))   # new in 2026
source(file.path(scripts_dir, "AR.2.12.a Uses_Updates_2026_20261130.R"))      # new in 2026
source(file.path(scripts_dir, "AR.2.12.b Uses_All_2026_20261130.R"))          # new in 2026 (replaces the draft 2.12)
source(file.path(scripts_dir, "AR.2.12.c Uses_Other_Themes_2026_20261130.R"))  # new in 2026: other official purposes, by theme
source(file.path(scripts_dir, "AR.2.12.d Uses_Other_Answers_2026_20261130.R")) # new in 2026: listing of the answers (needs 2.12.c)
source(file.path(scripts_dir, "AR.2.13 Updates_Status_2026_20261130.R"))       # new in 2026
source(file.path(scripts_dir, "AR.2.14.a Partnerships_2026_20261130.R"))       # new in 2026
source(file.path(scripts_dir, "AR.2.14.0 Partner_Map_2026_20261130.R"))       # new in 2026: shared partner names for 2.14.b and 2.14.c (no table)
source(file.path(scripts_dir, "AR.2.14.b Financial_Partners_2026_20261130.R")) # new in 2026
source(file.path(scripts_dir, "AR.2.14.c Technical_Partners_2026_20261130.R")) # new in 2026
source(file.path(scripts_dir, "AR.2.15 Financing_2026_20261130.R"))            # new in 2026

# Methodological files
# REMOVED: AR.3.1 Methodological_20251219huae.R never existed in this folder and would cause a runtime error
source(file.path(scripts_dir, "AR.3.1 Methodological_20260511TU_rev_cat.R"))
# REMOVED: AR.3.2 Methodological_20251219huae.R superseded by AR.3.2.b (now AR.3.2 [was AR.3.2.b]); moved to _OBSOLETE
source(file.path(scripts_dir, "AR.3.2 Surveys_AllSources_Methodological_20260511TU.R"))

# Publication files
source(file.path(scripts_dir, "AR.4.1 Publications_20260511TU.R"))
source(file.path(scripts_dir, "AR.4.2 Publications_20260511TU.R"))


source(file.path(scripts_dir, "AR.5.1 GRF_20260511TU.R"))
source(file.path(scripts_dir, "AR.5.2 GRF_20260511TU.R"))

source(file.path(scripts_dir, "AR.6.1 LOC01_Future_20260511TU.R"))
source(file.path(scripts_dir, "AR.6.2 Future_20260511TU.R"))

# Final Output Script
source(file.path(scripts_dir, "AR.0.2 Output_20260511TU.R"))

message("All scripts executed successfully!")

