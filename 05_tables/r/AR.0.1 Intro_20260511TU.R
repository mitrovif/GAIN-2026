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

# 1 Dec 2026: uses the house style (gain_style, defined below; called only after this file has been read)
create_flextable <- function(data, title) {
  gain_style(flextable(data), caption = title, note = paste0("Source: GAIN ", survey_year, " Data"))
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
# 1 Dec 2026: one house style for every exported table (html, Word and xlsx), as in the print layout
#   ("GAIN Tables 2026" A4 mock-up and the GAIN Tables 2025 publication).
#   Each table script builds its flextable with the structure only (columns, header labels, header rows,
#   footnote, caption) and ends with gain_style(); no table styles itself any more.
#   Rules (see also "Totals" below):
#   - header: teal fill, navy bold text; two-level headers get white rules between the column groups
#   - lead / group columns (the label columns before the last one) are merged cells with a rule between blocks
#   - current-year column pale pink; "Main source, <year>" lighter pink; Total and Cumulative columns light blue
#   - Total rows: blue band with white bold text
#   - sub-heading rows (a label and no values): light grey, bold, one cell across the table
#   - labels left, numbers centred, thin light grey row rules, no vertical lines; footnote small and grey
#   Totals: the Total column comes last, after the year or category columns (a column that by design follows the
#   years, such as "Main source, 2026" or "Cumulative ...", comes after it); a Total row closes each lead block
#   where the table has totals, and the overall Total comes last. The label is always "Total".
# ======================================================

gain_pal <- list(
  teal = "#62c9cf", navy = "#1d2c5b", blue = "#3b6fc0", blue_cur = "#5f86cf",
  pink = "#f3cccc", pink2 = "#fbeeee", lblue = "#dde8f8", sub = "#e4e6ea",
  text = "#1f2230", foot = "#5b6478", rule = "#d9dee7", block = "#8d96a8"
)
gain_font <- "Arial"

# TRUE where a cell holds a number (or a count shown as "-", "–", "12*", "76%")
gain_is_num <- function(x) {
  x <- trimws(as.character(x))
  !is.na(x) & grepl("^(-?[0-9]+([.,][0-9]+)?[*%]?|-|–)$", x)
}

# Caption text of a flextable (plain text)
gain_caption_text <- function(ft) {
  cap <- ft$caption$value
  if (is.null(cap)) return(NULL)
  if (is.character(cap)) return(paste(cap, collapse = ""))
  if (is.data.frame(cap)) return(paste(cap$txt, collapse = ""))
  paste(unlist(lapply(cap, function(p) p$txt)), collapse = "")
}

# Number of leading label columns (mostly non-numeric), as the print layout reads them
gain_label_cols <- function(ft) {
  d <- ft$body$dataset[, ft$col_keys, drop = FALSE]
  n <- 0
  for (k in ft$col_keys) {
    v <- as.character(d[[k]]); v <- v[!is.na(v) & nzchar(trimws(v))]
    if (is.numeric(d[[k]]) || (length(v) && mean(gain_is_num(v)) >= 0.5)) break
    n <- n + 1
  }
  max(1, min(n, length(ft$col_keys) - 1))
}

gain_style <- function(ft, caption = NULL, note = NULL,
                       current_col = as.character(survey_year),
                       total_col = NULL, total_rows = NULL, group_cols = NULL,
                       font_size = 9, width = 1) {
  keys <- ft$col_keys
  nc   <- length(keys)
  d    <- ft$body$dataset[, keys, drop = FALSE]
  nr   <- nrow(d)
  cell <- function(k) { v <- as.character(d[[k]]); v[is.na(v)] <- ""; trimws(v) }
  nlab <- gain_label_cols(ft)
  if (is.null(group_cols)) group_cols <- if (nlab > 1) seq_len(nlab - 1) else integer(0)
  hlab <- function(k) {                                   # last header row label of a column
    h <- ft$header$dataset
    trimws(as.character(h[nrow(h), k]))
  }
  heads <- vapply(keys, hlab, "")

  # rows: sub-headings (a label and no values) and Total rows
  vals  <- if (nlab < nc) as.matrix(as.data.frame(lapply(keys[(nlab + 1):nc], cell))) else matrix("", nr, 0)
  labs  <- as.matrix(as.data.frame(lapply(keys[seq_len(nlab)], cell)))
  same  <- apply(cbind(labs, vals), 1, function(r) length(unique(r)) == 1 && nzchar(r[1]))
  sub_rows <- which(same | (apply(vals, 1, function(r) all(!nzchar(r))) & apply(labs, 1, function(r) any(nzchar(r)))))
  if (is.null(total_rows)) {
    # the row label (last non-empty label cell) is "Total", as the print layout reads it
    total_rows <- which(apply(labs, 1, function(r) { r <- r[nzchar(r)]; length(r) > 0 && sub("[* ]+$", "", r[length(r)]) == "Total" }))
  } else if (is.logical(total_rows)) total_rows <- which(total_rows)
  total_rows <- setdiff(total_rows, sub_rows)

  # columns
  cur  <- which(heads %in% c(current_col, paste0(current_col, "*")) | keys %in% current_col)   # by header label or column key
  cur2 <- which(tolower(heads) %in% tolower(paste0("main source, ", current_col)))
  tot  <- if (is.null(total_col)) which(tolower(heads) %in% c("total", "all years") | grepl("^cumulative", tolower(heads)))
          else which(keys %in% total_col | heads %in% total_col)
  valj <- if (nlab < nc) (nlab + 1):nc else integer(0)

  # caption and footnote
  cap <- if (is.null(caption)) gain_caption_text(ft) else caption
  if (!is.null(note)) ft <- add_footer_lines(ft, values = note)

  # reset whatever styling the table had
  ft <- ft %>%
    border_remove() %>%
    bg(bg = "transparent", part = "all") %>%
    color(color = gain_pal$text, part = "all") %>%
    bold(bold = FALSE, part = "all") %>%
    italic(italic = FALSE, part = "all") %>%
    font(fontname = gain_font, part = "all") %>%
    fontsize(size = font_size, part = "all") %>%
    padding(padding.top = 2.5, padding.bottom = 2.5, padding.left = 4, padding.right = 4, part = "all") %>%
    line_spacing(space = 1, part = "all")

  # merged lead / group cells (each level within the one before it)
  for (g in group_cols) {
    ft <- if (g == 1) merge_v(ft, j = keys[1], part = "body")
          else merge_v(ft, j = keys[seq_len(g)], target = keys[g], combine = TRUE, part = "body")
  }

  # header
  nh <- nrow(ft$header$dataset)
  ft <- ft %>%
    bg(bg = gain_pal$teal, part = "header") %>%
    color(color = gain_pal$navy, part = "header") %>%
    bold(bold = TRUE, part = "header") %>%
    align(align = "left", part = "header") %>%
    valign(valign = "bottom", part = "header")
  if (length(valj)) ft <- align(ft, j = valj, align = "center", part = "header")
  if (nh > 1) {
    ft <- align(ft, i = seq_len(nh - 1), align = "center", part = "header")
    white <- fp_border(color = "white", width = 1)
    ft <- hline(ft, i = seq_len(nh - 1), border = white, part = "header")
    # white rule at the left of each column group of the upper header rows
    top <- as.character(unlist(ft$header$dataset[1, keys]))
    starts <- which(c(TRUE, top[-1] != top[-nc]))
    starts <- starts[starts > nlab]
    if (length(starts)) ft <- vline(ft, j = starts - 1, border = white, part = "header")
  }

  # body: alignment, rules
  ft <- ft %>%
    align(j = seq_len(nlab), align = "left", part = "body") %>%
    valign(valign = "center", part = "body")
  if (length(valj)) ft <- align(ft, j = valj, align = "center", part = "body")
  ft <- hline(ft, border = fp_border(color = gain_pal$rule, width = 0.5), part = "body")
  if (nr > 0) {
    # thicker rule where a lead block ends (next row has another lead) and at the bottom
    g1 <- labs[, 1]
    ends <- if (length(group_cols)) which(c(g1[-1] != g1[-nr], TRUE)) else nr   # one label column: no lead blocks
    ends <- union(ends, sub_rows - 1)
    ends <- ends[ends >= 1]
    ft <- hline(ft, i = ends, border = fp_border(color = gain_pal$block, width = 0.75), part = "body")
  }

  # columns: current year, main source, Total
  if (length(cur))  ft <- bg(ft, j = cur,  bg = gain_pal$pink,  part = "body")
  if (length(cur2)) ft <- bg(ft, j = cur2, bg = gain_pal$pink2, part = "body")
  if (length(tot))  ft <- bg(ft, j = tot,  bg = gain_pal$lblue, part = "body")

  # sub-heading rows: one grey cell across the table
  for (i in sub_rows) ft <- merge_at(ft, i = i, j = seq_len(nc), part = "body")
  if (length(sub_rows)) ft <- ft %>%
    bg(i = sub_rows, bg = gain_pal$sub, part = "body") %>%
    bold(i = sub_rows, bold = TRUE, part = "body") %>%
    align(i = sub_rows, align = "left", part = "body")

  # Total rows: blue band, white bold (the merged lead cell keeps its own look unless it says Total)
  if (length(total_rows)) {
    band <- setdiff(seq_len(nc), group_cols)
    ft <- ft %>%
      bg(i = total_rows, j = band, bg = gain_pal$blue, part = "body") %>%
      color(i = total_rows, j = band, color = "white", part = "body") %>%
      bold(i = total_rows, j = band, bold = TRUE, part = "body")
    if (length(cur)) ft <- bg(ft, i = total_rows, j = cur, bg = gain_pal$blue_cur, part = "body")
    if (length(group_cols)) {
      # a lead cell that says Total and is not merged with the rows above it
      tg <- total_rows[labs[total_rows, 1] == "Total" & (total_rows == 1 | c("", labs[, 1])[total_rows] != "Total")]
      if (length(tg)) ft <- ft %>%
        bg(i = tg, j = group_cols, bg = gain_pal$blue, part = "body") %>%
        color(i = tg, j = group_cols, color = "white", part = "body") %>%
        bold(i = tg, j = group_cols, bold = TRUE, part = "body")
    }
  }

  # footnote
  ft <- ft %>%
    fontsize(size = 7, part = "footer") %>%
    color(color = gain_pal$foot, part = "footer") %>%
    align(align = "left", part = "footer") %>%
    padding(padding.top = 1, padding.bottom = 0, part = "footer")

  # caption
  if (!is.null(cap)) ft <- set_caption(ft, caption = as_paragraph(as_chunk(cap,
    props = fp_text(font.family = gain_font, font.size = 10, bold = TRUE, color = gain_pal$navy))),
    align_with_table = FALSE)

  ft %>%
    autofit() %>%
    set_table_properties(width = width, layout = "autofit") %>%
    fix_border_issues()
}

# All exported tables in one workbook, one sheet per table, in the same look (used by AR.0.2)
gain_write_xlsx <- function(fts, file) {
  wb <- createWorkbook()
  st <- function(...) createStyle(fontName = gain_font, fontSize = 9, ...)
  for (nm in names(fts)) {
    ft <- fts[[nm]]
    sh <- substr(sub("^ar\\.", "", nm), 1, 31)
    addWorksheet(wb, sh, gridLines = FALSE)
    keys <- ft$col_keys; nc <- length(keys)
    cap <- gain_caption_text(ft)
    writeData(wb, sh, cap, startRow = 1, startCol = 1)
    addStyle(wb, sh, createStyle(fontName = gain_font, fontSize = 11, textDecoration = "bold", fontColour = gain_pal$navy), 1, 1)
    r0 <- 3
    hd <- ft$header$dataset[, keys, drop = FALSE]
    for (h in seq_len(nrow(hd))) {
      writeData(wb, sh, as.data.frame(t(as.character(unlist(hd[h, ])))), startRow = r0 + h - 1, colNames = FALSE)
      top <- as.character(unlist(hd[h, ]))
      if (h < nrow(hd)) {                                       # merge spanning upper header cells
        k <- 1
        while (k <= nc) { m <- k; while (m < nc && top[m + 1] == top[k]) m <- m + 1
          if (m > k) { mergeCells(wb, sh, cols = k:m, rows = r0 + h - 1)
                       writeData(wb, sh, top[k], startRow = r0 + h - 1, startCol = k) }
          k <- m + 1 }
      }
    }
    addStyle(wb, sh, st(fgFill = gain_pal$teal, fontColour = gain_pal$navy, textDecoration = "bold",
                        wrapText = TRUE, valign = "bottom", halign = "center"),
             rows = r0:(r0 + nrow(hd) - 1), cols = 1:nc, gridExpand = TRUE)
    rb <- r0 + nrow(hd)
    bd <- ft$body$dataset[, keys, drop = FALSE]
    out <- as.data.frame(lapply(bd, function(v) {
      s <- as.character(v); s[is.na(s)] <- ""
      if (length(s) && all(gain_is_num(s[nzchar(s)]) & !grepl("[*%–]|^-$", s[nzchar(s)]))) suppressWarnings(as.numeric(ifelse(nzchar(s), s, NA))) else s
    }), stringsAsFactors = FALSE, check.names = FALSE)
    writeData(wb, sh, out, startRow = rb, colNames = FALSE, keepNA = FALSE)
    # cell look taken from the flextable (fill, text colour, bold, alignment)
    sty <- ft$body$styles
    for (i in seq_len(nrow(bd))) for (j in seq_len(nc)) {
      k <- keys[j]
      fill <- sty$cells$background.color$data[i, k]; col <- sty$text$color$data[i, k]
      b <- isTRUE(sty$text$bold$data[i, k]); al <- sty$pars$text.align$data[i, k]
      addStyle(wb, sh, st(fgFill = if (is.na(fill) || fill == "transparent") NULL else fill,
                          fontColour = col, textDecoration = if (b) "bold" else NULL,
                          halign = al, valign = "center", wrapText = TRUE,
                          border = "bottom", borderColour = gain_pal$rule),
               rows = rb + i - 1, cols = j)
    }
    # merged cells (lead columns, sub-heading rows)
    rs <- ft$body$spans$rows; cs <- ft$body$spans$columns
    for (i in seq_len(nrow(bd))) for (j in seq_len(nc)) {
      if (rs[i, j] > 1) mergeCells(wb, sh, cols = j:(j + rs[i, j] - 1), rows = rb + i - 1)
      if (cs[i, j] > 1) mergeCells(wb, sh, cols = j, rows = (rb + i - 1):(rb + i + cs[i, j] - 2))
    }
    fr <- rb + nrow(bd) + 1
    ftxt <- if (!is.null(ft$footer$dataset) && nrow(ft$footer$dataset)) unique(as.character(unlist(ft$footer$dataset))) else character(0)
    ftxt <- ftxt[nzchar(ftxt)]
    for (q in seq_along(ftxt)) {
      writeData(wb, sh, ftxt[q], startRow = fr + q - 1, startCol = 1)
      mergeCells(wb, sh, cols = 1:max(nc, 8), rows = fr + q - 1)
      addStyle(wb, sh, createStyle(fontName = gain_font, fontSize = 8, fontColour = gain_pal$foot, wrapText = TRUE, valign = "top"),
               rows = fr + q - 1, cols = 1)
      setRowHeights(wb, sh, rows = fr + q - 1, heights = 12 * max(1, ceiling(nchar(ftxt[q]) / 140)))
    }
    nlab <- gain_label_cols(ft)
    setColWidths(wb, sh, cols = 1:nc, widths = c(rep(30, nlab), rep(12, nc - nlab)))
    freezePane(wb, sh, firstActiveRow = rb, firstActiveCol = nlab + 1)
  }
  saveWorkbook(wb, file, overwrite = TRUE)
  invisible(file)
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

