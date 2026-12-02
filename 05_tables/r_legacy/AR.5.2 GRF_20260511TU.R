
# =====================================================================
# GRF06_roster cleaning & enrichment (GAIN 2024) — v2
#  - Join 1 (by pindex2): analysis_ready_main_roster  -> morganization, mcountry, LOC01
#  - Join 2 (by name):    analysis_ready_group_roster -> region, g_conled, gLOC01, PRO08.*, PRO09, PRO10.*
# =====================================================================

suppressPackageStartupMessages({
  library(readr)
  library(dplyr)
  library(stringr)
})

# --------------------------- Paths -----------------------------------
# base_dir <- "C:/Users/Ladina/UNHCR/EGRISS Secretariat - Documents/905 - Implementation of Recommendations/01_GAIN Survey/Integration & GAIN Survey/EGRISS GAIN Survey 2024"

# 1 Dec 2026 (data issue): this read the 29 Nov export by name, so later exports were missed; now the newest export in the archive
kobo_export52 <- tail(sort(list.files("EGRISS GAIN Survey 2026/05 Data Collection/Data Archive", pattern = "^Global_Annual_Inclusion_Survey_2026.*\\.xlsx$", full.names = TRUE)), 1)
final_version_data  <- read_excel(kobo_export52, sheet = 'GRF06_roster')
# 1 Dec 2026 (data cleaning issue 13): add the pledge links of the ESCWA Kobo form, as the cleaning does: columns matched by
# label (formatting removed), row numbers +9000 so they point to the ESCWA forms in the analysis-ready files
escwa52 <- tail(sort(list.files("EGRISS GAIN Survey 2026/05 Data Collection/Data Archive", pattern = "^GAIN_2026__ESCWA.*\\.xlsx$", full.names = TRUE)), 1)
if (length(escwa52) && "GRF06_roster" %in% excel_sheets(escwa52)) {
  lab52 <- function(x) tolower(trimws(gsub("\\s+", " ", gsub("\\*\\*", "", gsub("<[^>]+>", "", x)))))
  e52 <- read_excel(escwa52, sheet = "GRF06_roster", col_types = "text")
  m52 <- match(lab52(names(final_version_data)), lab52(names(e52)))
  e52 <- as_tibble(setNames(lapply(seq_along(m52), function(j) if (is.na(m52[j])) rep(NA, nrow(e52)) else e52[[m52[j]]]), names(final_version_data)))
  for (v in intersect(c("_index", "_parent_index"), names(e52))) e52[[v]] <- as.character(as.numeric(e52[[v]]) + 9000)
  final_version_data <- bind_rows(mutate(final_version_data, across(everything(), as.character)), e52)
  message("AR.5.2: ", nrow(e52), " pledge links added from the ESCWA form")
}
in_main_path        <- file.path(working_dir, "analysis_ready_main_roster.xlsx")
in_group_path       <- file.path(working_dir, "analysis_ready_group_roster.xlsx")

out_dir             <- file.path(working_dir, "01 Analysis Ready Files")
out_path            <- file.path(working_dir, "GRF06_roster_clean.xlsx")

# ----------------------- Read datasets --------------------------------
grf06 <- final_version_data
main  <- openxlsx::read.xlsx(in_main_path)   # 2 Dec 2026: CSO kept apart here (not merged into institution-led), as in the published 2024 and 2025 figures
group <- openxlsx::read.xlsx(in_group_path)

# --------------------- Create pindex2 ---------------------------------
stopifnot("_parent_index" %in% names(grf06))
grf06 <- grf06 %>%
  mutate(
    .parent_num = suppressWarnings(as.integer(.data[["_parent_index"]])),
    pindex2     = paste0(survey_year, sprintf("%04d", .parent_num))
  ) %>%
  select(-.parent_num)

# --------------------- Recode GRF06 -----------------------------------
grf06_col <- names(grf06)[
  str_detect(names(grf06), regex("^GRF06\\b|Please indicate if.*GRF pledges", ignore_case = TRUE))
][1]
stopifnot(!is.na(grf06_col))

map_to_num <- function(x){
  x_trim <- str_to_lower(str_trim(as.character(x)))
  case_when(
    x_trim %in% c("1","yes","y","true")                 ~ 1L,
    x_trim %in% c("2","no","n","false")                 ~ 2L,
    x_trim %in% c("8","don’t know","don't know","dk")   ~ 8L,
    is.na(x) | x_trim %in% c("", "na", "n/a", "9")      ~ 9L,
    TRUE                                                ~ 9L
  )
}
num_to_label <- function(v){
  case_when(
    v == 1L ~ "Yes",
    v == 2L ~ "No",
    v == 8L ~ "Don't know",
    v == 9L ~ "Blank",
    TRUE    ~ NA_character_
  )
}

grf06 <- grf06 %>%
  mutate(
    GRF06_num = map_to_num(.data[[grf06_col]]),
    GRF06     = num_to_label(GRF06_num)
  )

# --------------------- Join 1: by pindex2 (from MAIN) -----------------
if (!("pindex2" %in% names(main))) {
  idx_col <- names(main)[str_detect(names(main), "^(_)?index$|^_?parent_index$", ignore_case = TRUE)][1]
  stopifnot(!is.na(idx_col))
  main <- main %>%
    mutate(
      .idx_num = suppressWarnings(as.integer(.data[[idx_col]])),
      pindex2  = paste0("2024", sprintf("%04d", .idx_num))
    ) %>% select(-.idx_num)
}
# --- Normalize pindex2 types before Join 1 ---
# If pindex2 already exists in MAIN as numeric, coerce to character and left-pad to 8
# if ("pindex2" %in% names(main)) {
#   main <- main %>%
#     mutate(
#       pindex2 = as.character(pindex2),
#       # ensure width 8 in case something lost padding (e.g., 20240003)
#       pindex2 = stringr::str_pad(pindex2, width = 8, side = "left", pad = "0")
#     )
# } else {
#   # (re)create pindex2 from index if missing
#   idx_col <- names(main)[stringr::str_detect(names(main), "^(_)?index$|^_?parent_index$", ignore_case = TRUE)][1]
#   stopifnot(!is.na(idx_col))
#   main <- main %>%
#     mutate(
#       .idx_num = suppressWarnings(as.integer(.data[[idx_col]])),
#       pindex2  = paste0("2025", sprintf("%04d", .idx_num))
#     ) %>% select(-.idx_num)
# }

# Ensure GRF06 side is character and width 8 too
grf06 <- grf06 %>%
  mutate(
    pindex2 = as.numeric(pindex2),
    # pindex2 = stringr::str_pad(pindex2, width = 8, side = "left", pad = "0")
  )

need1 <- c("morganization","mcountry","LOC01")
by_pindex_cols <- main %>%
  select(pindex2, any_of(need1)) %>%
  distinct()

grf06_enriched <- grf06 %>%
  left_join(by_pindex_cols, by = "pindex2")

# --------------------- Join 2: by name (from GROUP) -------------------
std <- function(x) str_squish(str_to_lower(str_replace_all(as.character(x), "\\s+", " ")))

# Identify name columns
pro_name_col <- names(grf06)[str_detect(names(grf06), regex("^pro_?name$", ignore_case = TRUE))][1]
stopifnot(!is.na(pro_name_col))

pro02a_col <- names(group)[str_detect(names(group), regex("^PRO02A$", ignore_case = TRUE))][1]
stopifnot(!is.na(pro02a_col))

need2 <- c(
  "egriss_region","g_conled","gLOC01",
  "PRO08B.A","PRO08B.B","PRO08B.C","PRO08B.D","PRO08B.E","PRO08B.F","PRO08B.G","PRO08B.H","PRO08B.X",
  "PRO09",
  "PRO10.A","PRO10.B","PRO10.C","PRO10.Z"
)
have2 <- intersect(need2, names(group))

# De-dup group by standardized name (if multiple rows per PRO02A exist, take first non-missing per var)
group_by_name <- group %>%
  mutate(PRO02A_std = std(.data[[pro02a_col]])) %>%
  group_by(PRO02A_std) %>%
  summarise(
    across(all_of(have2), ~ {x <- .x; x[match(TRUE, !is.na(x))]} , .names = "{.col}"),
    .groups = "drop"
  )

grf06_enriched <- grf06_enriched %>%
  mutate(pro_name_std = std(.data[[pro_name_col]])) %>%
  left_join(group_by_name, by = c("pro_name_std" = "PRO02A_std")) %>%
  select(-pro_name_std)

# --------------------- Save output ------------------------------------
preferred_order <- c("pindex2","GRF06_num","GRF06","morganization","mcountry","LOC01",
                     "egriss_region","g_conled","gLOC01",
                     "PRO08B.A","PRO08B.B","PRO08B.C","PRO08B.D","PRO08B.E","PRO08B.F","PRO08B.G","PRO08B.H","PRO08B.X",
                     "PRO09","PRO10.A","PRO10.B","PRO10.C","PRO10.Z")

cols <- c(intersect(preferred_order, names(grf06_enriched)),
          setdiff(names(grf06_enriched), preferred_order))

if (bExport == 1){
  grf06_enriched %>%
  select(all_of(cols)) %>%
  write.xlsx(out_path, na = "")
}


message("✅ Done. File saved to: ", out_path)

# =====================================================================
# AR.GRF06.1 — Linkage to GRF Pledges (Overall, Country-led, Institution-led)
# Source: GRF06_roster_clean.csv (GAIN 2024)
# =====================================================================
suppressPackageStartupMessages({
  library(readr); library(dplyr); library(tidyr); library(stringr)
  library(flextable); library(officer)  # for fp_border(), fp_text()
})

# ---- Paths ----
# base_dir <- "C:/Users/Ladina/UNHCR/EGRISS Secretariat - Documents/905 - Implementation of Recommendations/01_GAIN Survey/Integration & GAIN Survey/EGRISS GAIN Survey 2024"
in_clean <- file.path(working_dir, "GRF06_roster_clean.xlsx")

# ---- Read ----
grf <- openxlsx::read.xlsx(in_clean)   # 2 Dec 2026: no CSO merge in 5.2

# ---- Safety: ensure needed vars ----
stopifnot("GRF06" %in% names(grf) | "GRF06_num" %in% names(grf))
stopifnot("g_conled" %in% names(grf))

# Standardize GRF06 label if needed
if (!"GRF06" %in% names(grf)) {
  grf <- grf %>%
    mutate(GRF06 = case_when(
      GRF06_num == 1L ~ "Yes",
      GRF06_num == 2L ~ "No",
      GRF06_num == 8L ~ "Don't know",
      GRF06_num == 9L ~ "Blank",
      TRUE            ~ NA_character_
    ))
}

# ---- Keep only valid g_conled (1/2) and map to buckets ----
grf <- grf %>%
  filter(g_conled %in% c(1, 2)) %>%
  mutate(
    # 2026 fix: house labels, sentence case
    conled_bucket = if_else(g_conled == 1, lab_country, lab_inst),
    linkage_bucket = case_when(
      GRF06 == "Yes"                          ~ "Linked to a GRF pledge",
      GRF06 == "No"                           ~ "Not linked to a GRF pledge",
      GRF06 %in% c("Don't know", "Blank") | is.na(GRF06)
      ~ "Don't know or no response",
      TRUE                                    ~ "Don't know or no response"
    )
  )

# ---- Build table (rows = linkage buckets within each slice) ----
order_slices <- c("Overall", lab_country, lab_inst)   # 2026 fix: house labels
order_rows   <- c("Linked to a GRF pledge",
                  "Not linked to a GRF pledge",
                  "Don't know or no response")

df_long <- bind_rows(
  grf %>% mutate(slice = "Overall"),
  grf %>% filter(conled_bucket == lab_country) %>% mutate(slice = lab_country),
  grf %>% filter(conled_bucket == lab_inst) %>% mutate(slice = lab_inst)
) %>%
  mutate(slice = factor(slice, levels = order_slices)) %>%
  group_by(slice, linkage_bucket) %>%
  summarise(Total = n(), .groups = "drop") %>%
  group_by(slice) %>%
  complete(linkage_bucket = order_rows, fill = list(Total = 0)) %>%
  ungroup() %>%
  mutate(linkage_bucket = factor(linkage_bucket, levels = order_rows)) %>%
  arrange(slice, linkage_bucket)

tbl_rows <- df_long %>%
  transmute(
    `Example Category` = slice,
    `Relation of Example to GRF Pledges of the Organization` = linkage_bucket,
    Total
  )


# Add historical data
# survey_year and survey_year-1 used as dynamic column names
cur_yr  <- as.character(survey_year)
# 2026 fix: the hard-coded figures below are the 2024 column of GAIN Tables 2025 (19, 3, 4, 17, 3, 3, 2, 0, 1),
# so the column is labelled 2024, not survey_year - 1. The 2025 figures are not added here (decision pending).
prev_yr <- as.character(survey_year - 2)

tbl_rows <- tbl_rows %>%
  rename(!!sym(cur_yr) := Total) %>% # Ensure sym() is used for the LHS
  mutate(!!sym(prev_yr) := c(19, 3, 4, 17, 3, 3, 2, 0, 1), .before = !!sym(cur_yr)) %>%
  mutate(Total = .data[[prev_yr]] + .data[[cur_yr]])


# ---- Flextable styling (EGRISS palette) ----
primary_color   <- "#4cc3c9"
secondary_color <- "#3b71b3"
accent_color    <- "#072d62"

header_border <- fp_border(color = "black", width = 1)
heavy_border  <- fp_border(color = "black", width = 2)
# group_border  <- fp_border(color = secondary_color, width = 1.2)

first_rows <- which(!duplicated(tbl_rows$`Example Category`))

ar.5.2 <- flextable(tbl_rows) %>%
  theme_vanilla() %>%
  set_header_labels(
    `Example Category` = "Example lead",   # 2026 fix: sentence case
    `Relation of Example to GRF Pledges of the Organization` = "Relation of the example to the organization's GRF pledges",
    Total = "Total"
  ) %>%
  # Use an alternative method to rename the dynamic year columns
  mk_par(j = prev_yr, part = "header", value = as_paragraph(paste0(prev_yr, "*"))) %>%
  mk_par(j = cur_yr, part = "header", value = as_paragraph(cur_yr)) %>%
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 0.5)) %>%
  bold(part = "header") %>%
  fontsize(size = 10, part = "all") %>%
  bg(part = "header", bg = primary_color) %>%
  color(part = "header", color = "black") %>%
  merge_v(j = "Example Category") %>%
  border_outer(border = heavy_border) %>%
  bg(j = ~ Total, bg = "#c9daf8") %>%  # Highlight the total column
  bg(j = which(names(tbl_rows) == cur_yr), bg = "#F4CCCC") %>%
  autofit() %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 5.2: Linkages of GAIN examples with GRF pledges on statistical inclusion, ", prev_yr, " and ", survey_year),   # 2026 fix: period shown
        props = fp_text(font.size = 10)
      )
    )
  ) %>%
  add_footer_row(
    values = paste0(
      # 2026 fix: header and note now give the same year
      notes("GAIN examples reported by organizations that hold GRF pledges on statistical inclusion, by whether the example is linked to one of those pledges and example lead.",
            paste0("* ", prev_yr, " figures as published in GAIN Tables 2025, entered by hand."),
            "CSO-led or other examples are not included, as in the published 2024 and 2025 figures.")
    ),
    colwidths = ncol(tbl_rows)
  ) %>%
  fontsize(size = 7, part = "footer")  %>%
  fix_border_issues()




ar.5.2

if (bExport == 1){
  save_as_html(ar.5.2, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.5.2.html") 
}