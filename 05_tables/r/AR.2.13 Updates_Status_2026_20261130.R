# ============================================================================================================
# AR.2.13: Status and Progress of Examples Reported in Earlier Rounds, [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). Source: analysis_ready_updates_2026.xlsx, one row per update given in 2026
# on an example first reported in GAIN 2023, 2024 or 2025 (ref_year).
#   UPD01A progress since the last report (1 yes, 2 no, 8 don't know, 9 no response)
#   UPD02  current status, coded like PRO06 (asked when UPD01A == 1)
#   UPD03  end year changed (1 yes; not asked when the example is completed)
# 1 Dec 2026 (review note): no longer exported as a table. One row per update is written to aux_2.13.csv in the
# Export Tables folder, for a timeline visual in the print version: year first reported, start and end years as
# first reported (PRO04_year / PRO05_year of the original example in the group roster), phase when first reported,
# progress since the last report, status in 2026, whether the end year changed and the new end year (UPD03A).
# The original example is found from proj_code, PP_<...>_<year><pindex1, 4 digits><index, 4 digits>.
# The flextable code is kept below but not run.
# ============================================================================================================

upd13 <- read.xlsx(file.path(working_dir, "analysis_ready_updates_2026.xlsx"))

lab_total13 <- "Total"
rounds13 <- sort(unique(upd13$ref_year))

upd13 <- upd13 %>%
  mutate(
    lead13 = case_when(
      g_conled == 1 ~ lab_country,
      g_conled == 2 ~ lab_inst,
      g_conled == 3 ~ lab_cso,
      TRUE ~ "Unknown"
    ),
    round13 = paste("GAIN", ref_year)   # text, so the round reads as a row label, not a number
  )

sum_upd13 <- function(df) {
  df %>% summarise(
    n_upd   = n(),
    prog_y  = sum(UPD01A == 1, na.rm = TRUE),
    prog_n  = sum(UPD01A == 2, na.rm = TRUE),
    prog_dk = sum(UPD01A %in% c(8, 9) | is.na(UPD01A)),
    st_1    = sum(UPD02 == 1, na.rm = TRUE),
    st_2    = sum(UPD02 == 2, na.rm = TRUE),
    st_3    = sum(UPD02 == 3, na.rm = TRUE),
    st_4    = sum(UPD02 == 4, na.rm = TRUE),
    st_6    = sum(UPD02 == 6, na.rm = TRUE),
    st_8    = sum(UPD02 == 8, na.rm = TRUE),
    end_chg = sum(UPD03 == 1, na.rm = TRUE),
    .groups = "drop"
  )
}

by_round13 <- function(df, lead_label) {
  bind_rows(
    df %>% group_by(round13) %>% sum_upd13(),
    df %>% sum_upd13() %>% mutate(round13 = lab_total13)
  ) %>%
    mutate(lead13 = lead_label) %>%
    arrange(factor(round13, levels = c(paste("GAIN", rounds13), lab_total13)))
}

leads_present13 <- intersect(c(lab_country, lab_inst, lab_cso), unique(upd13$lead13))
upd13_table <- bind_rows(
  by_round13(upd13, "Overall"),
  lapply(leads_present13, function(l) by_round13(upd13 %>% filter(lead13 == l), l))
) %>%
  select(lead13, round13, n_upd, prog_y, prog_n, prog_dk, st_1, st_2, st_3, st_4, st_6, st_8, end_chg)

total_rows13 <- which(upd13_table$round13 == lab_total13)

# Check figures
contr13 <- list(
  updates  = nrow(upd13),
  by_round = table(upd13$ref_year),
  progress = table(upd13$UPD01A, useNA = "ifany"),
  status   = table(upd13$UPD02, useNA = "ifany"),
  end_chg  = sum(upd13$UPD03 == 1, na.rm = TRUE),
  asked_end = sum(!is.na(upd13$UPD03))
)

n_prog13  <- sum(upd13$UPD01A == 1, na.rm = TRUE)
n_asked_end13 <- sum(!is.na(upd13$UPD03))
no_cso13  <- !(lab_cso %in% leads_present13)

# 1 Dec 2026: aux file for the print version (timeline), instead of the table
orig13 <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx")) %>%
  transmute(o_year = as.numeric(year), o_pindex1 = as.numeric(pindex1), o_index = as.numeric(index),
            start_year = suppressWarnings(as.numeric(PRO04_year)), end_year_first_reported = suppressWarnings(as.numeric(PRO05_year)))
key13 <- stringr::str_match(upd13$proj_code, "_(20[0-9]{2})([0-9]{4})([0-9]{4})$")
upd13 <- upd13 %>% mutate(o_year = as.numeric(key13[, 2]), o_pindex1 = as.numeric(key13[, 3]), o_index = as.numeric(key13[, 4]))
orig13 <- orig13 %>% filter(o_year %in% upd13$o_year, !is.na(o_pindex1), !is.na(o_index))
stopifnot(!any(duplicated(orig13[, c("o_year", "o_pindex1", "o_index")])))
aux13 <- upd13 %>%
  left_join(orig13, by = c("o_year", "o_pindex1", "o_index")) %>%
  transmute(
    proj_code,
    example                  = project,
    example_lead             = lead13,
    country                  = mcountry,
    organization             = morganization,
    year_first_reported      = ref_year,
    start_year,
    end_year_first_reported,
    phase_when_first_reported = pull_phase,
    progress_since_last_report = case_when(UPD01A == 1 ~ "Yes", UPD01A == 2 ~ "No", TRUE ~ "Don't know or no response"),
    status_2026              = case_when(UPD02 == 1 ~ "Design or planning", UPD02 == 2 ~ "Implementation", UPD02 == 3 ~ "Completed",
                                         UPD02 == 4 ~ "Ongoing or recurring", UPD02 == 6 ~ "Other", UPD02 == 8 ~ "Don't know",
                                         TRUE ~ "Not asked (no progress reported)"),
    end_year_changed         = case_when(UPD03 == 1 ~ "Yes", UPD03 == 2 ~ "No", is.na(UPD03) ~ "Not asked", TRUE ~ "Don't know or no response"),
    new_end_year             = UPD03A
  ) %>%
  arrange(year_first_reported, factor(example_lead, levels = c(lab_country, lab_inst, lab_cso, "Unknown")), proj_code)
names(aux13)[names(aux13) == "status_2026"] <- paste0("status_", survey_year)
n_matched13 <- sum(!is.na(aux13$start_year) | !is.na(aux13$end_year_first_reported))
if (bExport == 1) {
  readr::write_csv(aux13, file.path(output_dir, "aux_2.13.csv"), na = "")
}
message("AR.2.13: aux_2.13.csv, ", nrow(aux13), " updates on ", n_distinct(aux13$proj_code), " examples; start or end year found for ",
        n_matched13, " updates")

if (FALSE) {   # 1 Dec 2026: table no longer built or exported (see aux_2.13.csv)
ar.2.13 <- flextable(upd13_table) %>%
  set_header_labels(
    lead13 = "Example lead", round13 = "Round first reported", n_upd = "Updates",
    prog_y = "Yes", prog_n = "No", prog_dk = "Don't know or no response",
    st_1 = "Design or planning", st_2 = "Implementation", st_3 = "Completed",
    st_4 = "Ongoing or recurring", st_6 = "Other", st_8 = "Don't know",
    end_chg = "Yes"
  ) %>%
  add_header_row(
    values = c("", "Progress since the last report", "Current status (updates reporting progress)", "End year changed"),
    colwidths = c(3, 3, 6, 1)
  ) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  align(part = "header", i = 1, align = "center") %>%
  autofit() %>%
  width(j = 1, width = 1.3) %>%
  width(j = 2, width = 0.9) %>%
  width(j = 3:13, width = 0.75) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  merge_v(j = 1) %>%
  bold(i = total_rows13, j = 2:13, part = "body") %>%
  bg(bg = "#c9daf8", j = 3, part = "body") %>%
  add_footer_row(
    values = notes(
      "Table 2.13 is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("Each row counts updates given in ", survey_year, " on examples first reported in an earlier GAIN round (",
             nrow(upd13), " updates)."),
      paste0("More than one respondent can update the same example, so the ", nrow(upd13), " updates cover ",
             n_distinct(upd13$proj_code), " distinct examples."),
      paste0("Current status was asked only when progress was reported (", n_prog13,
             " updates), and the change of end year only when the example was not completed (", n_asked_end13, " updates)."),
      "Each update has one answer per question, so the answers in each group of columns add up to no more than the number of updates.",
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other) and by the GAIN round in which they were first reported; the lead of an update is that of the respondent's organization.",
      if (no_cso13) "No updates were given on CSO-led or other examples." else NULL,
      note_leads),
    colwidths = ncol(upd13_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.13: Status and progress of examples reported in earlier rounds, ", survey_year),
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  ) %>%
  fix_border_issues()

# Display Table
ar.2.13

if (bExport == 1){
  save_as_html(ar.2.13, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.13.html")
}
}   # end of the 2.13 table code (not run)
