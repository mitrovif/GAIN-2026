# =============================================================================================================
# AR.6.1: Future Examples Using Main Type of Data Source or Tool by Implementation Group (AR: Figure 7, pg. 31)
# 1 Dec 2026 (review note):
#   - a second count column shows the future examples by all data sources or tools reported (multi-select, as
#     PRO08B for reported examples): the main source FPR05 plus the other sources FPR05B (select all that apply).
#     A source is counted once per future example, so the column adds up to more than the number of examples.
#   - aux_6.1_planned_vs_reported.csv (Export Tables folder): by data source or tool and lead, future examples
#     listed in GAIN 2024 (planned for 2025) and examples reported in GAIN 2025; future examples listed in GAIN 2025
#     (planned for 2026) and examples reported in GAIN 2026. Two measures: main source and all sources.
#     GAIN 2024 asked only one multi-select question (FPR05, "data sources or tools you plan to use"), with no main
#     source, so its main-source figures are blank (NA) and its all-sources figures come from that question.
#     Reported examples: PRO08 (main source, asked from GAIN 2025 on in this form) and PRO08B.A-X (all sources).
# =============================================================================================================

group_roster_file2 <- file.path(working_dir, "analysis_ready_group_roster2.xlsx")
group_roster2 <- read.xlsx(group_roster_file2)

fpr05_columns <- grep("^FPR05", names(group_roster2), value = TRUE)

sapply(group_roster2[, fpr05_columns], class)
group_roster2 <- group_roster2 %>%
  mutate(across(all_of(fpr05_columns), ~ suppressWarnings(as.numeric(.))))

contr <- group_roster2 %>% 
  group_by(LOC01, FPR05) %>% 
  tally()

contr <- group_roster2 %>% 
  filter(is.na(LOC01)) %>% 
  dplyr::select(pindex2)

# ---- shared codes (1 Dec 2026) ----
src_codes61 <- c("11" = "Survey", "12" = "Administrative data", "13" = "Census", "14" = "Data integration", "15" = "Non-traditional",
                 "16" = "Strategy", "17" = "Guidance/toolkit", "18" = "Workshop/training", "96" = "Other")
# Kobo option names at the end of the multi-select column names, in the same order as the codes
src_opts61 <- c("SURVEY", "ADMINISTRATIVE.DATA", "CENSUS", "DATA.INTEGRATION", "NON.TRADITIONAL", "STRATEGY", "GUIDANCE.TOOLKIT", "WORKSHOP.TRAINING", "OTHER")
lead61 <- function(x) case_when(x == 1 ~ lab_country, x == 2 ~ lab_inst, x == 3 ~ lab_cso, TRUE ~ "Unknown")
norm_names61 <- function(n) gsub("[^A-Za-z0-9]+", ".", n)   # the same column read by read.xlsx or read.csv
# 0/1 matrix (rows = examples, columns = the nine sources) from multi-select columns whose name ends in the option
multi61 <- function(df, prefix_rx) {
  nn <- norm_names61(names(df))
  sapply(src_opts61, function(o) {
    j <- which(grepl(prefix_rx, nn) & grepl(paste0("\\.", gsub("\\.", "\\\\.", o), "$"), nn))
    if (length(j) == 0) return(rep(0L, nrow(df)))
    as.integer(Reduce(`|`, lapply(j, function(k) suppressWarnings(as.numeric(df[[k]])) %in% 1)))
  })
}
# all sources of a future roster with a main source (2025 on): main FPR05 or one of the other sources FPR05B
all_src_future61 <- function(df) {
  main <- sapply(names(src_codes61), function(cd) as.integer(suppressWarnings(as.numeric(df$FPR05)) %in% as.numeric(cd)))
  oth  <- multi61(df, "^FPR05B")
  m <- (main + oth) > 0
  colnames(m) <- unname(src_codes61); m
}

# Step 1: Create the Source column and count the number of times each source is used
source_summary <- group_roster2 %>%
  mutate(
    `Future Example Source` = case_when(
      FPR05 == 11 ~ "Survey",
      # 2026 fix: sentence case labels
      FPR05 == 12 ~ "Administrative data",
      FPR05 == 13 ~ "Census",
      FPR05 == 14 ~ "Data integration",
      FPR05 == 15 ~ "Non-traditional",
      FPR05 == 16 ~ "Strategy",
      FPR05 == 17 ~ "Guidance/toolkit",
      FPR05 == 18 ~ "Workshop/training",
      FPR05 == 96 ~ "Other",
      TRUE ~ "Unknown"),
      `Reported for` = case_when(
        # 2026 fix: house lead labels (country-led, institution-led, CSO-led or other)
        LOC01 == 1 ~ lab_country,
        LOC01 == 2 ~ lab_inst,
        LOC01 == 3 ~ lab_cso,
        TRUE ~ "Unknown"
    )
  ) %>%
  group_by(`Reported for`, `Future Example Source`) %>% 
  summarise(n = n(), .groups = "drop") %>% 
  rename(`Future Examples (2026/2027)` = n) %>%
  ungroup()

# 1 Dec 2026: all sources or tools reported (main or other), by lead
all61_m <- all_src_future61(group_roster2)
all_summary61 <- as_tibble(all61_m) %>% mutate(`Reported for` = lead61(group_roster2$LOC01)) %>%
  tidyr::pivot_longer(-`Reported for`, names_to = "Future Example Source", values_to = "v") %>%
  group_by(`Reported for`, `Future Example Source`) %>% summarise(All = sum(v), .groups = "drop") %>%
  filter(All > 0)
n_any61 <- sum(rowSums(all61_m) > 0)

# 2026 fix: leads in the house order and a Total row per lead (as in Tables 1.3 and 2.1); the overall total is in the footnote
fut_levels <- c("Survey", "Census", "Administrative data", "Data integration", "Non-traditional", "Strategy",
                "Guidance/toolkit", "Workshop/training", "Other", "Unknown", "Total")
lead_tot61 <- source_summary %>% group_by(`Reported for`) %>%
  summarise(`Future Examples (2026/2027)` = sum(`Future Examples (2026/2027)`), .groups = "drop") %>%
  mutate(`Future Example Source` = "Total")
# Total row of the all-sources column: future examples of the lead (each counted once), as in the main column
lead_tot_all61 <- tibble(`Reported for` = lead61(group_roster2$LOC01)) %>% count(`Reported for`, name = "All") %>%
  mutate(`Future Example Source` = "Total")
source_summary <- full_join(bind_rows(source_summary, lead_tot61), bind_rows(all_summary61, lead_tot_all61),
                            by = c("Reported for", "Future Example Source")) %>%
  mutate(`Future Examples (2026/2027)` = coalesce(`Future Examples (2026/2027)`, 0L), All = coalesce(All, 0L)) %>%
  arrange(factor(`Reported for`, levels = c(lab_country, lab_inst, lab_cso, "Unknown")),
          factor(`Future Example Source`, levels = fut_levels)) %>%
  select(`Reported for`, `Future Example Source`, `Future Examples (2026/2027)`, All)
tot_rows61 <- which(source_summary$`Future Example Source` == "Total")
n_future61 <- sum(lead_tot61$`Future Examples (2026/2027)`)
stopifnot(sum(source_summary$All[tot_rows61]) == n_future61)


# Create a FlexTable for Word
ar.6.1 <- flextable(source_summary) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  bg(bg = "#c9daf8", j = ~ `Future Examples (2026/2027)`) %>%  # Highlight the Count column
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(border = fp_border(color = "gray", width = 0.5), part = "all") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  fontsize(size = 10, part = "all") %>%  # Set font size
  merge_v(j = "Reported for") %>%
  bg(i = tot_rows61, bg = "#3B71B3") %>% color(i = tot_rows61, color = "white", part = "body") %>%   # 2026 fix: Total rows
  set_header_labels(`Reported for` = "Example lead", `Future Example Source` = "Data source or tool",
                    `Future Examples (2026/2027)` = "Future examples (2026/2027), by main source",
                    All = "Future examples (2026/2027), by all sources reported") %>%   # 1 Dec 2026: all-sources column added
  autofit() %>%
  add_footer_row(
    values = paste0(
      # 2026 fix: no 2025 Annual Report page reference or "replicated above"
      notes("Future examples planned for 2026 and 2027, by example lead and data source or tool.",
            "In the first column each future example is counted once, under its main data source or tool.",
            "The second column counts every data source or tool reported for the example (the main one and any other selected; multiple-choice question), so its rows add up to more than the Total, which is the number of future examples.",
            paste0("In total, ", n_future61, " future examples were reported."))
    ),
    colwidths = ncol(source_summary)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        "Table 6.1: Future examples by main data source or tool and by all data sources or tools reported, by implementation group",
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )



ar.6.1         


if (bExport == 1){
  save_as_html(ar.6.1, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.6.1.html") 
}

# =============================================================================================================
# 1 Dec 2026: aux_6.1_planned_vs_reported.csv
#   future examples listed in GAIN y (planned for y + 1) next to the examples reported in GAIN y + 1,
#   for y = survey_year - 2 and survey_year - 1, by data source or tool and lead (Overall and each lead)
# =============================================================================================================
fut_hist61 <- list(
  read.csv(gain_hist_file(survey_year - 2, "10 Data", "Analysis Ready Files", "analysis_ready_group_roster2.csv"), check.names = FALSE),
  read.xlsx(gain_hist_file(survey_year - 1, "10 Data", "01 Analysis Ready Files", "analysis_ready_group_roster2.xlsx"))
)
names(fut_hist61) <- as.character(c(survey_year - 2, survey_year - 1))
rep_roster61 <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx"))

# long counts: lead x source, measure main / all
long61 <- function(lead, main_lab, all_m) {
  leads <- c("Overall", lab_country, lab_inst, lab_cso)
  out <- list()
  for (l in leads) {
    keep <- if (l == "Overall") rep(TRUE, length(lead)) else lead == l
    main_n <- if (is.null(main_lab)) rep(NA_integer_, length(src_codes61)) else
      sapply(unname(src_codes61), function(s) sum(main_lab[keep] %in% s))
    out[[l]] <- tibble(lead = l, source = unname(src_codes61),
                       main = main_n, all = colSums(all_m[keep, , drop = FALSE]),
                       examples = sum(keep))
  }
  bind_rows(out)
}
# future rosters
fut_counts61 <- lapply(names(fut_hist61), function(y) {
  d <- fut_hist61[[y]]
  has_main <- "FPR05" %in% names(d) && any(!is.na(suppressWarnings(as.numeric(d$FPR05))))
  if (has_main) {
    m <- all_src_future61(d)
    main_lab <- unname(src_codes61[as.character(suppressWarnings(as.numeric(d$FPR05)))])
  } else {   # GAIN 2024: one multi-select question, no main source
    m <- multi61(d, "^FPR05\\.What")
    if (sum(m) == 0) m <- multi61(d, "^FPR05")
    colnames(m) <- unname(src_codes61)
    main_lab <- NULL
  }
  long61(lead61(suppressWarnings(as.numeric(d$LOC01))), main_lab, m)
})
names(fut_counts61) <- names(fut_hist61)
# reported examples
rep_main_map61 <- c("SURVEY" = "Survey", "ADMINISTRATIVE DATA" = "Administrative data", "CENSUS" = "Census", "DATA INTEGRATION" = "Data integration",
                    "NON-TRADITIONAL" = "Non-traditional", "STRATEGY" = "Strategy", "GUIDANCE/TOOLKIT" = "Guidance/toolkit",
                    "WORKSHOP/TRAINING" = "Workshop/training", "OTHER" = "Other")
rep_counts61 <- lapply(c(survey_year - 1, survey_year), function(y) {
  d <- rep_roster61 %>% filter(year == y)
  m <- sapply(c("A", "B", "C", "D", "E", "F", "G", "H", "X"), function(k) as.integer(suppressWarnings(as.numeric(d[[paste0("PRO08B.", k)]])) %in% 1))
  colnames(m) <- unname(src_codes61)
  long61(lead61(d$g_conled), unname(rep_main_map61[trimws(d$PRO08)]), m)
})
names(rep_counts61) <- as.character(c(survey_year - 1, survey_year))

pair61 <- function(f, r, tag_f, tag_r) {
  full_join(f %>% rename(!!paste0("main_", tag_f) := main, !!paste0("all_", tag_f) := all, !!paste0("examples_", tag_f) := examples),
            r %>% rename(!!paste0("main_", tag_r) := main, !!paste0("all_", tag_r) := all, !!paste0("examples_", tag_r) := examples),
            by = c("lead", "source"))
}
y0 <- survey_year - 2; y1 <- survey_year - 1; y2 <- survey_year
aux61 <- pair61(fut_counts61[[as.character(y0)]], rep_counts61[[as.character(y1)]],
                paste0("future_listed_gain", y0, "_for", y1), paste0("reported_gain", y1)) %>%
  full_join(pair61(fut_counts61[[as.character(y1)]], rep_counts61[[as.character(y2)]],
                   paste0("future_listed_gain", y1, "_for", y2), paste0("reported_gain", y2)), by = c("lead", "source")) %>%
  arrange(factor(lead, levels = c("Overall", lab_country, lab_inst, lab_cso)), factor(source, levels = unname(src_codes61)))
if (bExport == 1) readr::write_csv(aux61, file.path(output_dir, "aux_6.1_planned_vs_reported.csv"), na = "")
message("AR.6.1: aux_6.1_planned_vs_reported.csv written; future examples listed: GAIN ", y0, " ", nrow(fut_hist61[[1]]),
        ", GAIN ", y1, " ", nrow(fut_hist61[[2]]), " (GAIN ", y0, " has no main source, all sources only)")
