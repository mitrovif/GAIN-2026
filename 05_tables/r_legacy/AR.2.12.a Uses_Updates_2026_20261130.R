# ============================================================================================================
# AR.2.12.a: Uses of the Results of Examples Reported in Earlier Rounds, Updated in [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). The counterpart of Table 2.11 for updates.
# Source: analysis_ready_updates_2026.xlsx, one row per update given in 2026 on an example first reported in
# GAIN 2023, 2024 or 2025 (ref_year). UPD04.A-Z (0/1) is the same multi-select of uses as PRO14B_use.A-Z.
# Rows: Overall, then each lead present (lead of the respondent's organization), split by round first reported.
# ============================================================================================================

upd12a <- read.xlsx(file.path(working_dir, "analysis_ready_updates_2026.xlsx"))

codes12a <- c("A", "B", "C", "D", "E", "X", "Y", "Z")
vars12a  <- paste0("UPD04.", codes12a)
labels12a <- c(
  "National or sub-national strategy, plan or policy",
  "Law or regulation",
  "Decisions on budget or funding",
  "Reporting to international bodies, for example SDG or Global Compact on Refugees reporting",
  "Humanitarian or development response plan or programme",
  "Other official purpose",
  "Not used for any official purpose, as far as I know",
  "Don't know"
)
lab_total12a <- "Total"

# Base: updates that answered the question (any use variable not NA)
upd12a <- upd12a %>%
  filter(rowSums(!is.na(across(all_of(vars12a)))) > 0) %>%
  mutate(
    lead12a = case_when(
      g_conled == 1 ~ lab_country,
      g_conled == 2 ~ lab_inst,
      g_conled == 3 ~ lab_cso,
      TRUE ~ "Unknown"
    ),
    round12a = paste("GAIN", ref_year)   # text, so the round reads as a row label, not a number
  )
rounds12a <- sort(unique(upd12a$ref_year))

sum12a <- function(df) {
  df %>% summarise(across(all_of(vars12a), ~ sum(.x == 1, na.rm = TRUE)), Updates = n(), .groups = "drop")
}

by_round12a <- function(df, lead_label) {
  bind_rows(
    df %>% group_by(round12a) %>% sum12a(),
    df %>% sum12a() %>% mutate(round12a = lab_total12a)
  ) %>%
    mutate(lead12a = lead_label) %>%
    arrange(factor(round12a, levels = c(paste("GAIN", rounds12a), lab_total12a)))
}

leads_present12a <- intersect(c(lab_country, lab_inst, lab_cso), unique(upd12a$lead12a))
no_cso12a <- !(lab_cso %in% leads_present12a)

uses12a_table <- bind_rows(
  by_round12a(upd12a, "Overall"),
  lapply(leads_present12a, function(l) by_round12a(upd12a %>% filter(lead12a == l), l))
) %>%
  select(lead12a, round12a, all_of(vars12a), Updates) %>%
  rename(`Example lead` = lead12a, `Round first reported` = round12a) %>%
  rename_with(~ labels12a, all_of(vars12a))

total_rows12a <- which(uses12a_table$`Round first reported` == lab_total12a)

# Check figures: the Overall Total row must equal the UPD04 sums
contr12a <- list(
  updates  = nrow(upd12a),
  examples = n_distinct(upd12a$proj_code),
  uses     = colSums(upd12a[, vars12a] == 1, na.rm = TRUE),
  by_round = table(upd12a$ref_year),
  by_lead  = table(upd12a$lead12a)
)

ar.2.12.a <- flextable(uses12a_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  width(j = 1, width = 1.2) %>%
  width(j = 2, width = 0.9) %>%
  width(j = 3:10, width = 0.8) %>%
  width(j = 11, width = 0.75) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  merge_v(j = ~ `Example lead`) %>%
  bold(i = total_rows12a, j = 2:11, part = "body") %>%
  bg(bg = "#c9daf8", j = ~ Updates) %>%
  add_footer_row(
    values = notes(
      "Table 2.12.a is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("Each row counts updates given in ", survey_year, " on examples first reported in GAIN from ",
             min(rounds12a), " to ", max(rounds12a), " that answered the question on the uses of their results."),
      "Several uses could be selected, so the uses add up to more than the number of updates.",
      paste0("More than one respondent can update the same example, so the ", nrow(upd12a), " updates cover ",
             n_distinct(upd12a$proj_code), " distinct examples."),
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other) and by the GAIN round in which they were first reported; the lead of an update is that of the respondent's organization.",
      if (no_cso12a) "No updates were given on CSO-led or other examples." else NULL,
      note_leads),
    colwidths = ncol(uses12a_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.12.a: Uses of the results of examples reported in earlier rounds, updated in ", survey_year),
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
ar.2.12.a

if (bExport == 1){
  # review V9 (2 Dec 2026): merged into the country-led Table 2.12, not exported

  # save_as_html(ar.2.12.a, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.12.a.html")
}
