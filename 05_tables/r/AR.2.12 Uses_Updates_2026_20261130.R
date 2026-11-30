# ============================================================================================================
# AR.2.12: Uses of the Results of New and Previously Reported Examples in [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). Two blocks of rows:
#   - examples reported in 2026: PRO14B_use.A-Z (group roster, 2026 rows; base: examples that answered)
#   - updates on examples reported in 2023-2025: UPD04.A-Z (analysis_ready_updates_2026.xlsx; base: all updates)
# The two questions offer the same eight answers, so the columns are shared.
# ============================================================================================================

# Read into their own objects so the shared group_roster used by later scripts is not changed
uses12_roster  <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx"))
uses12_updates <- read.xlsx(file.path(working_dir, "analysis_ready_updates_2026.xlsx"))

uses12_codes  <- c("A", "B", "C", "D", "E", "X", "Y", "Z")
uses12_labels <- c(
  "National or sub-national strategy, plan or policy",
  "Law or regulation",
  "Decisions on budget or funding",
  "Reporting to international bodies, for example SDG or Global Compact on Refugees reporting",
  "Humanitarian or development response plan or programme",
  "Other official purpose",
  "Not used for any official purpose, as far as I know",
  "Don't know"
)
lab_n12 <- "Examples or updates"

uses12_lead <- function(x) case_when(
  x == 1 ~ lab_country,
  x == 2 ~ lab_inst,
  x == 3 ~ lab_cso,
  TRUE   ~ "Unknown"
)

# One block: rows by lead (always all three leads, in house order) plus Total
uses12_block <- function(df, vars) {
  df <- df %>% mutate(lead12 = uses12_lead(g_conled))
  by_lead <- lapply(c(lab_country, lab_inst, lab_cso), function(l) {
    d <- df %>% filter(lead12 == l)
    tibble(`Example lead` = l, !!!setNames(lapply(vars, function(v) sum(d[[v]] == 1, na.rm = TRUE)), uses12_labels),
           !!lab_n12 := nrow(d))
  })
  tot <- tibble(`Example lead` = lab_all12, !!!setNames(lapply(vars, function(v) sum(df[[v]] == 1, na.rm = TRUE)), uses12_labels),
                !!lab_n12 := nrow(df))
  bind_rows(by_lead, tot)
}
lab_all12 <- "Total"

# Block 1: examples reported in 2026 that answered the question
new_vars12 <- paste0("PRO14B_use.", uses12_codes)
new12 <- uses12_roster %>%
  filter(year == survey_year) %>%
  filter(rowSums(!is.na(across(all_of(new_vars12)))) > 0)

# Block 2: all updates on examples first reported in 2023-2025
upd_vars12 <- paste0("UPD04.", uses12_codes)
upd12 <- uses12_updates %>%
  filter(rowSums(!is.na(across(all_of(upd_vars12)))) > 0)

block_new12 <- uses12_block(new12, new_vars12)
block_upd12 <- uses12_block(upd12, upd_vars12)

first_round12 <- min(uses12_updates$ref_year, na.rm = TRUE)
last_round12  <- max(uses12_updates$ref_year, na.rm = TRUE)
head_new12 <- paste0("Examples reported in ", survey_year)
head_upd12 <- paste0("Updates on examples reported in ", span(first_round12, last_round12))

uses12_table <- bind_rows(
  heading_row(block_new12, head_new12) %>% mutate(across(everything(), as.character)),
  block_new12 %>% mutate(across(everything(), as.character)),
  heading_row(block_upd12, head_upd12) %>% mutate(across(everything(), as.character)),
  block_upd12 %>% mutate(across(everything(), as.character))
)

head_rows12  <- which(uses12_table$`Example lead` %in% c(head_new12, head_upd12))
total_rows12 <- which(uses12_table$`Example lead` == lab_all12)

# Check figures (all should agree with the source counts)
contr12 <- list(
  new_answered = nrow(new12),
  new_uses     = colSums(new12[, new_vars12] == 1, na.rm = TRUE),
  updates      = nrow(upd12),
  upd_uses     = colSums(upd12[, upd_vars12] == 1, na.rm = TRUE)
)

ar.2.12 <- flextable(uses12_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  width(j = 1, width = 1.5) %>%
  width(j = 2:9, width = 0.8) %>%
  width(j = 10, width = 0.8) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  bg(bg = "#c9daf8", j = ncol(uses12_table)) %>%
  merge_h(i = head_rows12) %>%
  bg(bg = "#D9D9D9", i = head_rows12) %>%
  bold(i = head_rows12, part = "body") %>%
  bold(i = total_rows12, part = "body") %>%
  add_footer_row(
    values = paste0(notes(
      "Table 2.12 is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("The first block counts examples reported in ", survey_year, " that answered the question on the uses of their results (",
             nrow(new12), " examples)."),
      paste0("The second block counts updates given in ", survey_year, " on examples first reported in GAIN from ", first_round12,
             " to ", last_round12, " (", nrow(upd12), " updates on ", n_distinct(upd12$proj_code), " distinct examples, as more than one respondent can update the same example); the lead of an update is that of the respondent's organization."),
      "Several uses could be selected, so the uses add up to more than the number of examples or updates.",
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other).",
      note_leads, note_recs)),
    colwidths = ncol(uses12_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.12: Uses of the results of new and previously reported examples in ", survey_year),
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
ar.2.12

if (bExport == 1){
  save_as_html(ar.2.12, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.12.html")
}
