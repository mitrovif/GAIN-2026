# ============================================================================================================
# AR.2.11: Uses of the Results of IRRS, IRIS and IROSS Implementation Examples in [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). In 2026 the policy-use question became a multi-select of uses
# (PRO14B_use.A-Z, 0/1, 2026 rows only). The 2025 yes/no (PRO14B) and open text (PRO14C) are not comparable
# and are not used here.
# ============================================================================================================

# Read into its own object so the shared group_roster used by later scripts is not changed
uses_roster <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx"))

# Uses in the order of the questionnaire: A-E, then other, not used, don't know
use_vars <- c("PRO14B_use.A", "PRO14B_use.B", "PRO14B_use.C", "PRO14B_use.D",
              "PRO14B_use.E", "PRO14B_use.X", "PRO14B_use.Y", "PRO14B_use.Z")
use_labels <- c(
  "National or sub-national strategy, plan or policy",
  "Law or regulation",
  "Decisions on budget or funding",
  "Reporting to international bodies, for example SDG or Global Compact on Refugees reporting",
  "Humanitarian or development response plan or programme",
  "Other official purpose",
  "Not used for any official purpose, as far as I know",
  "Don't know"
)

lab_using     <- "Using the Recommendations"
lab_not_using <- "Not using the Recommendations and other*"
lab_all       <- "Total"

# Base: 2026 examples that answered the question (any use variable not NA)
uses_base <- uses_roster %>%
  filter(year == survey_year) %>%
  filter(rowSums(!is.na(across(all_of(use_vars)))) > 0) %>%
  mutate(
    `Example Lead` = case_when(
      g_conled == 1 ~ lab_country,
      g_conled == 2 ~ lab_inst,
      g_conled == 3 ~ lab_cso,
      g_conled == 8 ~ "Unknown",
      TRUE ~ ""
    ),
    Recommendations = case_when(
      PRO09 == 1 ~ lab_using,
      TRUE ~ lab_not_using       # PRO09 == 2 (not using) or 8 (don't know)
    )
  )

contr <- uses_base %>%
  summarise(across(all_of(use_vars), ~ sum(.x, na.rm = TRUE)), Examples = n())

# Count of examples per use, by lead and use of the Recommendations
sum_uses <- function(df) {
  df %>%
    summarise(across(all_of(use_vars), ~ sum(.x == 1, na.rm = TRUE)), Examples = n(), .groups = "drop")
}

uses_by_rec <- uses_base %>%
  group_by(`Example Lead`, Recommendations) %>%
  sum_uses()

uses_lead_total <- uses_base %>%
  group_by(`Example Lead`) %>%
  sum_uses() %>%
  mutate(Recommendations = lab_all)

uses_overall_rec <- uses_base %>%
  group_by(Recommendations) %>%
  sum_uses() %>%
  mutate(`Example Lead` = "Overall")

uses_overall_total <- uses_base %>%
  sum_uses() %>%
  mutate(`Example Lead` = "Overall", Recommendations = lab_all)

uses_table <- bind_rows(uses_overall_rec, uses_overall_total, uses_by_rec, uses_lead_total) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels),
          factor(Recommendations, levels = c(lab_using, lab_not_using, lab_all))) %>%
  select(`Example Lead`, Recommendations, all_of(use_vars), Examples) %>%
  rename(`Example lead` = `Example Lead`, `Use of the Recommendations` = Recommendations) %>%
  rename_with(~ use_labels, all_of(use_vars))

total_rows <- which(uses_table$`Use of the Recommendations` == lab_all)

# Create flextable with consistent styling and colors (as Tables 2.3 and 2.4)
ar.2.11 <- flextable(uses_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  width(j = 1, width = 1.2) %>%
  width(j = 2, width = 1.5) %>%
  width(j = 3:10, width = 0.8) %>%
  width(j = 11, width = 0.75) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  merge_v(j = ~ `Example lead`) %>%
  bold(i = total_rows, j = 2:11, part = "body") %>%
  bg(bg = "#c9daf8", j = ~ Examples) %>%
  add_footer_row(
    values = paste0(notes(
      "Table 2.11 is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      "In 2026 the question asked what the results were used for, with several answers possible, so the uses add up to more than the number of examples.",
      "In 2025 respondents answered yes or no and described the use in an open question; those answers are not comparable and are not included.",
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other) and by use of the Recommendations.",
      note_leads, note_recs), "\n", note_other),
    colwidths = ncol(uses_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.11: Uses of the results of IRRS, IRIS and IROSS implementation examples in ", survey_year),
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
ar.2.11

if (bExport == 1){
  # review V9 (2 Dec 2026): merged into the country-led Table 2.12, not exported

  # save_as_html(ar.2.11, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.11.html")
}
