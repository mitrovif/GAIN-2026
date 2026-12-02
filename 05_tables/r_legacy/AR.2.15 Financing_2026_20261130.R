# ============================================================================================================
# AR.2.15: Sources of Financing of Examples in [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). PRO16A.A-Z (0/1, 2026 rows only), several sources possible.
# PRO18B names the donors or funding institutions (free text); only its count is used here.
# Rows by example lead and use of the Recommendations, as Table 2.11.
# ============================================================================================================

finance_roster <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx"))

fin_vars15 <- c("PRO16A.A", "PRO16A.B", "PRO16A.C", "PRO16A.D", "PRO16A.E", "PRO16A.X", "PRO16A.Z")
fin_labels15 <- c(
  "National government budget",
  "Organization's own core budget",
  "International donor or organization",
  "Private, NGO or foundation funding",
  "In-kind contributions",
  "Other source",
  "Don't know"
)

lab_using15     <- "Using the Recommendations"
lab_not_using15 <- "Not using the Recommendations and other*"
lab_all15       <- "Total"

# Base: 2026 examples that answered the question (any source variable not NA)
fin_base15 <- finance_roster %>%
  filter(year == survey_year) %>%
  filter(rowSums(!is.na(across(all_of(fin_vars15)))) > 0) %>%
  mutate(
    `Example Lead` = case_when(
      g_conled == 1 ~ lab_country,
      g_conled == 2 ~ lab_inst,
      g_conled == 3 ~ lab_cso,
      TRUE ~ "Unknown"
    ),
    Recommendations = if_else(PRO09 %in% 1, lab_using15, lab_not_using15)
  )

sum_fin15 <- function(df) {
  df %>% summarise(across(all_of(fin_vars15), ~ sum(.x == 1, na.rm = TRUE)), Examples = n(), .groups = "drop")
}

fin_table15 <- bind_rows(
  fin_base15 %>% group_by(Recommendations) %>% sum_fin15() %>% mutate(`Example Lead` = "Overall"),
  fin_base15 %>% sum_fin15() %>% mutate(`Example Lead` = "Overall", Recommendations = lab_all15),
  fin_base15 %>% group_by(`Example Lead`, Recommendations) %>% sum_fin15(),
  fin_base15 %>% group_by(`Example Lead`) %>% sum_fin15() %>% mutate(Recommendations = lab_all15)
) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels),
          factor(Recommendations, levels = c(lab_using15, lab_not_using15, lab_all15))) %>%
  select(`Example Lead`, Recommendations, all_of(fin_vars15), Examples) %>%
  rename(`Example lead` = `Example Lead`, `Use of the Recommendations` = Recommendations) %>%
  rename_with(~ fin_labels15, all_of(fin_vars15))

total_rows15 <- which(fin_table15$`Use of the Recommendations` == lab_all15)

# Examples that named donors or funding institutions (non-empty PRO18B)
n_donors15 <- finance_roster %>%
  filter(year == survey_year, !is.na(PRO18B), trimws(PRO18B) != "") %>%
  nrow()

# Check figures
contr15 <- fin_base15 %>% sum_fin15() %>% mutate(named_donors = n_donors15)

ar.2.15 <- flextable(fin_table15) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  width(j = 1, width = 1.2) %>%
  width(j = 2, width = 1.5) %>%
  width(j = 3:9, width = 0.85) %>%
  width(j = 10, width = 0.75) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  merge_v(j = ~ `Example lead`) %>%
  bold(i = total_rows15, j = 2:10, part = "body") %>%
  bg(bg = "#c9daf8", j = ~ Examples) %>%
  add_footer_row(
    values = paste0(notes(
      "Table 2.13 is new in GAIN 2026 and is not featured in the 2025 Annual Report (numbered 2.15 until 2 Dec 2026).",
      paste0("Examples reported in ", survey_year, " that answered the question on how the example was financed (",
             nrow(fin_base15), " examples)."),
      "Several sources could be selected, so the sources add up to more than the number of examples.",
      paste0("In addition, ", n_donors15, " examples answered the open question asking which donors or funding institutions were involved."),
      "Examples are disaggregated by example lead (country-led, institution-led; institution-led includes CSO-led and other examples) and by use of the Recommendations.",
      note_leads, note_recs), "\n", note_other),
    colwidths = ncol(fin_table15)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.13: Sources of financing of examples in ", survey_year),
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
ar.2.15

if (bExport == 1){
  save_as_html(ar.2.15, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.13.html")   # 2 Dec 2026: renumbered 2.13
}
