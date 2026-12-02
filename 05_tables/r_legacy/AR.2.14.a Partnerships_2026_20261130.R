# ============================================================================================================
# AR.2.14.a: Partnerships and Type of Support in [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). 2026 rows of the group roster:
#   PRO17 partners involved (1 yes), PRO18_n partners listed (max 8),
#   PRO18_any_tech / PRO18_any_fin at least one partner gave technical / financial support (0/1),
#   PRO18_n_tech / PRO18_n_fin partners giving each kind of support.
# Rows by example lead and use of the Recommendations, as Table 2.11.
# ============================================================================================================

part_roster <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx"))

lab_using14     <- "Using the Recommendations"
lab_not_using14 <- "Not using the Recommendations and other*"
lab_all14       <- "Total"

part_base <- part_roster %>%
  filter(year == survey_year) %>%
  mutate(
    `Example Lead` = case_when(
      g_conled == 1 ~ lab_country,
      g_conled == 2 ~ lab_inst,
      g_conled == 3 ~ lab_cso,
      TRUE ~ "Unknown"
    ),
    Recommendations = if_else(PRO09 %in% 1, lab_using14, lab_not_using14)
  )

sum_part <- function(df) {
  df %>% summarise(
    Examples              = n(),
    with_partners         = sum(PRO17 == 1, na.rm = TRUE),
    partners_named        = sum(PRO18_n, na.rm = TRUE),
    any_tech              = sum(PRO18_any_tech == 1, na.rm = TRUE),
    any_fin               = sum(PRO18_any_fin == 1, na.rm = TRUE),
    n_tech                = sum(PRO18_n_tech, na.rm = TRUE),
    n_fin                 = sum(PRO18_n_fin, na.rm = TRUE),
    .groups = "drop"
  )
}

part_table <- bind_rows(
  part_base %>% group_by(Recommendations) %>% sum_part() %>% mutate(`Example Lead` = "Overall"),
  part_base %>% sum_part() %>% mutate(`Example Lead` = "Overall", Recommendations = lab_all14),
  part_base %>% group_by(`Example Lead`, Recommendations) %>% sum_part(),
  part_base %>% group_by(`Example Lead`) %>% sum_part() %>% mutate(Recommendations = lab_all14)
) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels),
          factor(Recommendations, levels = c(lab_using14, lab_not_using14, lab_all14))) %>%
  select(`Example Lead`, Recommendations, Examples, with_partners, partners_named, any_tech, any_fin, n_tech, n_fin)

total_rows14 <- which(part_table$Recommendations == lab_all14)

# Check figures
n_support14 <- sum(!is.na(part_base$PRO18_any_tech) | !is.na(part_base$PRO18_any_fin))
contr14 <- part_base %>% sum_part() %>% mutate(answered_support = n_support14)

ar.2.14.a <- flextable(part_table) %>%
  set_header_labels(
    `Example Lead` = "Example lead", Recommendations = "Use of the Recommendations",
    Examples = "Examples", with_partners = "Examples with partners", partners_named = "Partners named",
    any_tech = "Examples with technical support from at least one partner",
    any_fin  = "Examples with financial support from at least one partner",
    n_tech   = "Partner mentions with technical support",
    n_fin    = "Partner mentions with financial support"
  ) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  width(j = 1, width = 1.2) %>%
  width(j = 2, width = 1.5) %>%
  width(j = 3:9, width = 0.9) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  merge_v(j = 1) %>%
  bold(i = total_rows14, j = 2:9, part = "body") %>%
  bg(bg = "#c9daf8", j = 3, part = "body") %>%
  add_footer_row(
    values = paste0(notes(
      "Table 2.14.a is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("Examples with partners are those whose respondent reported that partners were involved; respondents could list up to eight partners."),
      paste0("The four support columns are based on the ", n_support14,
             " examples with partners that answered the question on the type of support given by each partner."),
      "A partner can give both technical and financial support, so an example, and a partner mention, can be counted under both types of support.",
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other) and by use of the Recommendations.",
      note_leads, note_recs), "\n", note_other),
    colwidths = ncol(part_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.14.a: Partnerships and type of support in ", survey_year),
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
ar.2.14.a

if (bExport == 1){
  # review 2 Dec 2026 (Filip): Table 2.14.a cut from the latest version, not exported

  # save_as_html(ar.2.14.a, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.14.a.html")
}
