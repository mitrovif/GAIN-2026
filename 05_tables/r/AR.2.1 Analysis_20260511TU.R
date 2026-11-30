
# =============================================================================================================
# AR.2.1: Institution-Led Examples by Level of Implementation in [YEAR] (AR: pg. 30)
# =============================================================================================================

# institutional_implementation_table_level <- group_roster %>%
#   filter(g_conled == 2 | g_conled == 3) %>%
#   mutate(
#     Use_of_Recommendations = case_when(
#       PRO09 == 1 ~ "Institution-led examples using the Recommendations",
#       PRO09 == 2 ~ "Institution-led examples not using the Recommendations",
#       PRO09 == 8 ~ "Use of the Recommendations not reported",
#       TRUE ~ "Use of the Recommendations not reported"
#     ),
#     Implementation_Level = case_when(
#       PRO03B == 1 ~ "Global",
#       PRO03B == 2 ~ "Regional",
#       PRO03B == 3 ~ "Country",
#       PRO03B == 8 ~ "Undetermined",
#       TRUE ~ "Undetermined"
#     )
#   ) %>%
#   group_by(Use_of_Recommendations, Implementation_Level, ryear) %>%
#   summarise(Total_Examples = n(), .groups = "drop") %>%
#   pivot_wider(names_from = ryear, values_from = Total_Examples, values_fill = 0) %>%
#   select(c("Use_of_Recommendations", "Implementation_Level", "2021", "2022", "2023", "2024")) %>%
#   rowwise() %>%
#   mutate(Total = sum(c_across(`2021`:`2024`), na.rm = TRUE)) %>%
#   ungroup() %>%
#   arrange(
#     factor(Use_of_Recommendations, levels = c("Institution-led examples using the Recommendations", 
#                                               "Institution-led examples not using the Recommendations")),
#     factor(Implementation_Level, levels = c("Global", "Regional", "Country", "Undetermined"))
#   ) %>%
#   select(`Use of Recommendations` = Use_of_Recommendations, `Example Level` = Implementation_Level, `2021`, `2022`, `2023`, `2024`, Total)  # Ensure correct column order

institutional_implementation_table_level <- group_roster %>%
  filter(g_conled == 2 | g_conled == 3) %>%
  mutate(
    Use_of_Recommendations = case_when(
      PRO09 == 1 ~ "Institution-led examples using the Recommendations",
      PRO09 == 2 ~ "Institution-led examples not using the Recommendations",
      # 2026 fix: code 8 is "don't know", so the group is not only "not reported"
      PRO09 == 8 ~ "Don't know or not reported if the Recommendations were used",
      TRUE ~ "Don't know or not reported if the Recommendations were used"
    ),
    Implementation_Level = case_when(
      PRO03B == 1 ~ "Global",
      PRO03B == 2 ~ "Regional",
      PRO03B == 3 ~ "National",        # 2026 fix: "Country" -> "National" (level of implementation; footnote says national)
      PRO03B == 8 ~ "Undetermined",
      TRUE ~ "Undetermined"
    )
  ) %>%
  group_by(Use_of_Recommendations, Implementation_Level, ryear) %>%
  summarise(Total_Examples = n(), .groups = "drop") %>%
  pivot_wider(names_from = ryear, values_from = Total_Examples, values_fill = 0) %>%
  select(c("Use_of_Recommendations", "Implementation_Level", "2021", "2022", "2023", "2024", "2025", "2026")) %>%
  rowwise() %>%
  mutate(Total = sum(c_across(`2021`:`2026`), na.rm = TRUE)) %>%
  ungroup()

# Add totals per Use_of_Recommendations 
totals <- institutional_implementation_table_level %>%
  group_by(Use_of_Recommendations) %>%
  summarise(across(c(`2021`:`2026`, Total), sum, na.rm = TRUE), .groups = "drop") %>%
  mutate(Implementation_Level = "Total")

# Bind and arrange
institutional_implementation_table_level <- institutional_implementation_table_level %>%
  bind_rows(totals) %>%
  arrange(
    factor(Use_of_Recommendations, levels = c("Institution-led examples using the Recommendations", 
                                              "Institution-led examples not using the Recommendations")),
    factor(Implementation_Level, levels = c("Global", "Regional", "National", "Undetermined", "Total"))
  ) %>%
  select(`Use of Recommendations` = Use_of_Recommendations, 
         `Example Level` = Implementation_Level, 
         `2021`, `2022`, `2023`, `2024`, `2025`, `2026`, Total)

# Calculate the totals for "Global", "Regional", "National" and "Undetermined"
# 2026 fix: the overall block left out "Undetermined", so its Total (119 in 2026) was lower than all
# institution-led examples in Table 1.1 (124); it now includes them and matches Table 1.1.
summary_rows <- institutional_implementation_table_level %>%
  filter(`Example Level` %in% c("Global", "Regional", "National", "Undetermined")) %>%
  group_by(`Example Level`) %>%
  summarise(across(`2021`:`2026`, sum, na.rm = TRUE), Total = sum(Total, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(`Use of Recommendations` = "Overall institution-led examples") %>%
  arrange(factor(`Example Level`, levels = c("Global", "Regional", "National", "Undetermined"))) %>%
  
  # add overall total row
  bind_rows(
    .,
    summarise(., across(`2021`:`2026`, sum, na.rm = TRUE),
              Total = sum(Total, na.rm = TRUE)) %>%
      mutate(`Use of Recommendations` = "Overall institution-led examples",
             `Example Level` = "Total")
  ) %>%
  
  select(c("Use of Recommendations", "Example Level", "2021", "2022", "2023", "2024", "2025", "2026", "Total"))


# Add the summary rows at the top of the original table
institutional_implementation_table_level <- bind_rows(summary_rows, institutional_implementation_table_level)

# Beautify and create FlexTable for Word
ar.2.1 <- flextable(institutional_implementation_table_level) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%   # Highlight the 2024 column
  bg(bg = "#c9daf8", j = ~ Total) %>%   # Highlight the Total column
  merge_v(j = ~ `Use of Recommendations`) %>%  # Merge vertical cells for Use_of_Recommendations
  merge_v(j = ~ `Example Level`) %>%  # Merge vertical cells for Source
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  # border_inner_v(border = fp_border(color = "gray", width = 0.5), part = "body") %>%
  border_inner_h(border = fp_border(color = "gray", width = 0.5), part = "all") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  # 2026 fix: Total rows found by label (row numbers shift when a block has an Undetermined row)
  bg(i = ~ `Example Level` == "Total", bg = "#3B71B3") %>%
  color(i = ~ `Example Level` == "Total", color = "white", part = "body") %>%
  set_header_labels(`Use of Recommendations` = "Use of the Recommendations", `Example Level` = "Level of implementation") %>%
  fontsize(size = 10, part = "all") %>%  # Set font size
  autofit() %>%
  add_footer_row(
    # 2026 fix: no 2025 Annual Report page reference
    values = notes("Institution-led examples by level of implementation (global, regional or national), use of the Recommendations and year of reporting in GAIN.",
                   "Undetermined: level not reported.", note_inst_incl_cso)
    ,
    colwidths = ncol(institutional_implementation_table_level)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.1: Institution-led examples by level of implementation, ", span(2021)),   # 2026 fix: period shown
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )%>%
  fix_border_issues()

ar.2.1             


if (bExport == 1){
  save_as_html(ar.2.1, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.1.html") 
}