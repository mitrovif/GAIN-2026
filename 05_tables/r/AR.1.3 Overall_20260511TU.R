
# ============================================================================================================
# AR.1.3: Breakdown of Mixed-Use Examples of IRRS, IRIS and IROSS Implementation (AR: pg. 25)
# ============================================================================================================

library(dplyr)
library(tidyr)
library(flextable)


# Filter for Mixed Use Entries
mixed_use_table <- group_roster %>%
  filter(g_recuse == "Mixed") %>%
  mutate(
    Mixed_Category = case_when(
      PRO10.A == 1 & PRO10.B == 1 & PRO10.C != 1 ~ "IRRS + IRIS",
      PRO10.A == 1 & PRO10.B != 1 & PRO10.C == 1 ~ "IRRS + IROSS",
      PRO10.A != 1 & PRO10.B == 1 & PRO10.C == 1 ~ "IRIS + IROSS",
      PRO10.A == 1 & PRO10.B == 1 & PRO10.C == 1 ~ "IRRS + IRIS + IROSS",   # 2026 fix: was "All 3 Combined"
      TRUE ~ "Other"
    ),
    `Example Lead` = case_when(
      g_conled == 1 ~ lab_country,          # 2026 fix: house labels
      g_conled %in% c(2, 3) ~ lab_inst,
      TRUE ~ "Unknown"
    )
  ) %>%
  filter(Mixed_Category != "Other") %>%
  group_by(`Example Lead`, Mixed_Category, ryear) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = ryear, values_from = Count, values_fill = 0) %>%
  # 2026 fix: same combination rows for every lead (0 where a combination was not reported)
  complete(`Example Lead`, Mixed_Category = mix_levels[1:4], fill = list(`2021` = 0, `2022` = 0, `2023` = 0, `2024` = 0, `2025` = 0, `2026` = 0)) %>%
  select(`Example Lead`, Mixed_Category, `2021`, `2022`, `2023`, `2024`, `2025`, `2026`)  # Removed 

# Create total rows per Example Lead
group_totals <- mixed_use_table %>%
  group_by(`Example Lead`) %>%
  summarise(
    `2021` = sum(`2021`, na.rm = TRUE),
    `2022` = sum(`2022`, na.rm = TRUE),
    `2023` = sum(`2023`, na.rm = TRUE),
    `2024` = sum(`2024`, na.rm = TRUE),
    `2025` = sum(`2025`, na.rm = TRUE), `2026` = sum(`2026`, na.rm = TRUE)
  ) %>%
  mutate(Mixed_Category = "Total")

# Combine original table with totals
mixed_use_table <- bind_rows(mixed_use_table, group_totals) %>%
  arrange(`Example Lead`, factor(Mixed_Category, levels = mix_levels))

# Add Overall Summary
overall_summary <- mixed_use_table %>%
  group_by(Mixed_Category) %>%
  summarise(across(`2021`:`2026`, sum, na.rm = TRUE)) %>%
  mutate(`Example Lead` = "Overall examples")

# total_row <- overall_summary %>%
#   summarise(across(`2021`:`2024`, sum, na.rm = TRUE)) %>%
#   mutate(Mixed_Category = "Total", `Example Lead` = "Overall Examples")
# 
# overall_summary <- bind_rows(overall_summary, total_row)

# Combine Overall, Nationally Led, and Institutionally Led Tables in Correct Order
final_table <- bind_rows(
  overall_summary,                        
  mixed_use_table %>% filter(`Example Lead` == lab_country),
  mixed_use_table %>% filter(`Example Lead` == lab_inst)
)  %>%
  rename(`Combination of the Recommendations used` = Mixed_Category) %>%   # 2026 fix: sentence case header
  select(c("Example Lead", "Combination of the Recommendations used", "2021", "2022", "2023", "2024", "2025", "2026")) %>%
  mutate(Total = rowSums(across(`2021`:`2026`), na.rm = TRUE))


final_table <- final_table %>% 
  mutate(`2021` = ifelse(`Combination of the Recommendations used` %in% c('IRRS + IRIS + IROSS', 'IRIS + IROSS', 'IRRS + IROSS'), '-', `2021`),
         `2022` = ifelse(`Combination of the Recommendations used` %in% c('IRIS + IROSS', 'IRRS + IROSS'), '-', `2022`)) %>% 
  # 2026 fix: combinations in the order IRRS + IRIS, IRRS + IROSS, IRIS + IROSS, all three, then Total
  arrange(factor(`Example Lead`, levels = house_lead_levels), factor(`Combination of the Recommendations used`, levels = mix_levels)) %>%
  rename(`Example lead` = `Example Lead`)

# Remove duplicated Example Lead labels for cleaner presentation
# final_table$`Example Lead` <- ifelse(duplicated(final_table$`Example Lead`), "", final_table$`Example Lead`)

# Create flextable with outer border
ar.1.3 <- flextable(final_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  border_outer(part = "all", border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%
  bg(bg = "#c9daf8", j = ~ Total) %>%
  merge_v(j = ~ `Example lead`) %>%
  # 2026 fix: Total rows found by label (institution-led now has the same rows as country-led)
  bg(i = ~ `Combination of the Recommendations used` == "Total", bg = "#3B71B3") %>%
  color(i = ~ `Combination of the Recommendations used` == "Total", color = "white", part = "body") %>%
  autofit() %>%
  add_footer_row(
    values = paste0(
      # 2026 fix: no 2025 Annual Report page reference, house wording
      notes("Only examples that used more than one set of the Recommendations, by example lead and year of reporting in GAIN.",
            note_inst_incl_cso, note_recs),
      "\n- : not applicable. The IROSS were adopted in 2023; some examples used a draft of the statelessness recommendations in 2022."
    ),
    colwidths = ncol(final_table)
  ) %>% # Correctly closed add_footer_row
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 1.3: Breakdown of mixed-use examples of IRRS, IRIS and IROSS implementation, ", span(2021)),   # 2026 fix: period shown
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )%>%
  fix_border_issues()

# Display the new table
ar.1.3

if (bExport == 1){
  save_as_html(ar.1.3, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.1.3.html") 
}
