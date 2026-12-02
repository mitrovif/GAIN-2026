
# ============================================================================================================
# AR.1.2: Breakdown of IRRS, IRIS and IROSS implementation examples in [YEAR] (Figure 3 in New Version of AR) 
# ============================================================================================================

group_roster_file <- file.path(working_dir, "analysis_ready_group_roster.xlsx")
group_roster <- read.xlsx(group_roster_file)

# Define Colors (with transparency for better readability)
iris_color <- "#072D62AA"        # Dark Blue (IRIS)
irrs_color <- "#14234CAA"        # Navy Blue (IRRS)
iross_color <- "#3B71B9AA"       # Medium Blue (IROSS)
undetermined_color <- "#7F7F7FAA" # Grey (Undetermined)
mixed_color <- "#D9D9D9AA"        # Light Grey (Mixed)


contr <- group_roster %>% 
  group_by(PRO09, PRO10.A, PRO10.B, PRO10.C, PRO10.Z, g_recuse) %>% 
  tally()

group_roster <- group_roster %>%
  mutate(
    PRO10.A = as.numeric(gsub("[^0-9]", "", PRO10.A)),
    PRO10.B = as.numeric(gsub("[^0-9]", "", PRO10.B)),
    PRO10.C = as.numeric(gsub("[^0-9]", "", PRO10.C)),
    PRO10.Z = as.numeric(gsub("[^0-9]", "", PRO10.Z)),
    PRO09 = as.numeric(gsub("[^0-9]", "", PRO09)),
    g_recuse = case_when(
      PRO09 == 1 & PRO10.A == 1 & (is.na(PRO10.B) | PRO10.B != 1) &
        (is.na(PRO10.C) | PRO10.C != 1) ~ "IRRS",
      PRO09 == 1 & PRO10.A != 1 & PRO10.B == 1 & PRO10.C != 1 ~ "IRIS",
      PRO09 == 1 & PRO10.A != 1 & PRO10.B != 1 & PRO10.C == 1 ~ "IROSS",
      PRO09 == 1 & rowSums(cbind(PRO10.A, PRO10.B, PRO10.C), na.rm = TRUE) > 1 ~ "Mixed",
      PRO09 == 1 & PRO10.Z == 1 ~ "Undetermined",
      PRO09 == 1 & PRO10.A != 1 & PRO10.B != 1 & PRO10.C != 1 & PRO10.Z != 1 ~ "Undetermined",
      TRUE ~ "Undetermined"  # Changed NA entries to "Undetermined"
    )
  )

# Aggregate Use of Recommendations (Figure 3)
recuse_table <- group_roster %>%
  filter(PRO09 == 1) %>%
  group_by(g_conled, g_recuse, ryear) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(
    `Example Lead` = case_when(
      g_conled == 1 ~ lab_country,   # 2026 fix: house labels ("CSO-led or other", GAIN 2025 glossary)
      g_conled == 2 ~ lab_inst,
      g_conled == 3 ~ lab_cso,
      g_conled == 8 ~ "Unknown",
      TRUE ~ ""
    )
  ) %>%
  pivot_wider(names_from = ryear, values_from = Count, values_fill = 0) %>%
  mutate(Total = rowSums(across(`2021`:`2026`), na.rm = TRUE)) %>%
  select(`Example Lead`, `Use of Recommendations` = g_recuse, `2021`, `2022`, `2023`, `2024`, `2025`, `2026`, Total)

# Ensure year columns are numeric
recuse_table <- recuse_table %>%
  mutate(across(`2021`:`2026`, as.numeric),
         Total = rowSums(across(`2021`:`2026`), na.rm = TRUE))

# Remove duplicated Example Lead labels
# recuse_table$`Example Lead` <- ifelse(duplicated(recuse_table$`Example Lead`), "", recuse_table$`Example Lead`)

# Add aggregated rows for IRRS, IRIS, IROSS, Mixed, and Undetermined
aggregated_rows <- recuse_table %>%
  group_by(`Use of Recommendations`) %>%
  summarise(across(`2021`:`Total`, sum, na.rm = TRUE), .groups = "drop") %>%
  mutate(`Example Lead` = "Overall examples") %>%
  select(`Example Lead`, `Use of Recommendations`, everything())

# Insert aggregated rows at the top
# 2026 fix: fixed order - leads country-led, institution-led, CSO-led or other; IRRS, IRIS, IROSS, Mixed, Undetermined
recuse_table <- bind_rows(aggregated_rows, recuse_table) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels), factor(`Use of Recommendations`, levels = rec_levels))

# Ensure "Graph Data" only appears once
# recuse_table$`Example Lead` <- ifelse(duplicated(recuse_table$`Example Lead`) & recuse_table$`Example Lead` == "Graph Data", "", recuse_table$`Example Lead`)


recuse_table <- recuse_table %>% 
  mutate(`2021` = ifelse(`Use of Recommendations` == 'IROSS', '-', `2021`),
         `2022` = ifelse(`Use of Recommendations` == 'IROSS', '-', `2022`))

# Create flextable with consistent styling and colors
ar.1.2 <- flextable(recuse_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%  # Added outer border
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  bg(i = 1, bg = irrs_color, part = "body") %>%  # IRRS (2026 fix: rows now in the order IRRS, IRIS, IROSS)
  bg(i = 2, bg = iris_color, part = "body") %>%  # IRIS
  bg(i = 3, bg = iross_color, part = "body") %>%  # IROSS
  bg(i = 4, bg = mixed_color, part = "body") %>%  # Mixed
  bg(i = 5, bg = undetermined_color, part = "body") %>%  # Undetermined
  bg(i = 1, j = "Example Lead", bg = "white", part = "body") %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  merge_v(j = ~ `Example Lead`) %>%
  set_header_labels(`Example Lead` = "Example lead", `Use of Recommendations` = "Set of the Recommendations used") %>%   # 2026 fix: sentence case header
  color(i = 1:5, color = "white", part = "body") %>%  # White text for first five rows
  color(i = 4, color = "black", part = "body") %>%
  color(j = 7:8, color = "black", part = "body") %>%
  color(j = 1, color = "black", part = "body") %>%
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%
  bg(bg = "#c9daf8", j = ~ Total) %>%
  add_footer_row(
    values = paste0(
      # 2026 fix: no 2025 Annual Report reference, house wording
      notes("Examples using the Recommendations, by set of Recommendations used, example lead and year of reporting in GAIN.",
            "Mixed: the example used more than one set of the Recommendations (see Table 1.3). Undetermined: the set used could not be identified.",
            "- : not applicable (the IROSS were adopted in 2023).", note_leads, note_recs, note_review)
    ),
    colwidths = ncol(recuse_table)  # Ensure footer spans the full table width dynamically
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 1.2: Breakdown of IRRS, IRIS and IROSS implementation examples, ", span(2021)),   # 2026 fix: period shown
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )%>%  # Add caption 
  fix_border_issues()

# Display Merged Table
ar.1.2

if (bExport == 1){
  save_as_html(ar.1.2, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.1.2.html") 
}
