
# ======================================================
# AR.1.4.a: Overview of All Data Sources and Tools in Reported Examples in [YEAR] (Figure 5, pg. 28 in New Version of AR)
# ======================================================
# Legacy version, 1 Dec 2026 (Filip, side-by-side proposal 1): Table 1.4.b (main data source, 2026 only) is merged into this table as the column
# "Main source, 2026", aligned to the same lead x use of the Recommendations x source rows, with Total rows
# for that column (as in the old 1.4.b). The old AR.1.4.b script is removed; its logic is in Step 3b below.

# 2026 fix: sentence-case labels from AR.0.1 (lab_country, lab_inst, src_levels), footnote and title below
# Step 1: Prepare the data for National Examples (g_conled == 1)
contr <- group_roster %>%
  group_by(year, across(starts_with("PRO08."))) %>% 
  tally()

contr <- group_roster %>%
  group_by("PRO08.A", ryear, year, g_conled) %>% 
  tally()

summary(group_roster$ryear)

aggregated_national <- group_roster %>%
  filter(g_conled == 1) %>%  
  mutate(across(starts_with("PRO08B."), as.numeric)) %>%  
  pivot_longer(
    cols = starts_with("PRO08B."),
    names_to = "Source_Variable",
    values_to = "Value"
  ) %>% 
  filter(Value == 1) %>% 
  mutate(
    Source = case_when(
      grepl("PRO08B.A", Source_Variable) ~ "Survey",
      grepl("PRO08B.B", Source_Variable) ~ "Administrative data",
      grepl("PRO08B.C", Source_Variable) ~ "Census",
      grepl("PRO08B.D", Source_Variable) ~ "Data integration",
      grepl("PRO08B.E", Source_Variable) ~ "Non-traditional",
      grepl("PRO08B.F|PRO08B.G|PRO08B.H|PRO08B.X", Source_Variable) ~ "Tools and Other**",
      TRUE ~ "Unknown"
    ),
    `Use of Recommendations` = case_when(
      PRO09 == 1 ~ "Using the Recommendations",
      PRO09 %in% c(2, 8) ~ "Not using the Recommendations and other*",
      TRUE ~ "Not using the Recommendations and other*"
    )
  ) %>% 
  group_by(`Use of Recommendations`, Source, ryear) %>% 
  summarise(Count = n(), .groups = "drop") %>% 
  pivot_wider(
    names_from = ryear,
    values_from = Count,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(select(., `2021`, `2022`, `2023`, `2024`, `2025`, `2026`), na.rm = TRUE)) %>%
  mutate(`Example Lead` = lab_country)  

# Step 2: Prepare the data for Institutional Examples (g_conled == 2 or g_conled == 3)
aggregated_institutional <- group_roster %>%
  filter(g_conled %in% c(2, 3)) %>%  
  mutate(across(starts_with("PRO08B."), as.integer)) %>%  
  pivot_longer(
    cols = starts_with("PRO08B."),
    names_to = "Source_Variable",
    values_to = "Value"
  ) %>% 
  filter(Value == 1) %>% 
  mutate(
    Source = case_when(
      grepl("PRO08B.A", Source_Variable) ~ "Survey",
      grepl("PRO08B.B", Source_Variable) ~ "Administrative data",
      grepl("PRO08B.C", Source_Variable) ~ "Census",
      grepl("PRO08B.D", Source_Variable) ~ "Data integration",
      grepl("PRO08B.E", Source_Variable) ~ "Non-traditional",
      grepl("PRO08B.F|PRO08B.G|PRO08B.H|PRO08B.X", Source_Variable) ~ "Tools and Other**",
      TRUE ~ "Unknown"
    ),
    `Use of Recommendations` = case_when(
      PRO09 == 1 ~ "Using the Recommendations",
      PRO09 %in% c(2, 8) ~ "Not using the Recommendations and other*",
      TRUE ~ "Not using the Recommendations and other*"
    )
  ) %>% 
  group_by(`Use of Recommendations`, Source, ryear) %>% 
  summarise(Count = n(), .groups = "drop") %>% 
  pivot_wider(
    names_from = ryear,
    values_from = Count,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(select(., `2021`, `2022`, `2023`, `2024`, `2025`, `2026`), na.rm = TRUE)) %>%
  mutate(`Example Lead` = lab_inst)  

# Step 3: Combine both datasets
aggregated_data <- bind_rows(aggregated_national, aggregated_institutional) %>%
  mutate(
    `Use of Recommendations` = factor(
      `Use of Recommendations`,
      levels = c("Using the Recommendations", "Not using the Recommendations and other*")
    )
  ) %>%
  select(`Example Lead`, `Use of Recommendations`, Source, `2021`, `2022`, `2023`, `2024`, `2025`, `2026`, Total) %>%
  arrange(
    `Example Lead`,
    `Use of Recommendations`,
    factor(Source, levels = src_levels)
  )

# Step 3b (1 Dec 2026, was Table 1.4.b): main data source or tool (PRO08, one answer) of each example reported in survey_year
main_col14 <- paste0("Main source, ", survey_year)
main14 <- group_roster %>%
  filter(year == survey_year, g_conled %in% c(1, 2, 3)) %>%
  mutate(
    `Example Lead` = ifelse(g_conled == 1, lab_country, lab_inst),   # institution-led includes CSO-led or other, as in 1.4.a
    `Use of Recommendations` = ifelse(PRO09 %in% 1, "Using the Recommendations", "Not using the Recommendations and other*"),
    Source = case_when(
      PRO08 == "ADMINISTRATIVE DATA" ~ "Administrative data",
      PRO08 == "CENSUS"              ~ "Census",
      PRO08 == "SURVEY"              ~ "Survey",
      PRO08 == "DATA INTEGRATION"    ~ "Data integration",
      PRO08 == "NON-TRADITIONAL"     ~ "Non-traditional",
      PRO08 %in% c("GUIDANCE/TOOLKIT", "OTHER", "STRATEGY", "WORKSHOP/TRAINING") ~ "Tools and Other**",
      is.na(PRO08)                   ~ "Unknown",
      TRUE                           ~ PRO08
    )
  ) %>%
  count(`Example Lead`, `Use of Recommendations`, Source, name = main_col14)

# Align to the rows of 1.4.a (a source missing on one side counts 0), then Total rows for the main-source column
yr_cols14 <- as.character(2021:survey_year)
aggregated_data <- aggregated_data %>%
  mutate(`Use of Recommendations` = as.character(`Use of Recommendations`)) %>%
  full_join(main14, by = c("Example Lead", "Use of Recommendations", "Source")) %>%
  mutate(across(all_of(c(yr_cols14, "Total", main_col14)), ~ as.integer(coalesce(as.numeric(.x), 0))))
sub_tot14 <- aggregated_data %>%
  group_by(`Example Lead`, `Use of Recommendations`) %>%
  summarise(!!main_col14 := sum(.data[[main_col14]]), .groups = "drop") %>%
  mutate(Source = "Total")
grand_tot14 <- tibble(`Example Lead` = "Total", `Use of Recommendations` = "All examples", Source = "Total",
                      !!main_col14 := sum(aggregated_data[[main_col14]]))
aggregated_data <- bind_rows(aggregated_data, sub_tot14) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels),
          factor(`Use of Recommendations`, levels = c("Using the Recommendations", "Not using the Recommendations and other*")),
          factor(Source, levels = c(src_levels, "Total"))) %>%
  bind_rows(grand_tot14) %>%
  select(`Example Lead`, `Use of Recommendations`, Source, all_of(yr_cols14), Total, all_of(main_col14))
total_rows14 <- which(aggregated_data$Source == "Total")

# Define borders
solid_border <- fp_border(color = "#3b71b3", width = 2, style = "solid")  # For "Using the Recommendations" (Graph Data)
dashed_border <- fp_border(color = "#3b71b3", width = 2, style = "dashed")  # For "Not using the Recommendations and other*" (Graph Data)
default_border <- fp_border(color = "black", width = 0.5)  # Default border for lab_inst

# Step 4: Beautify and create FlexTable for Word
ar.1.4.a <- flextable(aggregated_data) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%  # Light blue header
  merge_v(j = ~ `Example Lead`) %>%  
  merge_v(j = ~ `Use of Recommendations`) %>%  
  set_header_labels(`Example Lead` = "Example lead", `Use of Recommendations` = "Use of the Recommendations") %>%   # 2026 fix: sentence case
  colformat_int(na_str = "", big.mark = "") %>%   # Total rows: the all-sources columns are left blank (several answers per example)
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%   
  bg(bg = "#c9daf8", j = ~ Total) %>%   
  bg(bg = "#fbeeee", j = main_col14) %>%   # Legacy, 1 Dec 2026 (Filip): main-source column in a lighter pink   
  border_outer(border = fp_border(color = "black", width = 2)) %>%  # Outer border
  border_inner_h(border = fp_border(color = "gray", width = 0.5)) %>%  # Inner borders
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>% 
  
  # **AutoFit for Better Readability**
  autofit() %>%
  
  # Apply colored borders for Graph DatCountry-Led Examples
  border(i = which(aggregated_data$`Example Lead` == lab_country & 
                     aggregated_data$`Use of Recommendations` == "Using the Recommendations"), 
         border.top = solid_border) %>%
  border(i = which(aggregated_data$`Example Lead` == lab_country & 
                     aggregated_data$`Use of Recommendations` == "Using the Recommendations"), 
         border.bottom = solid_border) %>%
  border(i = which(aggregated_data$`Example Lead` == lab_country & 
                     aggregated_data$`Use of Recommendations` == "Not using the Recommendations and other*"), 
         border.top = dashed_border) %>%
  border(i = which(aggregated_data$`Example Lead` == lab_country & 
                     aggregated_data$`Use of Recommendations` == "Not using the Recommendations and other*"), 
         border.bottom = dashed_border) %>%
  
  # Reset to default borders for Overall Institution Examples
  border(i = which(aggregated_data$`Example Lead` == lab_inst), 
         border.top = fp_border(color = "gray", width = 0.5)) %>%
  border(i = which(aggregated_data$`Example Lead` == lab_inst), 
         border.bottom = fp_border(color = "gray", width = 0.5)) %>%
  
  border_outer(border = fp_border(color = "black", width = 2)) %>%  # Outer border
  bg(i = total_rows14, bg = "#3B71B3") %>%                      # Total rows as in the old Table 1.4.b and Table 1.3
  color(i = total_rows14, color = "white", part = "body") %>%
  border(j = main_col14, border.left = fp_border(color = "black", width = 1.5), part = "all") %>%
  
  # Footer details
  add_footer_row(
    values = paste0(
      # 2026 fix: no 2025 Annual Report figure/page reference, house wording
      # 1 Dec 2026: the main-source column (was Table 1.4.b) is explained here
      notes("All data sources and tools reported in country-led and institution-led examples, by use of the Recommendations and year of reporting in GAIN.",
            "Columns 2021 to", paste0(survey_year, " and Total: all data sources and tools, a multiple-choice question, so an example can be counted in more than one row."),
            paste0(main_col14, ": the main data source or tool of each example reported in ", survey_year, ", a single answer, so each example is counted once;"),
            "the Total rows count examples and are given for this column only.",
            note_inst_incl_cso), "\n", note_other, "\n", note_tools
    ),
    colwidths = ncol(aggregated_data)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 1.4: Overview of all data sources and tools in reported examples, ", span(2021), ", and of the main data source or tool in ", survey_year),   # 1 Dec 2026: with the main source (was 1.4.b)
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )%>%
  fix_border_issues()

# Display Updated Table
print(ar.1.4.a)


if (bExport == 1){
  save_as_html(ar.1.4.a, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.1.4.a.html") 
}