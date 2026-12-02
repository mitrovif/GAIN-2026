
# ============================================================================================================
# AR.2.5: Components of IRRS, IRIS and IROSS Recommendations Most Frequently Used by Example Lead in [YEAR] (AR: pg. 28)
# ============================================================================================================

# Step 1: Load the dataset
file_path <- file.path(working_dir, "analysis_ready_repeat_PRO11_PRO12.xlsx")
repeat_data <- read.xlsx(file_path)  
# 2026 fix: the repeat file now holds 2025 and 2026; the 2025 table used one year only, so keep the survey year
repeat_data <- repeat_data %>% filter(year == survey_year)

# Step 2: Rename `_recommendation` to `recommendation` and clean values
ls(repeat_data)

contr <- repeat_data %>% 
  group_by(`_recommendation`, recommendations) %>% 
  tally()

repeat_data <- repeat_data %>%
  rename(recommendation = `_recommendation`) %>%
  mutate(recommendation = as.character(recommendation)) %>%
  mutate(recommendation = na_if(trimws(recommendation), ""))

contr <- repeat_data %>% 
  group_by(recommendation) %>% 
  tally()

# Convert all PRO12 columns to numeric before pivoting
pro12_columns <- grep("^PRO12[A-ZX]", names(repeat_data), value = TRUE)
repeat_data <- repeat_data %>%
  mutate(across(all_of(pro12_columns), ~ as.numeric(.)))

# Step 3: Convert to long format, classify categories, and aggregate
processed_data <- repeat_data %>%
  pivot_longer(
    cols = all_of(pro12_columns),
    names_to = "Category_Variable",
    values_to = "Value"
  ) %>%
  
  filter(Value == 1) %>%
  
  mutate(
    Category = case_when(
      Category_Variable == "PRO12A" ~ "Statistical framework/population group",
      Category_Variable == "PRO12B" ~ "Recommendations on data sources",
      Category_Variable == "PRO12C" ~ "Coordination",
      Category_Variable == "PRO12D" ~ "Data sharing",
      Category_Variable == "PRO12E" ~ "Analysis",
      Category_Variable == "PRO12F" ~ "Indicator selection",
      Category_Variable == "PRO12G" ~ "Data integration",
      Category_Variable == "PRO12H" ~ "Dissemination",
      Category_Variable == "PRO12I" ~ "Institutional or sectoral strategy",
      Category_Variable == "PRO12X" ~ "Other",
      Category_Variable == "PRO12Z" ~ "Don't know",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Category)) %>%
  # 2026 fix: rows in questionnaire order, then Other and Don't know
  mutate(Category = factor(Category, levels = c("Statistical framework/population group", "Recommendations on data sources", "Coordination",
                                                "Data sharing", "Analysis", "Indicator selection", "Data integration", "Dissemination",
                                                "Institutional or sectoral strategy", "Other", "Don't know")))

# Summarize Counts by Category and Recommendation
summarize_table <- function(data, g_conled_value) {
  data %>%
    filter(g_conled %in% g_conled_value) %>%
    count(Category, recommendation) %>%
    pivot_wider(names_from = recommendation, values_from = n, values_fill = 0)  
}


contr <- processed_data %>% 
  group_by(g_conled, recommendation) %>% 
  tally()

# Create separate tables for Nationally and Institutionally Led data
nationally_led_data <- summarize_table(processed_data, 1) %>%
  mutate(
    Total = rowSums(
      across(any_of(c("IRIS", "IRRS", "IROSS"))),
      na.rm = TRUE
    )
  ) %>% select(Category, any_of(c("IRRS", "IRIS", "IROSS")), Total) %>%
  mutate(
    IRIS  = if (!"IRIS"  %in% names(.)) 0 else IRIS,
    IRRS  = if (!"IRRS"  %in% names(.)) 0 else IRRS,
    IROSS = if (!"IROSS" %in% names(.)) 0 else IROSS
  ) %>%
  select(Category, IRRS, IRIS, IROSS, Total)   # 2026 fix: column order IRRS, IRIS, IROSS


# 2026 fix: CSO-led or other examples (new lead in 2026) counted with institution-led, as in Tables 1.1 and 2.1
institutionally_led_data <- summarize_table(processed_data, c(2, 3)) %>%
  mutate(
    Total = rowSums(
      across(any_of(c("IRIS", "IRRS", "IROSS"))),
      na.rm = TRUE
    )
  )%>% select(Category, any_of(c("IRRS", "IRIS", "IROSS")), Total) %>%
  mutate(
    IRIS  = if (!"IRIS"  %in% names(.)) 0 else IRIS,
    IRRS  = if (!"IRRS"  %in% names(.)) 0 else IRRS,
    IROSS = if (!"IROSS" %in% names(.)) 0 else IROSS
  ) %>%
  select(Category, IRRS, IRIS, IROSS, Total)   # 2026 fix: column order IRRS, IRIS, IROSS

# EGRISS Color Scheme
primary_color <- "#4cc3c9"
secondary_color <- "#3b71b3"
accent_color <- "#072d62"
highlight_red <- "#D73027"  # Correct EGRISS red for highlighting
background_color <- "#f0f8ff"

# EGRISS Color Scheme
primary_color <- "#4cc3c9"
secondary_color <- "#3b71b3"
accent_color <- "#072d62"
highlight_red <- "#D73027"  # Correct EGRISS red for highlighting
background_color <- "#f0f8ff"

# Step 4: Merge Nationally and Institutionally Led Data
merged_table <- nationally_led_data %>%
  full_join(institutionally_led_data, by = "Category", suffix = c("_National", "_Institutional")) %>%
  arrange(Category) %>% mutate(Category = as.character(Category)) %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

highlight_row <- which(merged_table$Category == "Statistical framework/population group")

# Create FlexTable with Enhanced Formatting
ar.2.5 <- flextable(merged_table) %>%
  add_header_row(values = c("", lab_country, lab_inst),   # 2026 fix: house labels
                 colwidths = c(1, 4, 4)) %>%
  set_header_labels(
    Category = "Component of the Recommendations used",
    IRRS_National = "IRRS",
    IRIS_National = "IRIS",
    IROSS_National = "IROSS",
    IRRS_Institutional = "IRRS",
    IRIS_Institutional = "IRIS",
    IROSS_Institutional = "IROSS"
  ) %>%
  bg(i = 1:2, part = "header", bg = primary_color) %>%
  color(i = 1:2, part = "header", color = "black") %>%
  bold(i = 1:2, part = "header") %>%
  border(i = 1, part = "header", border.bottom = fp_border(color = "black", width = 2)) %>%
  
  # Default Outer Border for Entire Table
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  fix_border_issues() %>%
  
  # Inner Borders for Entire Table
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 0.5)) %>%
  
  # Highlight total columns
  bg(bg = "#c9daf8", j = ~ Total_National) %>%   # Highlight the Total column
  bg(bg = "#c9daf8", j = ~ Total_Institutional) %>%   # Highlight the Total column
  
  # Rename total columns
  set_header_labels(
    Category = "Component of the Recommendations used",
    Total_National = "Total",
    Total_Institutional = "Total"
  ) %>%
  
  # Red Outer Border for "Statistical framework/population group"
  border(i = highlight_row, j = 1,
         border.left = fp_border(color = highlight_red, width = 2)) %>%
  border(i = highlight_row, j = ncol(merged_table),
         border.right = fp_border(color = highlight_red, width = 2)) %>%
  border(i = highlight_row,
         border.top = fp_border(color = highlight_red, width = 2),
         border.bottom = fp_border(color = highlight_red, width = 2)) %>%
  
  # Define text size
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>% 
  
  # AutoFit for Optimal Sizing
  set_table_properties(width = 0.5, layout = "autofit") %>%
  
  # Improved User-Friendly Footnote
  add_footer_row(
    # 2026 fix: no 2025 Annual Report page reference, house wording
    values = notes("Components of the Recommendations used in examples reported in", paste0(survey_year, ","), "by example lead and set of Recommendations.",
                   "Counts are mentions: an example can use several components of several sets of the Recommendations.", note_inst_incl_cso, note_recs)
    ,
    colwidths = ncol(merged_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  
  # Updated Caption
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.6: Components of IRRS, IRIS and IROSS most frequently used by example lead in ", survey_year),   # 2026 fix: now 2026 only, as the title says
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )%>%
  fix_border_issues()

# Display the Final Table
print(ar.2.5)


if (bExport == 1){
  save_as_html(ar.2.5, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.6.html") 
}