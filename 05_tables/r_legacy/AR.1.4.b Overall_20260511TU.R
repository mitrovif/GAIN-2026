
# ======================================================
# AR.1.4.b: Overview of Main Data Source and Tools in Reported Examples, [YEAR] (Not in AR)
# ======================================================

# Step 1: Prepare the data for National Examples (g_conled == 1)
contr <- group_roster %>%
  filter(year == survey_year) %>% 
  group_by(year, PRO08) %>% 
  tally()


summary(group_roster$ryear)

contr <- group_roster %>% 
  filter(year == survey_year, 
         g_conled == 1, 
         PRO09 %in% c(2,8),
         PRO08 == 'CENSUS')


aggregated_national <- group_roster %>%
  filter(year == survey_year) %>% 
  filter(g_conled == 1) %>% 
  rename(Source = PRO08) %>% 
  mutate(
    `Use of Recommendations` = case_when(
      PRO09 == 1 ~ "Using the Recommendations",
      PRO09 %in% c(2, 8) ~ "Not using the Recommendations and other*",
      TRUE ~ "Not using the Recommendations and other*"
    ),
    Source = ifelse(Source == 'ADMINISTRATIVE DATA', 'Administrative data',
             ifelse(Source == 'CENSUS', 'Census',
             ifelse(Source == 'SURVEY', 'Survey',
             ifelse(Source == 'DATA INTEGRATION', 'Data integration',
             # 2026 fix: typo 'ON-TRADITIONAL' sent country-led non-traditional main sources to Tools and Other (institution-led code was right)
             ifelse(Source == 'NON-TRADITIONAL', 'Non-traditional',
             ifelse(Source %in% c('GUIDANCE/TOOLKIT', 'OTHER', 'STRATEGY', 'WORKSHOP/TRAINING'), 'Tools and Other**',
             ifelse(is.na(Source), 'Unknown', Source)))))))
    
  ) %>% 
  group_by(`Use of Recommendations`, Source, ryear) %>% 
  summarise(Count = n(), .groups = "drop") %>% 
  pivot_wider(
    names_from = ryear,
    values_from = Count,
    values_fill = 0
  ) %>%
  mutate(`Example Lead` = lab_country)  


# Step 2: Prepare the data for Institutional Examples (g_conled == 2 or g_conled == 3)
aggregated_institutional <- group_roster %>%
  filter(year == survey_year) %>% 
  filter(g_conled %in% c(2, 3)) %>%  
  rename(Source = PRO08) %>% 
  mutate(
    `Use of Recommendations` = case_when(
      PRO09 == 1 ~ "Using the Recommendations",
      PRO09 %in% c(2, 8) ~ "Not using the Recommendations and other*",
      TRUE ~ "Not using the Recommendations and other*"),
      
      Source = ifelse(Source == 'ADMINISTRATIVE DATA', 'Administrative data',
               ifelse(Source == 'CENSUS', 'Census',
               ifelse(Source == 'SURVEY', 'Survey',
               ifelse(Source == 'DATA INTEGRATION', 'Data integration',
               ifelse(Source == 'NON-TRADITIONAL', 'Non-traditional',
               ifelse(Source %in% c('GUIDANCE/TOOLKIT', 'OTHER', 'STRATEGY', 'WORKSHOP/TRAINING'), 'Tools and Other**',
               ifelse(is.na(Source), 'Unknown', Source)))))))
  ) %>% 
  group_by(`Use of Recommendations`, Source, ryear) %>% 
  summarise(Count = n(), .groups = "drop") %>% 
  pivot_wider(
    names_from = ryear,
    values_from = Count,
    values_fill = 0
  ) %>%
  mutate(`Example Lead` = lab_inst)  



# Step 3: Combine both datasets
aggregated_data <- bind_rows(aggregated_national, aggregated_institutional) %>%
  mutate(
    `Use of Recommendations` = factor(
      `Use of Recommendations`,
      levels = c("Using the Recommendations", "Not using the Recommendations and other*")
    )
  ) %>%
  select(`Example Lead`, `Use of Recommendations`, Source, all_of(as.character(survey_year))) %>%
  arrange(
    `Example Lead`,
    `Use of Recommendations`,
    factor(Source, levels = src_levels)
  )

# 2026 fix: Total rows in the house style (as Tables 1.3 and 2.1): one per lead and use of the Recommendations, then an overall total
yr_col <- as.character(survey_year)
aggregated_data <- aggregated_data %>% mutate(`Use of Recommendations` = as.character(`Use of Recommendations`))
sub_tot <- aggregated_data %>%
  group_by(`Example Lead`, `Use of Recommendations`) %>%
  summarise(!!yr_col := sum(.data[[yr_col]], na.rm = TRUE), .groups = "drop") %>%
  mutate(Source = "Total")
grand_tot <- tibble(`Example Lead` = "Total", `Use of Recommendations` = "All examples", Source = "Total",
                    !!yr_col := sum(aggregated_data[[yr_col]], na.rm = TRUE))
aggregated_data <- bind_rows(aggregated_data, sub_tot) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels),
          factor(`Use of Recommendations`, levels = c("Using the Recommendations", "Not using the Recommendations and other*")),
          factor(Source, levels = c(src_levels, "Total"))) %>%
  bind_rows(grand_tot) %>%
  select(`Example Lead`, `Use of Recommendations`, Source, all_of(yr_col))

# Define borders
solid_border <- fp_border(color = "#3b71b3", width = 2, style = "solid")  # For "Using the Recommendations" (Graph Data)
dashed_border <- fp_border(color = "#3b71b3", width = 2, style = "dashed")  # For "Not using the Recommendations and other*" (Graph Data)
default_border <- fp_border(color = "black", width = 0.5)  # Default border for lab_inst

# Step 4: Beautify and create FlexTable for Word
ar.1.4.b <- flextable(aggregated_data) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%  # Light blue header
  merge_v(j = ~ `Example Lead`) %>%  
  merge_v(j = ~ `Use of Recommendations`) %>%  
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%   
  # bg(bg = "#c9daf8", j = ~ Total) %>%   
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
  bg(i = ~ Source == "Total", bg = "#3B71B3") %>%                      # 2026 fix: Total rows as in Table 1.3
  color(i = ~ Source == "Total", color = "white", part = "body") %>%
  set_header_labels(`Example Lead` = "Example lead", `Use of Recommendations` = "Use of the Recommendations", Source = "Main data source or tool") %>%
  
  # Footer details
  add_footer_row(
    values = paste0(
      # 2026 fix: no capitals ("NOT"), no Annual Report claim; the table covers country-led and institution-led examples
      notes("Main data source or tool of each example reported in", paste0(survey_year, ","), "by example lead and use of the Recommendations. Each example is counted once.",
            note_inst_incl_cso), "\n", note_other, "\n", note_tools
    ),
    colwidths = ncol(aggregated_data)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 1.4.b: Overview of main data source and tools in reported examples in ", survey_year),   # 2026 fix: 2026 only, house title form
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  ) %>%
  fix_border_issues()

# Display Updated Table
print(ar.1.4.b)


if (bExport == 1){
  save_as_html(ar.1.4.b, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.1.4.b.html") 
}