
# ======================================================
# AR.2.2: Inclusion of National Population in Reported Census, Survey and Administrative Data Examples, in [YEAR] (Not in AR)
# ======================================================

# Step 1: Prepare the data for National Examples (g_conled == 1)
contr <- group_roster %>%
  filter(year == survey_year) %>% 
  group_by(year, PRO07, PRO08C) %>% 
  tally()


summary(group_roster$ryear)


contr <- group_roster %>%
  filter(year     == survey_year) %>% 
  filter(g_conled == 1,
         is.na(PRO08C) == TRUE,
         PRO09    == 1) %>%
  # rename(Source = PRO08) %>% 
  # mutate(
  #   Source = ifelse(Source == 'ADMINISTRATIVE DATA', 'Administrative data',
  #            ifelse(Source == 'CENSUS', 'Census',
  #            ifelse(Source == 'SURVEY', 'Survey',
  #            ifelse(Source == 'DATA INTEGRATION', 'Data integration',
  #            ifelse(Source == 'NON-TRADITIONAL', 'Non-traditional',
  #            ifelse(Source %in% c('GUIDANCE/TOOLKIT', 'OTHER', 'STRATEGY', 'WORKSHOP/TRAINING'), 'Tools and Other**',
  #            ifelse(is.na(Source), 'Unknown', Source)))))))
  # ) %>% 
  group_by(PRO08, PRO08C) %>% 
  tally()




contr <- group_roster %>%
  filter(year     == survey_year) %>% 
  group_by(PRO08, g_conled) %>% 
  tally()


# 2026 fix: house labels (AR.0.1); "populations of interest" replaced by "refugees, IDPs or stateless persons" (GAIN 2025 terms)
#Modify the population type for census ----
#If we want census to be included in the national population included
group_roster <- group_roster %>%
  mutate(PRO08C = ifelse(PRO08 == 'CENSUS', 2, PRO08C))



# 1 Dec 2026 (review note): 2025 is shown next to 2026, with a Total (PRO08C, the population covered, was first asked in GAIN 2025)
years22 <- as.character(c(survey_year - 1, survey_year))

aggregated_national <- group_roster %>%
  filter(year %in% as.numeric(years22)) %>% 
  filter(g_conled == 1) %>% 
  
  #Added line to remove unknown
  filter(PRO08 %in% c('SURVEY', 'ADMINISTRATIVE DATA', 'CENSUS')) %>% 
  
  rename(`Population type` = PRO08C) %>% 
  mutate(
    `Use of Recommendations` = case_when(
      PRO09 == 1 ~ "Using the Recommendations",
      PRO09 %in% c(2, 8) ~ "Not using the Recommendations and other*",
      TRUE ~ "Not using the Recommendations and other*"
    ),
    
    `Population type` = ifelse(is.na(`Population type`) == TRUE, 'Unknown',
             ifelse(`Population type` == 1, 'Refugees, IDPs or stateless persons only',
             ifelse(`Population type` == 2, 'National population included',
             ifelse(`Population type` == 8, "Don't know", `Population type`))))
  ) %>% 
  group_by(`Use of Recommendations`, `Population type`, ryear) %>% 
  summarise(Count = n(), .groups = "drop") %>% 
  pivot_wider(
    names_from = ryear,
    values_from = Count,
    values_fill = 0
  ) %>%
  mutate(`Example Lead` = lab_country)  



# Step 2: Prepare the data for Institutional Examples (g_conled == 2 or g_conled == 3)
aggregated_institutional <- group_roster %>%
  filter(year %in% as.numeric(years22)) %>% 
  filter(g_conled %in% c(2, 3)) %>%
  
  #Added line to remove unknown
  filter(PRO08 %in% c('SURVEY', 'ADMINISTRATIVE DATA', 'CENSUS')) %>% 
  
  rename(`Population type` = PRO08C) %>% 
  mutate(
    `Use of Recommendations` = case_when(
      PRO09 == 1 ~ "Using the Recommendations",
      PRO09 %in% c(2, 8) ~ "Not using the Recommendations and other*",
      TRUE ~ "Not using the Recommendations and other*"),
    
    `Population type` = ifelse(is.na(`Population type`) == TRUE, 'Unknown',
             ifelse(`Population type` == 1, 'Refugees, IDPs or stateless persons only',
             ifelse(`Population type` == 2, 'National population included',
             ifelse(`Population type` == 8, "Don't know", `Population type`))))
  ) %>% 
  group_by(`Use of Recommendations`, `Population type`, ryear) %>% 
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
  mutate(across(any_of(years22), ~ replace_na(.x, 0))) %>%
  select(`Example Lead`, `Use of Recommendations`, `Population type`, all_of(years22)) %>%
  mutate(Total = rowSums(across(all_of(years22)))) %>%
  arrange(
    `Example Lead`,
    `Use of Recommendations`,
    factor(`Population type`, levels = c("Refugees, IDPs or stateless persons only", "National population included", "Don't know", "Unknown"))
  )

# Define borders
solid_border <- fp_border(color = "#3b71b3", width = 2, style = "solid")  # For "Using the Recommendations" (Graph Data)
dashed_border <- fp_border(color = "#3b71b3", width = 2, style = "dashed")  # For "Not using the Recommendations and other*" (Graph Data)
default_border <- fp_border(color = "black", width = 0.5)  # Default border for lab_inst

# Step 4: Beautify and create FlexTable for Word
ar.2.2 <- flextable(aggregated_data) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%  # Light blue header
  merge_v(j = ~ `Example Lead`) %>%  
  merge_v(j = ~ `Use of Recommendations`) %>%  
  set_header_labels(`Example Lead` = "Example lead", `Use of Recommendations` = "Use of the Recommendations", `Population type` = "Population covered") %>%   # 2026 fix
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%   
  bg(bg = "#c9daf8", j = ~ Total) %>%   # 1 Dec 2026: Total column (2025 and 2026)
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
  
  # Footer details
  add_footer_row(
    # 2026 fix: no capitals ("NOT"), no stray code text (`Population type`), no Annual Report claim
    values = paste0(notes("Examples reported in", paste0(years22[1], " and ", years22[2]), "whose main data source is a census, a survey or administrative data, by whether the source covers only refugees, IDPs or stateless persons or also the national population.",
                          "Censuses are counted as including the national population.", note_inst_incl_cso, note_year,
                          paste0("The question on the population covered was first asked in GAIN ", years22[1], ".")) , "\n", note_other),
    colwidths = ncol(aggregated_data)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.2: Inclusion of national population in reported census, survey and administrative data examples, ", span(survey_year - 1)),   # 1 Dec 2026: 2025 added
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
print(ar.2.2)



if (bExport == 1){
  save_as_html(ar.2.2, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.2.html") 
}