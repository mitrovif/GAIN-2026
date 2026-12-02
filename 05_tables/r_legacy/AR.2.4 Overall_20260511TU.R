
# ============================================================================================================
# AR.2.4: Breakdown of Policy Use Awareness by Main Data Source in [YEAR] (Not in AR) 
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
  filter(year == survey_year) %>% 
  group_by(PRO09, PRO14B, g_recuse) %>% 
  tally()

contr <- group_roster %>%
  filter(year == survey_year) %>% 
  group_by(PRO14B) %>% 
  tally()


contr <- group_roster %>%
  filter(year == survey_year) %>% 
  group_by(PRO14C) %>% 
  tally()


# Aggregate Use of Recommendations (policy use awareness by data source)
recuse_table <- group_roster %>%
  filter(PRO09 == 1,
         year == survey_year) %>%
  rename(Source = PRO08,
         `Stategory/policy document` = PRO14B,
         `Example Lead` = g_conled) %>% 
  mutate(Source = ifelse(Source == 'ADMINISTRATIVE DATA', 'Administrative data',
                  ifelse(Source == 'CENSUS', 'Census',
                  ifelse(Source == 'SURVEY', 'Survey',
                  ifelse(Source == 'DATA INTEGRATION', 'Data integration',
                  ifelse(Source == 'NON-TRADITIONAL', 'Non-traditional',
                  ifelse(Source %in% c('GUIDANCE/TOOLKIT', 'OTHER', 'STRATEGY', 'WORKSHOP/TRAINING'), 'Tools and Other**',
                  ifelse(is.na(Source), 'Unknown', Source)))))))) %>% 
  group_by(`Stategory/policy document`, Source, `Example Lead`) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(
    `Stategory/policy document` = case_when(
      `Stategory/policy document` == 1 ~ "Yes",
      `Stategory/policy document` == 2 ~ "No",
      `Stategory/policy document` == 8 ~ "No answer",
      TRUE ~ "No answer"
    ),
    `Example Lead` = case_when(
      `Example Lead` == 1 ~ lab_country,
      `Example Lead` == 2 ~ lab_inst,
      `Example Lead` == 3 ~ lab_cso,
      `Example Lead` == 8 ~ "Unknown",
      TRUE ~ ""
    )
  ) %>%  
  pivot_wider(names_from = `Stategory/policy document`, values_from = Count, values_fill = 0) %>% 
  select(`Example Lead`,`Source`, `Yes`, `No`, `No answer`)


# Ensure year columns are numeric
recuse_table <- recuse_table %>%
  mutate(
    across(c(`Yes`, `No`, `No answer`), as.numeric),
    Total = rowSums(across(c(`Yes`, `No`, `No answer`)), na.rm = TRUE)
  ) %>% 
  arrange(`Example Lead`, factor(Source, levels = src_levels))




#Overall results
recuse_table_overall <- group_roster %>%
  filter(PRO09 == 1,
         year == survey_year) %>%
  rename(Source = PRO08,
         `Stategory/policy document` = PRO14B) %>% 
  mutate(Source = ifelse(Source == 'ADMINISTRATIVE DATA', 'Administrative data',
                  ifelse(Source == 'CENSUS', 'Census',
                  ifelse(Source == 'SURVEY', 'Survey',
                  ifelse(Source == 'DATA INTEGRATION', 'Data integration',
                  ifelse(Source == 'NON-TRADITIONAL', 'Non-traditional',
                  ifelse(Source %in% c('GUIDANCE/TOOLKIT','OTHER', 'STRATEGY', 'WORKSHOP/TRAINING'), 'Tools and Other**',
                  ifelse(is.na(Source), 'Unknown', Source)))))))) %>% 
  group_by(`Stategory/policy document`, Source) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(
    `Stategory/policy document` = case_when(
      `Stategory/policy document` == 1 ~ "Yes",
      `Stategory/policy document` == 2 ~ "No",
      `Stategory/policy document` == 8 ~ "No answer",
      TRUE ~ "No answer"
    ),
    `Example Lead` = 'Overall') %>% 
  pivot_wider(names_from = `Stategory/policy document`, values_from = Count, values_fill = 0) %>% 
  select(`Example Lead`,`Source`, `Yes`, `No`, `No answer`) %>% 
  mutate(
    across(c(`Yes`, `No`, `No answer`), as.numeric),
    Total = rowSums(across(c(`Yes`, `No`, `No answer`)), na.rm = TRUE)
  ) %>% 
  arrange(`Example Lead`, factor(Source, levels = src_levels))



# 2026 fix: leads in the fixed order (CSO-led last) and sources in the order of Table 1.4 (survey, census, administrative data, ...)
recuse_table <- rbind(recuse_table_overall, recuse_table) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels), factor(Source, levels = src_levels)) %>%
  rename(`Example lead` = `Example Lead`, `Main data source or tool` = Source)



# Create flextable with consistent styling and colors
ar.2.4 <- flextable(recuse_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%  # Added outer border
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  # bg(i = 1, bg = iris_color, part = "body") %>%  # IRIS
  # bg(i = 2, bg = irrs_color, part = "body") %>%  # IRRS
  # bg(i = 3, bg = iross_color, part = "body") %>%  # IROSS
  # bg(i = 4, bg = mixed_color, part = "body") %>%  # Mixed
  # bg(i = 5, bg = undetermined_color, part = "body") %>%  # Undetermined
  # bg(i = 1, j = "Example Lead", bg = "white", part = "body") %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  merge_v(j = ~ `Example lead`) %>%
  # color(i = 1:5, color = "white", part = "body") %>%  # White text for first five rows
  color(i = 4, color = "black", part = "body") %>%
  # color(j = 7:8, color = "black", part = "body") %>%
  # bg(bg = "#f4cccc", j = as.character(survey_year)) %>%
  bg(bg = "#c9daf8", j = ~ Total) %>%
  add_footer_row(
    # 2026 fix: no capitals ("NOT"), no Annual Report claim, house wording
    values = paste0(notes("Examples reported in", paste0(survey_year), "that used the Recommendations, by whether the respondent knows the data informed a policy, strategy or programme, example lead and main data source or tool.",
                          note_leads), "\n", note_tools)
    ,
    colwidths = ncol(recuse_table)  # Ensure footer spans the full table width dynamically
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.4: Breakdown of policy use awareness among IRRS, IRIS and IROSS implementation examples by main data source in ", survey_year),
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
ar.2.4

# Version 2 review V3 (Filip, 1 Dec 2026): Tables 2.3 and 2.4 in one Table 2.3, a block by Recommendations used and a
# block by main data source or tool, with the example leads as column groups. Table 2.4 is no longer exported.
v3_long <- bind_rows(
  rt23_long %>% rename(Label = `Recommendations used`) %>% mutate(block = "By Recommendations used"),
  recuse_table %>% rename(Label = `Main data source or tool`) %>% mutate(block = "By main data source or tool")) %>%
  rename(`Don't know or no response` = `No answer`) %>% mutate(Label = as.character(Label))
names(v3_long)[names(v3_long) == "Label"] <- "Recommendations used or main data source or tool"
ar.2.3 <- lead_wide_ft(v3_long, "Recommendations used or main data source or tool", c("Yes", "No", "Don't know or no response"),
  paste0("Table 2.3: Policy use awareness among IRRS, IRIS and IROSS implementation examples, by Recommendations used and by main data source or tool, ", survey_year),
  paste0(notes("Examples reported in", paste0(survey_year), "that used the Recommendations, by whether the respondent knows the data informed a policy, strategy or programme, example lead, set of the Recommendations used (first block) and main data source or tool (second block); each block counts every example once.",
               "Replaces Legacy Tables 2.3 and 2.4.", note_leads), "\n", note_tools),
  tot_vals = "Total")
if (bExport == 1){
  save_as_html(ar.2.3, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.3.html")
}
