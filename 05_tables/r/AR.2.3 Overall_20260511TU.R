
# ============================================================================================================
# AR.2.3: Policy Use Awareness among IRRS, IRIS and IROSS Implementation Examples in [YEAR] (AR: pg. 30)
# 1 Dec 2026 (review note): Tables 2.3 and 2.4 are merged into this one table, as two blocks of rows:
#   - by set of the Recommendations used (the former Table 2.3)
#   - by main data source or tool (the former Table 2.4, same code as AR.2.4, which is no longer sourced)
# Both blocks cover the same examples (reported in the survey year, using the Recommendations), so each lead's
# Total adds up to the same number in both blocks.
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

group_roster <- group_roster %>%
  mutate(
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

# Aggregate Use of Recommendations (policy use awareness)
recuse_table <- group_roster %>%
  filter(PRO09 == 1,
         year == survey_year) %>%
  group_by(PRO14B, g_recuse, g_conled) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(
    `Stategory/policy document` = case_when(
      PRO14B == 1 ~ "Yes",
      PRO14B == 2 ~ "No",
      PRO14B == 8 ~ "No answer",
      TRUE ~ "No answer"
    ),
    `Example Lead` = case_when(
      g_conled == 1 ~ lab_country,   # 2026 fix: house labels
      g_conled == 2 ~ lab_inst,
      g_conled == 3 ~ lab_cso,
      g_conled == 8 ~ "Unknown",
      TRUE ~ ""
    ),
    ) %>% select(-PRO14B) %>% 
  pivot_wider(names_from = `Stategory/policy document`, values_from = Count, values_fill = 0) %>%
  select(`Example Lead`, `Recommendations` = g_recuse, `Yes`, `No`, `No answer`)

# Ensure year columns are numeric
recuse_table <- recuse_table %>%
  mutate(
    across(c(`Yes`, `No`, `No answer`), as.numeric),
    Total = rowSums(across(c(`Yes`, `No`, `No answer`)), na.rm = TRUE)
  ) %>% 
  arrange(`Example Lead`, factor(Recommendations, levels = c("IRRS", "IRIS", "IROSS", "Mixed", "Undetermined")))




#Overall results
recuse_table_overall <- group_roster %>%
  filter(PRO09 == 1,
         year == survey_year) %>%
  group_by(PRO14B, g_recuse) %>%
  summarise(Count = n(), .groups = "drop") %>%
  mutate(
    `Stategory/policy document` = case_when(
      PRO14B == 1 ~ "Yes",
      PRO14B == 2 ~ "No",
      PRO14B == 8 ~ "No answer",
      TRUE ~ "No answer"
    ),
    `Example Lead` = 'Overall'
  ) %>% select(-PRO14B) %>% 
  pivot_wider(names_from = `Stategory/policy document`, values_from = Count, values_fill = 0) %>%
  select(`Example Lead`, `Recommendations` = g_recuse, `Yes`, `No`, `No answer`) %>% 
  mutate(
    across(c(`Yes`, `No`, `No answer`), as.numeric),
    Total = rowSums(across(c(`Yes`, `No`, `No answer`)), na.rm = TRUE)
  ) %>% 
  arrange(`Example Lead`, factor(Recommendations, levels = c("IRRS", "IRIS", "IROSS", "Mixed", "Undetermined")))


# 2026 fix: leads in the fixed order Overall, country-led, institution-led, CSO-led or other (CSO was sorted first)
recuse_table <- rbind(recuse_table_overall, recuse_table) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels), factor(Recommendations, levels = rec_levels)) %>%
  rename(`Example lead` = `Example Lead`, `Recommendations used` = Recommendations)




# ---- Second block: by main data source or tool (former Table 2.4, AR.2.4 code unchanged) ----
src_recode23 <- function(Source) {
  ifelse(Source == 'ADMINISTRATIVE DATA', 'Administrative data',
  ifelse(Source == 'CENSUS', 'Census',
  ifelse(Source == 'SURVEY', 'Survey',
  ifelse(Source == 'DATA INTEGRATION', 'Data integration',
  ifelse(Source == 'NON-TRADITIONAL', 'Non-traditional',
  ifelse(Source %in% c('GUIDANCE/TOOLKIT', 'OTHER', 'STRATEGY', 'WORKSHOP/TRAINING'), 'Tools and Other**',
  ifelse(is.na(Source), 'Unknown', Source)))))))
}
pol23 <- function(x) case_when(x == 1 ~ "Yes", x == 2 ~ "No", x == 8 ~ "No answer", TRUE ~ "No answer")

src_base23 <- group_roster %>%
  filter(PRO09 == 1, year == survey_year) %>%
  mutate(Source = src_recode23(PRO08), Policy = pol23(PRO14B),
         `Example Lead` = case_when(g_conled == 1 ~ lab_country, g_conled == 2 ~ lab_inst, g_conled == 3 ~ lab_cso,
                                    g_conled == 8 ~ "Unknown", TRUE ~ ""))
src_sum23 <- function(df) {
  df %>% group_by(`Example Lead`, Source, Policy) %>% summarise(Count = n(), .groups = "drop") %>%
    pivot_wider(names_from = Policy, values_from = Count, values_fill = 0)
}
recuse_src23 <- bind_rows(src_sum23(src_base23 %>% mutate(`Example Lead` = "Overall")), src_sum23(src_base23))
for (v in c("Yes", "No", "No answer")) if (!v %in% names(recuse_src23)) recuse_src23[[v]] <- 0
recuse_src23 <- recuse_src23 %>%
  mutate(across(c(`Yes`, `No`, `No answer`), as.numeric),
         Total = rowSums(across(c(`Yes`, `No`, `No answer`)), na.rm = TRUE)) %>%
  arrange(factor(`Example Lead`, levels = house_lead_levels), factor(Source, levels = src_levels)) %>%
  select(`Example lead` = `Example Lead`, Breakdown = Source, `Yes`, `No`, `No answer`, Total)

# ---- Combine the two blocks under heading rows ----
lab_rec_block23 <- "By set of the Recommendations used"
lab_src_block23 <- "By main data source or tool"
rec_block23 <- recuse_table %>% rename(Breakdown = `Recommendations used`) %>% select(`Example lead`, Breakdown, `Yes`, `No`, `No answer`, Total)
# Check figures: each lead's examples add up to the same total in both blocks
stopifnot(all.equal(rec_block23 %>% group_by(`Example lead`) %>% summarise(n = sum(Total)) %>% arrange(`Example lead`),
                    recuse_src23 %>% group_by(`Example lead`) %>% summarise(n = sum(Total)) %>% arrange(`Example lead`)))
chr23 <- function(d) d %>% mutate(across(everything(), as.character))
table23 <- bind_rows(
  heading_row(chr23(rec_block23), lab_rec_block23), chr23(rec_block23),
  heading_row(chr23(rec_block23), lab_src_block23), chr23(recuse_src23)
)
head_rows23 <- which(table23$Breakdown %in% c(lab_rec_block23, lab_src_block23) & table23$`Example lead` == table23$Total)

# Create flextable with consistent styling and colors
ar.2.3 <- flextable(table23) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  set_header_labels(Breakdown = "Recommendations used or main data source or tool") %>%
  autofit() %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%  # Added outer border
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  bg(bg = "#c9daf8", j = ~ Total) %>%
  merge_v(j = ~ `Example lead`) %>%
  merge_h(i = head_rows23) %>%
  bg(bg = "#D9D9D9", i = head_rows23) %>%
  bold(i = head_rows23, part = "body") %>%
  add_footer_row(
    # 1 Dec 2026: merged with the former Table 2.4 (second block)
    values = paste0(notes("Examples reported in", paste0(survey_year), "that used the Recommendations, by whether the respondent knows the data informed a policy, strategy or programme, by example lead, and by set of the Recommendations used (first block) or main data source or tool (second block).",
                   "Both blocks cover the same examples, so each lead adds up to the same total in both.",
                   "Mixed: more than one set of the Recommendations.", note_leads, note_recs), "\n", note_tools),
    colwidths = ncol(table23)  # Ensure footer spans the full table width dynamically
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.3: Policy use awareness among IRRS, IRIS and IROSS implementation examples, by Recommendations used and by main data source, in ", survey_year),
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
ar.2.3

if (bExport == 1){
  save_as_html(ar.2.3, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.3.html") 
}
