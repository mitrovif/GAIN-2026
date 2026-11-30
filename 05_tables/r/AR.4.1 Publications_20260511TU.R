
# ============================================================================================================
# AR.4.1: Overview of Respondents Facing Challenges and Types of Challenges Identified
# ============================================================================================================

# Load required libraries
library(flextable)
library(dplyr)
library(tidyr)
library(officer)

# Custom Colors
header_color <- "#4cc3c9"
gray_highlight <- "#D9D9D9"
border_style <- fp_border(color = "black", width = 1)

# Load dataset
main_roster_file <- file.path(working_dir, "analysis_ready_main_roster.xlsx")
main_roster <- read.xlsx(main_roster_file)

# Step 1: Ensure ACT04 Variables are Uniform in Type
main_roster <- main_roster %>%
  mutate(across(matches("^ACT04"), as.character))

contr <- main_roster %>%
  group_by(year, across(starts_with("ACT04"))) %>%
  tally()


if (bExport == 1){
  write.xlsx(contr, 'test.xlsx')
}

# Step 2: Process ACT03 Responses (Yes/No/Don't Know)
seen_egriss <- main_roster %>%
  filter(year %in% c(2024, 2025, 2026)) %>%
  select(year, ACT03) %>%
  mutate(Response = case_when(
    ACT03 %in% c("2", "NO") ~ "No publications seen or received",
    ACT03 %in% c("1", "YES") ~ "Publications seen or received",
    ACT03 %in% c("9", "NO RESPONSE", "8", "DON'T KNOW") ~ "No response or don't know",
    is.na(ACT03) ~ "No response or don't know",
    TRUE ~ as.character(ACT03)
  )) %>%
  group_by(Response, year) %>%
  summarize(Count = n(), .groups = 'drop') %>%
  complete(Response = c("Publications seen or received", "No publications seen or received", "No response or don't know"),
           year = c(2024, 2025, 2026), fill = list(Count = 0)) %>%
  pivot_wider(names_from = year, values_from = Count) %>%
  # 2026 fix: fixed row order (was sorted by the 2026 count)
  arrange(factor(Response, levels = c("Publications seen or received", "No publications seen or received", "No response or don't know"))) %>%
  rowwise() %>%
  mutate(Total = sum(c_across(c(`2024`, `2025`, `2026`)), na.rm = TRUE)) %>%
  ungroup()

# Step 3: Process ACT04 Variables with Combined Logic for `.1` Versions
# 2026 fix: labels in sentence case with the questionnaire wording; ACT04.I and ACT04.J are options new in 2026
# (were shown as raw codes)
publication_labels <- c(
  "ACT04.A" = "IRRS", "ACT04.A.1" = "IRRS",
  "ACT04.B" = "IRIS", "ACT04.B.1" = "IRIS",
  "ACT04.C" = "IROSS", "ACT04.C.1" = "IROSS",
  "ACT04.D" = "External publications showcasing the Recommendations", "ACT04.D.1" = "External publications showcasing the Recommendations",
  "ACT04.E" = "EGRISS Annual Report", "ACT04.E.1" = "EGRISS Annual Report",
  "ACT04.F" = "Promotional materials", "ACT04.F.1" = "Promotional materials",
  "ACT04.G" = "Revised Compilers' Manual", "ACT04.G.1" = "Revised Compilers' Manual",
  "ACT04.H" = "Methodological papers", "ACT04.H.1" = "Methodological papers",
  "ACT04.I" = "GAIN Tables",
  "ACT04.J" = "Webinars, recordings and e-learning",
  "ACT04.X" = "Other", "ACT04.X.1" = "Other",
  "ACT04.Z" = "Don't know", "ACT04.Z.1" = "Don't know"
)



challenges_data <- main_roster %>%
  filter(year %in% c(2024, 2025, 2026)) %>%
  select(year, matches("^ACT04"), -ACT04) %>% 
  pivot_longer(cols = matches("^ACT04"), names_to = "Challenge", values_to = "Reported") %>%
  filter(Reported == "1") %>%
  mutate(Challenge = recode(Challenge, !!!publication_labels)) %>%
  group_by(Challenge, year) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = Count, values_fill = list(Count = 0)) %>%
  rowwise() %>%
  mutate(Total = sum(c_across(c(`2024`, `2025`, `2026`)), na.rm = TRUE)) %>%
  ungroup() %>%
  arrange(desc(`2026`)) %>%
  select(c(Challenge, all_of(c(as.character(survey_year-2), as.character(survey_year-1), as.character(survey_year))), Total))

challenges_data <- challenges_data %>%
  rename(Response = Challenge) %>% 
  # 2026 fix: IRRS, IRIS, IROSS first, then the other publications, Other and Don't know last
  arrange(factor(Response, levels = c("IRRS", "IRIS", "IROSS", "EGRISS Annual Report", "Revised Compilers' Manual", "Methodological papers",
                                      "Promotional materials", "External publications showcasing the Recommendations", "GAIN Tables",
                                      "Webinars, recordings and e-learning", "Other", "Don't know")))

# Step 4: Combine Both Tables
# 2026 fix: a heading row instead of the blank spacer row
seen_egriss <- seen_egriss %>% mutate(across(everything(), as.character))
challenges_data <- challenges_data %>% mutate(across(everything(), as.character))
combined_data <- bind_rows(seen_egriss, heading_row(seen_egriss, "EGRISS publications seen or received"), challenges_data)
head_row41 <- nrow(seen_egriss) + 1

# Step 5: Create FlexTable
ar.4.1 <- flextable(combined_data) %>%
  theme_booktabs() %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  bold(part = "header") %>%
  bg(bg = header_color, part = "header") %>%
  color(color = "black", part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 0.5)) %>%
  bg(j = ~ Total, bg = "#c9daf8") %>%  # Highlight the total column
  bg(j = as.character(survey_year), bg = "#F4CCCC") %>%
  bg(bg = "#D9D9D9", i = head_row41) %>% merge_h(i = head_row41) %>% bold(i = head_row41, part = "body") %>%
  autofit() %>%
  add_footer_row(
    values = paste0(
      # 2026 fix: the table is about publications (footnote said "challenges"); no Annual Report claim
      notes("GAIN respondents who saw or received EGRISS publications, and which publications, by year of the GAIN round.",
            "A respondent can report more than one publication. The question was first asked in 2023; the table shows 2024 onwards.",
            "GAIN Tables and webinars, recordings and e-learning were added as options in 2026.", note_recs)
    ),
    colwidths = ncol(combined_data)
  ) %>%
  fontsize(size = 7, part = "footer") %>%set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 4.1: Visibility of IRRS, IRIS and IROSS publications, ", span(2024)),   # 2026 fix: period shown
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  ) %>%  # Add caption 
  fix_border_issues()

# Display Table in RStudio Viewer
ar.4.1


if (bExport == 1){
  save_as_html(ar.4.1, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.4.1.html") 
}
