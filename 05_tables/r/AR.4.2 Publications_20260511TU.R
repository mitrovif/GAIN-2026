
# ============================================================================================================
# AR.4.2: Overview of Respondents Using Publications and Impact of Publications
# ============================================================================================================

# Load required libraries
library(flextable)
library(dplyr)
library(tidyr)

# Custom Colors
header_color <- "#4cc3c9"
gray_highlight <- "#D9D9D9"
border_style <- fp_border(color = "black", width = 1)

# Load dataset
main_roster_file <- file.path(working_dir, "analysis_ready_main_roster.xlsx")
main_roster <- read.xlsx(main_roster_file)

# Step 1: Ensure ACT05 and ACT06 Variables are Uniform in Type
main_roster <- main_roster %>%
  mutate(across(matches("^ACT05|^ACT06"), as.character))

# test <- main_roster %>%
#   filter(is.na(ACT05) & year == 2025)

# Step 2: Process ACT05 Responses (Yes/No/Don't Know)
used_publications <- main_roster %>%
  filter(year %in% c(2025, 2026), ACT03 == 1) %>%
  select(year, ACT05) %>%
  mutate(Response = case_when(
    # 2026 fix: sentence case labels
    ACT05 %in% c("2", "NO") ~ "Publications did not have an impact",
    ACT05 %in% c("1", "YES") ~ "Publications had an impact",
    ACT05 %in% c("9", "NO RESPONSE", "8", "DON'T KNOW") ~ "No response or don't know",
    is.na(ACT05) ~ "No response or don't know",
    TRUE ~ as.character(ACT05)
  )) %>%
  group_by(Response, year) %>%
  summarize(Count = n(), .groups = 'drop') %>%
  complete(Response = c("Publications had an impact", "Publications did not have an impact", "No response or don't know"), year = c(2025, 2026), fill = list(Count = 0)) %>%
  pivot_wider(names_from = year, values_from = Count) %>%
  rowwise() %>%
  mutate(Total = sum(c_across(c(`2025`, `2026`)), na.rm = TRUE)) %>%
  ungroup() %>%
  arrange(factor(Response, levels = c("Publications had an impact", "Publications did not have an impact", "No response or don't know")))   # 2026 fix: heading row added in Step 4 instead of a blank row

# Step 3: Process ACT06 Variables
impact_labels <- c(
  "ACT06.A" = "Increased general knowledge of statistics on refugees, IDPs and stateless persons",
  "ACT06.B" = "Enhanced data collection and analysis methods",
  "ACT06.C" = "Supported training or capacity-building initiatives",
  "ACT06.D" = "Aided in effective dissemination of information",
  "ACT06.E" = "Facilitated data integration across systems",
  "ACT06.XZ" = "Other or don't know"   # 1 Dec 2026 (review note): 'Other' (X) and 'Don't know' (Z) merged into one row
)
# 2026 fix: the aligned 2026 cleaning uses the 2024-2025 letters (A-E, X, Z), so one mapping serves every year;
# the earlier cleaning had shifted the letters, which is why 'Increased general knowledge' showed 0 in 2026.

impact_data <- main_roster %>%
  filter(year %in% c(2025, 2026), ACT03 == 1) %>%
  select(year, matches("^ACT06")) %>%
  # 1 Dec 2026: one row for 'Other or don't know'; a respondent who ticked both is counted once
  mutate(ACT06.XZ = ifelse(ACT06.X %in% "1" | ACT06.Z %in% "1", "1", "0")) %>%
  select(year, any_of(paste0("ACT06.", c("A", "B", "C", "D", "E", "XZ")))) %>%
  pivot_longer(cols = matches("^ACT06"), names_to = "Impact", values_to = "Reported") %>%
  filter(Reported == "1") %>%
  mutate(Impact = recode(Impact, !!!impact_labels)) %>%
  group_by(Impact, year) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = Count, values_fill = list(Count = 0)) %>%
  rowwise() %>%
  mutate(Total = sum(c_across(c(`2025`, `2026`)), na.rm = TRUE)) %>%
  ungroup %>%
  arrange(desc(`2026`))

impact_data <- impact_data %>%
  rename(Response = Impact) %>% 
  arrange(factor(Response, levels = c('Increased general knowledge of statistics on refugees, IDPs and stateless persons',
                                      'Enhanced data collection and analysis methods',
                                      'Supported training or capacity-building initiatives',
                                      'Facilitated data integration across systems',
                                      'Aided in effective dissemination of information',
                                      "Other or don't know")))

# Step 4: Combine Both Tables
# 2026 fix: a heading row instead of the blank spacer row, as in Table 4.1; both 2025 and 2026 columns kept even if empty
impact_data <- impact_data %>% mutate(across(any_of(c("2025", "2026", "Total")), ~ replace_na(.x, 0))) %>%
  select(Response, `2025`, `2026`, Total)
used_publications <- used_publications %>% mutate(across(everything(), as.character))
impact_data <- impact_data %>% mutate(across(everything(), as.character))
combined_data <- bind_rows(used_publications, heading_row(used_publications, "Type of impact reported"), impact_data)
head_row42 <- nrow(used_publications) + 1

# Step 5: Create FlexTable
ar.4.2 <- flextable(combined_data) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  bg(bg = header_color, part = "header") %>%
  color(color = "black", part = "header") %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 0.5)) %>%
  bg(j = ~ Total, bg = "#c9daf8") %>%  # Highlight the total column
  bg(j = as.character(survey_year), bg = "#F4CCCC") %>%
  bg(bg = "#D9D9D9", i = head_row42) %>% merge_h(i = head_row42) %>% bold(i = head_row42, part = "body") %>%   # 2026 fix: heading row
  autofit() %>%
  # ← Detailed footnote
  add_footer_row(
    values = paste0(
      # 2026 fix: no Annual Report claim, house wording
      notes("GAIN respondents who saw or received EGRISS publications, by whether the publications had an impact on their organization and the type of impact, by year of the GAIN round.",
            "A respondent can report more than one type of impact. The table shows 2025 and 2026.",
            "Other or don't know: respondents who reported another type of impact or did not know the type; a respondent who gave both is counted once.")
    ),
    colwidths = ncol(combined_data)
  ) %>%
  fontsize(size = 7, part = "footer") %>%set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 4.2: Impact of EGRISS-developed publications on example implementation, ", span(2025)),   # 2026 fix: period shown
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )%>%  # Add caption 
  fix_border_issues()

# Display Table in RStudio Viewer
ar.4.2

if (bExport == 1){
  save_as_html(ar.4.2, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.4.2.html") 
}
