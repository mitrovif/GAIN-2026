
# ============================================================================================================
# AR.2.7: Overview of Examples Facing Challenges with IRRS, IRIS and IROSS Application (Not in AR)
# ============================================================================================================

library(dplyr)
library(stringr)
library(tidyr)
library(flextable)

response_labels <- c(
  "Challenges faced" = "Challenges faced",
  "No challenges faced" = "No challenges faced",
  "No response on challenges or don't know" = "No response on challenges or don't know"
)

pro21_summary <- group_roster %>%
  filter(ryear %in% c(2024, 2025, 2026), g_conled == 1, PRO09 == 1) %>%
  select(ryear, PRO21) %>%
  mutate(`Implementation Challenge` = case_when(
    PRO21 == 2 | PRO21 == "NO" ~ "No challenges faced",
    PRO21 == 1 | PRO21 == "YES" ~ "Challenges faced",
    PRO21 == 9 | PRO21 == "NO RESPONSE" ~ "No response on challenges or don't know",
    PRO21 == 8 | PRO21 == "DON'T KNOW" ~ "No response on challenges or don't know",
    is.na(PRO21) ~ "No response on challenges or don't know",
    TRUE ~ as.character(PRO21)
  )) %>%
  mutate(`Implementation Challenge` = recode(`Implementation Challenge`, !!!response_labels)) %>%
  group_by(`Implementation Challenge`, ryear) %>%
  summarize(Count = n(), .groups = 'drop') %>%
  complete(`Implementation Challenge` = names(response_labels), ryear = c(2024, 2025, 2026), fill = list(Count = 0)) %>%
  pivot_wider(names_from = ryear, values_from = Count)

pro21_summary <- pro21_summary %>%
  mutate(across(c(`2024`, `2025`, `2026`), as.character)) %>%
  # 2026 fix: this block counts country-led examples using the Recommendations only (filter above), so it is
  # labelled country-led, not "Overall"; rows in the order of Table 2.6
  mutate(`Example Lead` = lab_country) %>%
  mutate(`Implementation Challenge` = factor(`Implementation Challenge`, levels = c("Challenges faced", "No challenges faced", "No response on challenges or don't know"))) %>%
  arrange(`Implementation Challenge`) %>% mutate(`Implementation Challenge` = as.character(`Implementation Challenge`)) %>%
  relocate(`Example Lead`) %>%
  mutate_at(vars(`2024`, `2025`, `2026`), as.numeric) %>%
  mutate(Total = rowSums(across(c(`2024`, `2025`, `2026`)), na.rm = TRUE)) %>%
  mutate(across(c(`2024`, `2025`, `2026`,Total), as.character))

# Helper: Map raw categories to descriptive labels
map_challenge <- function(df) {
  df %>%
    mutate(
      `Implementation Challenge` = case_when(
        Category == "PRO22A" ~ "Lack of clarity (on how to implement)",
        Category == "PRO22B" ~ "Lack of further guidance (not sufficient methodological information)",
        Category == "PRO22C" ~ "Lack of technical support",
        Category == "PRO22D" ~ "Organizational resistance",
        Category == "PRO22E" ~ "Lack of training and capacity building opportunities",
        Category == "PRO22F" ~ "Lack of peer-to-peer learning opportunities",
        Category == "PRO22X" ~ "Other",
        Category == "1) different uses of the idp definition in data collection," ~ "Lack of further guidance (not sufficient methodological information)",
        Category == "1- gap in the understanding of recommendations;" ~ "Lack of training and capacity building opportunities",
        Category == "2) lack of coordination on data collection between national and local level," ~ "Other",
        Category == "2- strengthening the capacity of regional focal points;" ~ "Lack of training and capacity building opportunities",
        Category == "3) lack of a harmonise statistical approach to durable solutions." ~ "Lack of further guidance (not sufficient methodological information)",
        Category == "3- dissemination of the recommendations within member states" ~ "Other",
        Category == "available administrative data do not allow to identify 'persons without a recognized nationality status'. the focus of the press release was therefore on stateless persons." ~ "Lack of further guidance (not sufficient methodological information)",
        Category == "definitional inconsistencies between countries." ~ "Lack of further guidance (not sufficient methodological information)",
        Category == "limited possibility for including all key questions from irrs/iris in the questionnaire given that it is a census." ~ "Lack of further guidance (not sufficient methodological information)",
        Category == "sensitivity of egriss-recommended identification" ~ "Other",
        Category == "sensitivity of of egriss-recommended identification" ~ "Other",
        Category == "some of the recommendations are not currently or fully measured at statistics canada (e.g. stocks of persons returned after having sought international protection abroad or internally displaced persons)or" ~ "Other",
        Category == "timeliness and data quality" ~ "Other",
        Category == "within the government institution such ncri and even non government institution that misunderstood that idps statistics strategic plan is risk to their work" ~ "Lack of clarity (on how to implement)",
        TRUE ~ "Other"
      )
    ) %>%
    group_by(`Implementation Challenge`) %>%
    summarise(Responses = sum(Count, na.rm = TRUE), .groups = "drop") %>%
    arrange(desc(Responses))
}

# Function to summarise PRO22 fields for a given subset
summarise_pro22 <- function(data) {
  # Identify PRO22 structured columns
  structured_cols <- grep("^PRO22[A-Z]$", names(data), value = TRUE)
  # Filter to only respondents with at least one PRO22 structured response
  data <- data %>%
    filter(rowSums(select(., all_of(structured_cols)), na.rm = TRUE) > 0 | !is.na(PRO22))
  
  # Structured coded responses
  structured_summary <- data %>%
    select(all_of(structured_cols)) %>%
    summarise(across(everything(), ~ sum(. == 1, na.rm = TRUE))) %>%
    pivot_longer(everything(), names_to = "Category", values_to = "Count")
  
  # Free-text responses: Same cleaning steps as your script
  free_text_summary <- data %>%
    filter(!is.na(PRO22)) %>%
    # Exclude all-uppercase entries
    filter(!str_detect(PRO22, "^[[:upper:]\\s[:punct:]]+$")) %>%
    # Lowercase and trim
    mutate(PRO22_clean = str_squish(tolower(PRO22))) %>%
    # Add a fake split marker before "2 -" / "2)" / "3 -" / "3)"
    mutate(PRO22_clean = str_replace_all(PRO22_clean, "(?=\\b[23]\\s*[-\\)])", "|||")) %>%
    # Split on the custom marker
    separate_rows(PRO22_clean, sep = "\\|\\|\\|") %>%
    mutate(PRO22_clean = str_squish(PRO22_clean)) %>%
    filter(PRO22_clean != "") %>%
    count(PRO22_clean, sort = TRUE) %>%
    rename(Category = PRO22_clean, Count = n)
  
  # Combine and map challenges with custom re-categorization
  bind_rows(structured_summary, free_text_summary) %>%
    map_challenge()
}

# Create a helper to run summarise_pro22 by year and group type
summarise_by_group_year <- function(data, group_label) {
  data %>%
    group_by(year) %>%
    group_map(~ summarise_pro22(.x) %>% mutate(`Example Lead` = group_label, year = .y$year), .keep = TRUE) %>%
    bind_rows()
}


contr <- group_roster %>% 
  group_by(year, PRO22A, PRO22B, PRO22C, PRO22D, PRO22E, PRO22F) %>% 
  tally()

# Run for each group type
overall_df <- summarise_by_group_year(filter(group_roster, PRO09 == 1), "Overall")
national_df <- summarise_by_group_year(filter(group_roster, g_conled == 1 & PRO09 == 1), lab_country)
institution_df <- summarise_by_group_year(filter(group_roster, g_conled %in% c(2,3) & PRO09 == 1), lab_inst)

# Combine all
final_pro22 <- bind_rows(overall_df, national_df, institution_df) %>%
  select(year, `Example Lead`, `Implementation Challenge`, Responses) %>%
  filter(Responses > 0) %>%
  filter(year %in% (survey_year - 2):survey_year)   # same three-year window as the first part of the table

final_wide <- final_pro22 %>%
  pivot_wider(
    names_from = year,
    values_from = Responses
  ) %>%
  mutate(across(starts_with("Responses "), ~ replace_na(.x, 0))) %>%
  arrange(`Example Lead`, `Implementation Challenge`) %>%
  mutate(across(c(`2024`, `2025`, `2026`), as.character)) %>% 
  mutate(
    across(where(is.numeric), ~ replace_na(.x, 0)),
    across(where(is.character), ~ replace_na(.x, "0"))
  )

# Reorder 'Example Lead' as a factor with desired order
final_wide <- final_wide %>%
  mutate(`Example Lead` = factor(`Example Lead`,
                                 levels = c("Overall", lab_country, lab_inst))) %>%
  # 2026 fix: types of challenge in questionnaire order (PRO22A-F), Other last
  arrange(`Example Lead`, factor(`Implementation Challenge`, levels = c("Lack of clarity (on how to implement)",
    "Lack of further guidance (not sufficient methodological information)", "Lack of technical support", "Organizational resistance",
    "Lack of training and capacity building opportunities", "Lack of peer-to-peer learning opportunities", "Other"))) %>%
  mutate_at(vars(`2024`, `2025`, `2026`), as.numeric) %>%
  mutate(Total = rowSums(across(c(`2024`, `2025`, `2026`)), na.rm = TRUE))  %>%
  mutate(across(c(`2024`, `2025`, `2026`,Total), as.character))

# Combining Both Tables into One Stacked Table
# 2026 fix: one block, headings fill the whole row, no blank spacer row
body_27 <- bind_rows(pro21_summary, final_wide) %>% mutate(across(everything(), as.character)) %>%
  relocate(`Example Lead`, `Implementation Challenge`) %>% select(`Example Lead`, `Implementation Challenge`, `2024`, `2025`, `2026`, Total)
combined_data <- bind_rows(
  heading_row(body_27, "Examples facing challenges in applying the Recommendations"),
  body_27 %>% filter(`Implementation Challenge` %in% c("Challenges faced", "No challenges faced", "No response on challenges or don't know")),
  heading_row(body_27, "Types of challenge faced"),
  body_27 %>% filter(!`Implementation Challenge` %in% c("Challenges faced", "No challenges faced", "No response on challenges or don't know"))
) %>%
  rename(`Example lead` = `Example Lead`, `Challenge in applying the Recommendations` = `Implementation Challenge`)
head_rows <- which(combined_data$`Example lead` %in% c("Examples facing challenges in applying the Recommendations", "Types of challenge faced"))

# Create FlexTable for Word
ar.2.7 <- flextable(combined_data) %>%
  theme_vanilla() %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  fontsize(size = 10, part = "all") %>%
  border_outer(part = "all", border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%   # Highlight the survey-year column
  bg(bg = "#c9daf8", j = ~ Total) %>%   # Highlight the Total column
  bg(i = head_rows, bg = "#D9D9D9") %>%
  merge_v(j = ~ `Example lead`) %>%
  merge_h(i = head_rows) %>%
  bold(i = head_rows, bold = TRUE, part = "body") %>%
  autofit() %>%
  add_footer_row(
    # 2026 fix: the question was first asked in 2023 (not 2024); counts block is country-led only; house wording
    values = notes("Examples using the Recommendations that faced challenges in applying them, and the types of challenge, by example lead and year of reporting in GAIN.",
                   "The first block counts country-led examples using the Recommendations; the types of challenge cover all examples using the Recommendations.",
                   "The question was first asked in 2023; the table shows 2024 onwards. Free-text answers were grouped into the listed types.",
                   note_multi, note_inst_incl_cso, note_recs),
    colwidths = ncol(combined_data)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.7: Overview of examples facing challenges with IRRS, IRIS and IROSS application, including types of challenges faced, ", span(2024)),   # 2026 fix: period shown
        props = fp_text(font.family = "Helvetica", font.size = 10)
      )
    )
  ) %>%
  fix_border_issues()

# Display the table
ar.2.7


if (bExport == 1){
  save_as_html(ar.2.7, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.7.html") 
}
