# ============================================================================================================
# AR.3.2: Breakdown of identification questions used by example lead (surveys and census)
# ============================================================================================================

library(dplyr)
library(stringr)
library(tidyr)
library(flextable)

group_roster_file <- file.path(working_dir, "analysis_ready_group_roster.xlsx")
group_roster <- read.xlsx(group_roster_file)

# 2026 fix: the question (PRO13B) was first asked in 2024, so the table shows 2024 to survey_year
# (an earlier patch used year > survey_year - 2, which dropped 2024)
q32_first <- 2024
q32_years <- as.character(q32_first:survey_year)

# Step 1: Filter and count by year
yearly_counts <- group_roster %>%
  filter(year >= q32_first) %>%
  filter(`PRO08B.A` == 1 | `PRO08B.C` == 1) %>%
  count(year) %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0)

# Step 1.1: Filter for ID questions and count by year
id_counts <- group_roster %>%
  filter(PRO13B == 1) %>%
  filter(year >= q32_first) %>%
  filter(`PRO08B.A` == 1 | `PRO08B.C` == 1) %>%
  count(year) %>%
  pivot_wider(names_from = year, values_from = n, values_fill = 0)

# Step 2: Add Total column
yearly_counts <- yearly_counts %>%
  select(any_of(q32_years)) %>%   # 2026 fix: year columns in order
  mutate(Total = rowSums(across(everything())))

id_counts <- id_counts %>%
  select(any_of(q32_years)) %>%
  mutate(Total = rowSums(across(everything())))

# Step 3: Add descriptive columns
yearly_final_tbl <- yearly_counts %>%
  mutate(
    `Example Lead` = "Overall",
    `Identification Questions` = "Survey and census sources"
  ) %>%
  select(`Example Lead`, `Identification Questions`, everything()) %>%
  mutate(across(everything(), as.character))

id_final_tbl <- id_counts %>%
  mutate(
    `Example Lead` = "Overall",
    `Identification Questions` = "Survey and census sources using identification questions"
  ) %>%
  select(`Example Lead`, `Identification Questions`, everything()) %>%
  mutate(across(everything(), as.character))

# Step 4: Bind overall tables
final_tbl <- bind_rows(yearly_final_tbl, id_final_tbl)

# Helper: Map raw categories to descriptive labels
map_challenge <- function(df) {
  df %>%
    mutate(
      `Identification Questions` = case_when(
        Category == "PRO13CA" ~ "Forced to flee",
        Category == "PRO13CB" ~ "Habitual residency",
        Category == "PRO13CC" ~ "Crossing a border",
        Category == "PRO13CD" ~ "Citizenship",
        Category == "PRO13CE" ~ "International protection",
        Category == "PRO13CX" ~ "Other",
        TRUE                  ~ "Other"
      )
    ) %>%
    group_by(`Identification Questions`, year) %>%
    summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = year, values_from = Count, values_fill = 0) %>%
    arrange(`Identification Questions`)
}

# Summarise PRO13C fields
summarise_pro13c <- function(gr) {
  structured_cols <- grep("^PRO13C[A-Z]$", names(gr), value = TRUE)
  
  filtered <- gr %>%
    filter(rowSums(select(., all_of(structured_cols)), na.rm = TRUE) > 0)
  
  structured_summary <- filtered %>%
    select(year, all_of(structured_cols)) %>%
    pivot_longer(cols = -year, names_to = "Category", values_to = "Value") %>%
    filter(Value == 1) %>%
    group_by(year, Category) %>%
    summarise(Count = n(), .groups = "drop")
  
  map_challenge(structured_summary)
}

# Aggregate by lead type
summarise_by_group_lead <- function(data, group_label) {
  summarise_pro13c(data) %>%
    mutate(`Example Lead` = group_label) %>%
    relocate(`Example Lead`) %>%
    mutate(Total = rowSums(select(., where(is.numeric))))
}

overall_df     <- summarise_by_group_lead(filter(group_roster, (`PRO08B.A` == 1 | `PRO08B.C` == 1) & year >= q32_first),                            "Overall")
national_df    <- summarise_by_group_lead(filter(group_roster, g_conled == 1 & (`PRO08B.A` == 1 | `PRO08B.C` == 1) & year >= q32_first),            lab_country)
institution_df <- summarise_by_group_lead(filter(group_roster, g_conled %in% c(2,3) & (`PRO08B.A` == 1 | `PRO08B.C` == 1) & year >= q32_first),    lab_inst)

# Combine, set factor order so "Overall" comes first, then sort within each
final_pro13c <- bind_rows(overall_df, national_df, institution_df) %>%
  mutate(
    `Example Lead` = factor(
      `Example Lead`,
      levels = c("Overall", lab_country, lab_inst)
    )
  ) %>%
  arrange(`Example Lead`) %>%
  select(`Example Lead`, `Identification Questions`, any_of(q32_years), Total) %>%   # 2026 fix: 2024, 2025, 2026, Total
  mutate(across(everything(), as.character))

# Get column names from original table
col_names <- colnames(final_pro13c)

# Create the new rows as tibbles
overview1 <- tibble::tibble(!!!setNames(rep("Survey and census sources", length(col_names)), col_names))
overview2  <- tibble::tibble(!!!setNames(rep("Identification questions used", length(col_names)), col_names))

# Combine with original data (2026 fix: no blank spacer row; headings are enough)
final_pro13c_extended <- bind_rows(overview1, final_tbl %>% select(all_of(col_names)), overview2, final_pro13c) %>%
  rename(`Example lead` = `Example Lead`, `Identification question` = `Identification Questions`)

# Create FlexTable
ar.3.2 <- flextable(final_pro13c_extended) %>%
  theme_vanilla() %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  fontsize(size = 10, part = "all") %>%
  border_outer(part = "all", border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  merge_v(j = ~ `Example lead`) %>%
  merge_h(i = 1) %>%
  merge_h(i = 4) %>%
  bg(j = as.character(survey_year), bg = "#F4CCCC") %>%
  bg(bg = "gray", i = 1) %>%
  bg(bg = "gray", i = 4) %>%
  bold(i = c(1, 4), bold = TRUE, part = "body") %>%
  bg(j = ~ Total, bg = "#c9daf8") %>%
  autofit() %>%
  add_footer_row(
    values = paste0(
      # 2026 fix: no Annual Report claim; footnote matches the columns shown
      notes("Examples whose data sources include a survey or a census, and the questions used to identify refugees, IDPs and stateless persons, by example lead and year of reporting in GAIN.",
            "The question was first asked in 2024.", note_multi, note_inst_incl_cso)
    ),
    colwidths = ncol(final_pro13c_extended)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 3.2: Breakdown of identification questions used in survey and census sources by example lead, ", span(q32_first)),   # 2026 fix: period shown
        props = fp_text(font.family = "Helvetica", font.size = 10)
      )
    )
  ) %>%
  fix_border_issues()

# Display the table
ar.3.2

if (bExport == 1){
  save_as_html(ar.3.2, path = file.path(
    "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.3.2.html"
  ))
}