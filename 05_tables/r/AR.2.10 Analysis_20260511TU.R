
# ======================================================
# AR.2.10: Expected Length of Time for Implementation of Examples (Not in AR)
# Description:
# - If either year is NA → NA
# - If either year is "9999" or "9998" → 99
# - Otherwise → PRO05_year - PRO04_year
# ======================================================

# Load required libraries
library(dplyr)

# Define file path
file_path <- file.path(working_dir, "analysis_ready_group_roster.xlsx")
group_roster <- read.xlsx(file_path)


contr <- group_roster %>% 
  group_by(PRO04_year, PRO05_year, UPD02) %>% 
  tally()


contr <- group_roster %>% 
  # mutate(PRO04 = as.Date(PRO04)) %>% 
  group_by(PRO04, PRO04_year) %>% 
  tally()


# Create `example_duration`
group_roster <- group_roster %>%
  mutate(
    example_duration = case_when(
      is.na(PRO04_year) | PRO04_year == 'NA' | is.na(PRO05_year) | PRO05_year == 'NA' ~ NA_real_,
      PRO04_year %in% c("9999", "9998") | PRO05_year %in% c("9999", "9998") ~ 99,
      TRUE ~ as.numeric(PRO05_year) - as.numeric(PRO04_year)
    )
  )

# === Preview before saving ===
cat("\n=== Preview of `example_duration` ===\n")
print(head(group_roster[c("PRO04_year", "PRO05_year", "example_duration")], 20))

cat("\n=== Frequency table of `example_duration` ===\n")
print(table(group_roster$example_duration, useNA = "ifany"))

group_roster <- group_roster %>%
  mutate(
    example_duration_category = case_when(
      is.na(example_duration) ~ "Undetermined",
      example_duration == 99 ~ "No end planned",
      example_duration %in% c(0, 1) ~ "Up to 1 year to finish",
      example_duration %in% c(2, 3) ~ "2 up to 3 years to finish",
      example_duration %in% c(4, 5) ~ "4 up to 5 years to finish",
      example_duration >= 6 ~ "More than 5 years to finish",
      TRUE ~ "Other**"  # fallback just in case
    )
  )

cat("\n=== Frequency table of `example_duration_category` ===\n")
print(table(group_roster$example_duration_category, useNA = "ifany"))

library(dplyr)
library(tidyr)
library(flextable)
library(officer)

# Load data
group_roster_file <- "analysis_ready_group_roster.xlsx"
group_roster <- read.xlsx(file_path)

# Step 1: National Examples (g_conled == 1)

# Create example_duration_category if it's not already in the dataset
group_roster <- group_roster %>%
  mutate(
    example_duration = case_when(
      is.na(PRO04_year) | is.na(PRO05_year) ~ NA_real_,
      PRO04_year %in% c("9999", "9998") | PRO05_year %in% c("9999", "9998") ~ 99,
      TRUE ~ as.numeric(PRO05_year) - as.numeric(PRO04_year)
    ),
    example_duration_category = case_when(
      is.na(example_duration) ~ "Undetermined",
      example_duration == 99 ~ "No end planned",
      example_duration %in% c(0, 1) ~ "Less than 1 year to finish",
      example_duration %in% c(2, 3) ~ "More than 1 year and up to 3 years to finish",
      example_duration %in% c(4, 5) ~ "More than 3 years and up to 5 years to finish",
      example_duration >= 6 ~ "More than 5 years to finish",
      TRUE ~ "Other**"
    )
  )

aggregated_national <- group_roster %>%
  filter(g_conled == 1) %>%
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
  group_by(`Use of Recommendations`, Source, example_duration_category) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(
    names_from = example_duration_category,
    values_from = Count,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(select(., -c(`Use of Recommendations`, Source)), na.rm = TRUE)) %>%
  mutate(`Example Lead` = lab_country)

# Step 2: Institutional Examples (g_conled == 2 or 3)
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
  group_by(`Use of Recommendations`, Source, example_duration_category) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(
    names_from = example_duration_category,
    values_from = Count,
    values_fill = 0
  ) %>%
  mutate(Total = rowSums(select(., -c(`Use of Recommendations`, Source)), na.rm = TRUE)) %>%
  mutate(`Example Lead` = lab_inst)

# after your bind_rows(...) and arrange(...) step, insert:
aggregated_data <- bind_rows(aggregated_national, aggregated_institutional) %>%
  mutate(
    `Use of Recommendations` = factor(
      `Use of Recommendations`,
      levels = c("Using the Recommendations", "Not using the Recommendations and other*")
    )
  ) %>%
  arrange(
    `Example Lead`,
    `Use of Recommendations`,
    factor(Source, levels = src_levels)
  ) %>%
  # ensure Example Lead is first
  select(`Example Lead`, everything()) %>%
  # 2026 fix: duration columns in a fixed order, Total last
  select(`Example Lead`, `Use of Recommendations`, Source, any_of(c("Less than 1 year to finish", "More than 1 year and up to 3 years to finish",
         "More than 3 years and up to 5 years to finish", "More than 5 years to finish", "No end planned", "Undetermined", "Other**")), Total)

# now build the flextable with footnote
ar.2.10 <- flextable(aggregated_data) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  merge_v(j = ~ `Example Lead`) %>%
  merge_v(j = ~ `Use of Recommendations`) %>%
  set_header_labels(`Example Lead` = "Example lead", `Use of Recommendations` = "Use of the Recommendations") %>%   # 2026 fix
  bg(bg = "#C9DAF8", j = ~ Total) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10) %>%   # 2026 fix: house font size 10pt (was 8pt)
  autofit() %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  
  # new detailed footnote
  add_footer_row(
    # 2026 fix: no Annual Report claim; says the table covers all GAIN rounds (its totals match Table 1.4.a)
    values = paste0(notes("Expected time from the start to the end of the example, by example lead, use of the Recommendations and data source, for all examples reported from 2021 to", paste0(survey_year, "."),
                          "Examples report all data sources and tools they use, so an example can be counted in more than one row; the totals match Table 1.4.a.",
                          "Undetermined: start or end year not reported.", note_inst_incl_cso), "\n", note_other, "\n", note_tools),
    colwidths = ncol(aggregated_data)
  ) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  fontsize(size = 7, part = "footer") %>%
  
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.10: Expected length of time for implementation of examples, ", span(2021)),   # 2026 fix: the table covers all rounds
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  ) %>%
  set_table_properties(
    width = 1,           # 100% of page width
    layout = "autofit"   # auto‐adjust column widths
  ) %>%
  fix_border_issues()

# then view
ar.2.10


if (bExport == 1){
  save_as_html(ar.2.10, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.10.html") 
}
