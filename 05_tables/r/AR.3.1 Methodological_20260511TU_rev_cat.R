# ============================================================================================================
# AR.3.1: Analysis of GAIN Respondents by Position and Coverage of Migration Statistics (Not in AR)
# ============================================================================================================

library(dplyr)
library(tidyr)
library(flextable)
library(officer)

# Load dataset
main_roster_file <- file.path(working_dir, "analysis_ready_main_roster.xlsx")
main_roster <- read_excel(main_roster_file)

# Recode Example Lead and FOC02 categories
main_roster2 <- main_roster %>%
  mutate(across(c(FOC02A, FOC02B), as.numeric)) %>%
  mutate(
    Example_Lead = case_when(
      LOC01 == 1         ~ lab_country,
      LOC01 %in% c(2, 3) ~ lab_inst,
      TRUE               ~ "Unknown"
    ),
    Focal_Position = case_when(
      FOC02A == 1 ~ "Migration and displacement in position scope",
      FOC02A == 2 ~ "Displacement and statelessness only in position scope",
      FOC02A == 3 ~ "Head or deputy head of organization (migration and displacement in organizational scope)",
      FOC02A == 8 ~ "Generic focal point position (migration and displacement scope not determinable)",
      FOC02A == 9 ~ "No data on focal point position",
      TRUE        ~ NA_character_
    )
  ) %>%
  filter(!is.na(Focal_Position))

# Define ordering (2026 fix: house labels from AR.0.1)
lead_levels <- c("Overall examples", lab_country, lab_inst)
foc_levels  <- c(
  "Migration and displacement in position scope",
  "Displacement and statelessness only in position scope",
  "Head or deputy head of organization (migration and displacement in organizational scope)",
  "Generic focal point position (migration and displacement scope not determinable)",
  "No data on focal point position"
)

# Summarise overall
tbl_overall <- main_roster2 %>%
  filter(LOC01 %in% c(1, 2, 3)) %>%
  group_by(Focal_Position, year) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = Count, values_fill = 0) %>%
  mutate(
    Example_Lead   = "Overall examples",
    Focal_Position = factor(Focal_Position, levels = foc_levels),
    Example_Lead   = factor(Example_Lead, levels = lead_levels)
  )

# Summarise by Example Lead
tbl_by_lead <- main_roster2 %>%
  filter(LOC01 %in% c(1, 2, 3)) %>%
  group_by(Example_Lead, Focal_Position, year) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = Count, values_fill = 0) %>%
  mutate(
    Example_Lead   = factor(Example_Lead, levels = lead_levels),
    Focal_Position = factor(Focal_Position, levels = foc_levels)
  )

# Combine
final_tbl <- bind_rows(
  tbl_overall,
  filter(tbl_by_lead, Example_Lead == lab_country),
  filter(tbl_by_lead, Example_Lead == lab_inst)
) %>%
  arrange(Example_Lead, Focal_Position) %>%
  mutate(Total = rowSums(across(c(`2021`, `2022`, `2023`, `2024`, `2025`, `2026`)), na.rm = TRUE)) %>%
  mutate(
    Example_Lead   = as.character(Example_Lead),
    Focal_Position = as.character(Focal_Position)
  )

# Build the flextable
ar.3.1 <- flextable(
  final_tbl,
  col_keys = c(
    "Example_Lead",
    "Focal_Position",
    "2021", "2022", "2023", "2024", "2025", "2026", "Total"
  )
) %>%
  set_header_labels(
    Example_Lead   = "Example lead",              # 2026 fix: sentence case
    Focal_Position = "GAIN respondent's position",
    `2021`         = "2021",
    `2022`         = "2022",
    `2023`         = "2023",
    `2024`         = "2024",
    `2025`         = "2025",
    `2026`         = "2026",
    Total          = "Total"
  ) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  border_outer(part = "all", border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  bg(j = ~ Total, bg = "#c9daf8") %>%
  bg(j = as.character(survey_year), bg = "#F4CCCC") %>%
  merge_v(j = "Example_Lead") %>%
  autofit() %>%
  add_footer_row(
    values = paste0(
      # 2026 fix: no Annual Report claim
      "Table is disaggregated by example lead, position of the GAIN respondent in their ",
      "organization and by year. Position categories are based on the respondent's job title ",
      "as reported in the GAIN Survey. Whether migration and displacement are in scope is ",
      "inferred from the title where possible, and noted as not determinable where it is not. ",
      note_inst_incl_cso, " The method for earlier rounds has been revised."
    ),
    colwidths = ncol(final_tbl)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 3.1: Analysis of GAIN respondents by position and coverage of migration statistics, ", span(2021)),   # 2026 fix: period shown
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  ) %>%
  fix_border_issues()

# Display the table
ar.3.1

if (bExport == 1){
  save_as_html(ar.3.1, path = "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.3.1.html")
}