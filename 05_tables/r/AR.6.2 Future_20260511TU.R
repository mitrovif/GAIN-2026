# =============================================================================================================
# AR.6.2: Add Future Projects with Quarterly Breakdown
# 1 Dec 2026 (review note): table unchanged. aux_6.2_compare.csv (Export Tables folder) compares the 6.2 breakdown
# (population group, region, example lead, by main data source or tool) of the future examples listed in GAIN 2025
# with those listed in GAIN 2026, for a comparison visual in the print version. Same rules as the table.
# =============================================================================================================

#rm(list = ls())

# Clear the console
#cat("\014")


# ======================================================
# Set Working Directory Dynamically
# ======================================================
# Copy-Paste your Windows file path (with backslashes)
#working_dir <- "C:\\Users\\mitro\\UNHCR\\EGRISS Secretariat - Documents\\905 - Implementation of Recommendations\\01_GAIN Survey\\Integration & GAIN Survey\\EGRISS GAIN Survey 2024\\10 Data\\Analysis Ready Files\\Backup_2025-03-12_10-04-14"

# Automatically replace backslashes (\) with forward slashes (/)
#working_dir <- gsub("\\\\", "/", working_dir)

# Set working directory
#setwd(working_dir)

# Confirm the working directory
#message("Working directory set to: ", getwd())

# ======================================================
# R Script for Enhanced GAIN 2024 Annual Report (Word)
# ======================================================

# Load required libraries
library(dplyr)
library(flextable)
library(readr)
library(writexl)
library(officer)
library(tidyr)
library(ggplot2)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(patchwork)  # For arranging plots

# EGRISS Color Scheme
primary_color <- "#4cc3c9"
secondary_color <- "#3b71b3"
accent_color <- "#072d62"
background_color <- "#f0f8ff"

# Load dataset
group_roster_file <- file.path(working_dir, "analysis_ready_group_roster.xlsx")
group_roster <- read.xlsx(group_roster_file)

group_roster_file2 <- file.path(working_dir, "analysis_ready_group_roster2.xlsx")
group_roster2 <- read.xlsx(group_roster_file2)

# =============================================================================================================
# Add Future Projects with Separate Tables for Quarterly and Population Breakdown
# =============================================================================================================


# Rename columns for clarity
group_roster2 <- group_roster2 %>%
  # 2025 file had long Kobo labels; from 2026 the cleaning writes the short names directly
  rename(any_of(c(
    FPR05.A = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./SURVEY",
    FPR05.B = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./ADMINISTRATIVE.DATA",
    FPR05.C = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./CENSUS",
    FPR05.D = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./DATA.INTEGRATION",
    FPR05.E = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./NON-TRADITIONAL",
    FPR05.F = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./STRATEGY",
    FPR05.G = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./GUIDANCE/TOOLKIT",
    FPR05.H = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./WORKSHOP/TRAINING",
    FPR05.X = "FPR05B..What.other.data.sources.or.tools.will.be.used.to.improve.future.data.collection.on.these.populations.through.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>?.Please.select.all.that.apply./OTHER",
    FPR04.A = "FPR04..Which.populations.will.the.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>.focus.on.in.2026?/REFUGEES",
    FPR04.B = "FPR04..Which.populations.will.the.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>.focus.on.in.2026?/IDPS",
    FPR04.C = "FPR04..Which.populations.will.the.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>.focus.on.in.2026?/STATELESSNESS",
    FPR04.X = "FPR04..Which.populations.will.the.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>.focus.on.in.2026?/OTHER",
    FPR07 = "FPR07..Can.you.identify.what.quarter.of.2026.will.the.<span.style='color:#3b71b9;.font-weight:.bold;'>${_FPR02}</span>.start?"
  ))) %>%
  mutate(across(starts_with("FPR05."), ~ as.numeric(.))) %>%
  mutate(across(c(FPR04.A, FPR04.B, FPR04.C, FPR04.X), as.numeric))


contr <- group_roster2 %>% 
  group_by(FPR07, q_next) %>% 
  tally()
#OK same

# Table 1: FPR05 as columns and Quarters as rows
quarter_summary <- group_roster2 %>%
  # pivot_longer(
  #   cols = starts_with("FPR05."),
  #   names_to = "Source_Variable",
  #   values_to = "Value"
  # ) %>%
  # filter(Value == 1) %>%
  mutate(
    Source_Variable = case_when(
      FPR05 == 11 ~ "Survey",
      FPR05 == 12 ~ "Administrative Data",
      FPR05 == 13 ~ "Census",
      FPR05 == 14 ~ "Data Integration",
      FPR05 == 15 ~ "Non-Traditional",
      FPR05 == 16 ~ "Strategy",
      FPR05 == 17 ~ "Guidance/Toolkit",
      FPR05 == 18 ~ "Workshop/Training",
      FPR05 == 96 ~ "Other",
      TRUE ~ "Unknown"
    ),
    Quarter = case_when(
      q_next == 1 ~ "Q1",
      q_next == 2 ~ "Q2",
      q_next == 3 ~ "Q3",
      q_next == 4 ~ "Q4",
      TRUE ~ "Unknown"
    )
  ) %>%
  count(Quarter, Source_Variable) %>%
  pivot_wider(names_from = Source_Variable, values_from = n, values_fill = 0)



# ==========================================================
# Table 2: FPR05 as columns and Populations as rows
# ==========================================================

population_summary <- group_roster2 %>%
  # pivot_longer(
  #   cols = starts_with("FPR05."),
  #   names_to = "Source_Variable",
  #   values_to = "Value"
  # ) %>%
  # filter(Value == 1) %>%
  mutate(
    Refugee   = if_else(`FPR04.A` == 1, 1, 0),
    IDP       = if_else(`FPR04.B` == 1, 1, 0),
    Stateless = if_else(`FPR04.C` == 1, 1, 0)
  ) %>%
  mutate(
    Population_Type = case_when(
      Refugee + IDP + Stateless == 1 & Refugee == 1 ~ "Refugee Only",
      Refugee + IDP + Stateless == 1 & IDP == 1 ~ "IDP Only",
      Refugee + IDP + Stateless == 1 & Stateless == 1 ~ "Stateless Only",
      Refugee + IDP + Stateless > 1 ~ "Mixed",
      TRUE ~ "Other"
    ),
    Source_Variable = case_when(
      FPR05 == 11 ~ "Survey",
      FPR05 == 12 ~ "Administrative Data",
      FPR05 == 13 ~ "Census",
      FPR05 == 14 ~ "Data Integration",
      FPR05 == 15 ~ "Non-Traditional",
      FPR05 == 16 ~ "Strategy",
      FPR05 == 17 ~ "Guidance/Toolkit",
      FPR05 == 18 ~ "Workshop/Training",
      FPR05 == 96 ~ "Other",
      TRUE ~ "Unknown"
    )
  ) %>%
  count(Population_Type, Source_Variable) %>%
  pivot_wider(names_from = Source_Variable, values_from = n, values_fill = 0)

# test <- population_summary %>%
#   filter(Population_Type == "Mixed")
# 
# test2 <- test %>%
#   mutate(
#     Status_Combo = case_when(
#       Refugee == 1 & IDP == 1 & Stateless == 1 ~ "Refugee + IDP + Stateless",
#       Refugee == 1 & IDP == 1 & Stateless == 0 ~ "Refugee + IDP",
#       Refugee == 1 & IDP == 0 & Stateless == 1 ~ "Refugee + Stateless",
#       Refugee == 0 & IDP == 1 & Stateless == 1 ~ "IDP + Stateless",
#       TRUE ~ "None"
#     )
#   ) %>%
#   count(Status_Combo)

# Create FlexTables for Word
quarter_summary_flextable <- flextable(quarter_summary) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  autofit() %>%
  set_caption(caption = "Future Projects Breakdown by Quarter")

population_summary_flextable <- flextable(population_summary) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  autofit() %>%
  set_caption(caption = "Future Projects Breakdown by Population Type")

# Table 3: FPR05 as columns and Region as rows
region_summary <- group_roster2 %>%
  # pivot_longer(
  #   cols = starts_with("FPR05."),
  #   names_to = "Source_Variable",
  #   values_to = "Value"
  # ) %>%
  # filter(Value == 1) %>%
  mutate(
    Source_Variable = case_when(
      FPR05 == 11 ~ "Survey",
      FPR05 == 12 ~ "Administrative Data",
      FPR05 == 13 ~ "Census",
      FPR05 == 14 ~ "Data Integration",
      FPR05 == 15 ~ "Non-Traditional",
      FPR05 == 16 ~ "Strategy",
      FPR05 == 17 ~ "Guidance/Toolkit",
      FPR05 == 18 ~ "Workshop/Training",
      FPR05 == 96 ~ "Other",
      TRUE ~ "Unknown"
    )
  ) %>%
  mutate(egriss_region = gain_region(egriss_region)) %>%   # 2026 fix: shared region rule (AR.0.1), as in Tables 1.5, 1.6 and 2.8
  count(egriss_region, Source_Variable) %>%
  pivot_wider(names_from = Source_Variable, values_from = n, values_fill = 0)

# Create FlexTable for Regional Breakdown
region_summary_flextable <- flextable(region_summary) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  autofit() %>%
  set_caption(caption = "Future Projects Breakdown by Region")

# Add LOC01 Breakdown
group_roster2 <- group_roster2 %>%
  mutate(LOC01 = as.numeric(LOC01)) %>%
  mutate(
    LOC01_Category = case_when(
      LOC01 == 1 ~ lab_country,          # 2026 fix: house lead labels
      LOC01 %in% c(2, 3) ~ lab_inst,     # includes CSO-led or other (see footnote)
      TRUE ~ "Other"
    )
  )

# Table 4: Separate LOC01 Breakdown
loc01_summary <- group_roster2 %>%
  # pivot_longer(
  #   cols = starts_with("FPR05."),
  #   names_to = "Source_Variable",
  #   values_to = "Value"
  # ) %>%
  # filter(Value == 1) %>%
  mutate(
    Source_Variable = case_when(
      FPR05 == 11 ~ "Survey",
      FPR05 == 12 ~ "Administrative Data",
      FPR05 == 13 ~ "Census",
      FPR05 == 14 ~ "Data Integration",
      FPR05 == 15 ~ "Non-Traditional",
      FPR05 == 16 ~ "Strategy",
      FPR05 == 17 ~ "Guidance/Toolkit",
      FPR05 == 18 ~ "Workshop/Training",
      FPR05 == 96 ~ "Other",
      TRUE ~ "Unknown"
    )
  ) %>%
  count(LOC01_Category, Source_Variable) %>%
  pivot_wider(names_from = Source_Variable, values_from = n, values_fill = 0)

# ==========================================================
# Combined Table for Quarters, Populations, and Regions
# ==========================================================

# # Add common 'Label' column for merged structure
# quarter_summary <- quarter_summary %>%
#   mutate(Category = "Future Example Planned Start", Label = `Quarter`) %>%
#   select(Category, Label, everything(), -`Quarter`)

population_summary <- population_summary %>%
  # 2026 fix: sentence case labels
  mutate(Category = "Population group", Label = recode(Population_Type, "Refugee Only" = "Refugees only", "IDP Only" = "IDPs only",
                                                       "Stateless Only" = "Stateless persons only", "Mixed" = "More than one group")) %>%
  arrange(factor(Label, levels = c("Refugees only", "IDPs only", "Stateless persons only", "More than one group", "Other"))) %>%
  select(Category, Label, everything(), -Population_Type)

region_summary <- region_summary %>%
  mutate(Category = "Region", Label = egriss_region) %>%   # 2026 fix: sentence case
  select(Category, Label, everything(), -egriss_region)

loc01_summary <- loc01_summary %>%
  mutate(Category = "Example lead", Label = LOC01_Category) %>%   # 2026 fix: sentence case
  select(Category, Label, everything(), -LOC01_Category)

# Combine all tables
merged_data <- bind_rows(population_summary, region_summary, loc01_summary)

# Clean up Category to show only once per section
merged_data$Category <- ifelse(duplicated(merged_data$Category), "", merged_data$Category)

# ==========================================================
# Create FlexTable for Merged Table with Column Totals Only
# ==========================================================

# Add total columns
merged_data <- merged_data %>%
  mutate(Total = rowSums(across(where(is.numeric)), na.rm = TRUE))

merged_data <- merged_data %>%
  mutate(across(1, ~na_if(., ""))) %>%  # Convert empty strings to NA
  fill(1)

merged_summary_flextable <- flextable(merged_data) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  # bold(i = ~ Category == "Quarter", bold = TRUE, part = "body") %>%
  # bold(i = ~ Category == "Population", bold = TRUE, part = "body") %>%
  # bold(i = ~ Category == "Region", bold = TRUE, part = "body") %>%
  # bold(i = ~ Category == "Type of Example", bold = TRUE, part = "body") %>%
  autofit() %>%
  set_caption(caption = "Combined Future Projects Breakdown Including Type of Example with Column Totals")

# Output the tables
list(population_summary_flextable, region_summary_flextable, merged_summary_flextable)

# Rename the merged flextable and apply beautification
header_color <- "#4cc3c9"

# Define the specific column order
# 2026 fix: sources in the order of Table 6.1 (was alphabetical); labels set to sentence case below
column_order <- c(
  "Category", "Label", 
  "Survey", "Census", "Administrative Data", "Data Integration", "Non-Traditional",
  "Strategy", "Guidance/Toolkit", "Workshop/Training", "Other", 
  "Unknown", "Total"
)

# Reorder only the columns that actually exist in your merged_data
existing_columns <- column_order[column_order %in% names(merged_data)]

# Apply the reordering
merged_data <- merged_data %>%
  select(all_of(existing_columns))


ar.6.2 <- flextable(merged_data) %>%
  theme_vanilla() %>%
  set_header_labels(
    Category = "Future examples",   # 2026 fix: sentence case
    `Administrative Data` = "Administrative data", `Data Integration` = "Data integration", `Non-Traditional` = "Non-traditional",
    `Guidance/Toolkit` = "Guidance/toolkit", `Workshop/Training` = "Workshop/training",
    Label = ""
  ) %>%
  bold(part = "header") %>%
  bg(bg = header_color, part = "header") %>%
  fontsize(size = 10, part = "header") %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(border = fp_border(color = "gray", width = 0.5), part = "all") %>%
  bg(i = ~ Category %in% c("Subtotal", "Total"), bg = "gray") %>%
  bg(j = ~ Total, bg = "#c9daf8") %>%
  merge_v(j = 1) %>%
  fontsize(size = 10, part = "body") %>%   # 2026 fix: 10pt like the other tables
  set_table_properties(layout = "autofit") %>%
  add_footer_row(
    # 2026 fix: no Annual Report claim, house wording
    values = notes("Future examples planned for 2026 and 2027, by main data source or tool, and by population group, region and example lead.",
                   "Each future example is counted once in each block. More than one group: the example covers more than one of refugees, IDPs and stateless persons.",
                   note_inst_incl_cso, "Asia and Oceania are shown together."),
    colwidths = ncol(merged_data)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        "Table 6.2: Breakdown of future example implementation by population group, region, example lead and main data source",   # 2026 fix: no serial comma
        props = fp_text(font.family = "Helvetica", font.size = 10)
      )
    )
  ) %>%
  fix_border_issues() %>%
  autofit()


ar.6.2 <- autofit(ar.6.2)

ar.6.2


if (bExport == 1){
  save_as_html(ar.6.2, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.6.2.html") 
}

# =============================================================================================================
# 1 Dec 2026: aux_6.2_compare.csv, future examples listed in GAIN survey_year - 1 and in GAIN survey_year
# =============================================================================================================
src_lab62 <- c("11" = "Survey", "12" = "Administrative data", "13" = "Census", "14" = "Data integration", "15" = "Non-traditional",
               "16" = "Strategy", "17" = "Guidance/toolkit", "18" = "Workshop/training", "96" = "Other")
breakdown62 <- function(d) {
  nn <- gsub("[^A-Za-z0-9]+", ".", names(d))
  pick <- function(opt) { j <- which(grepl("^FPR04\\.", nn) & grepl(paste0("\\.", opt, "$"), nn))
    if (length(j) == 0) stop("AR.6.2 aux: FPR04 option ", opt, " not found"); suppressWarnings(as.numeric(d[[j[1]]])) %in% 1 }
  r <- pick("REFUGEES"); i <- pick("IDPS"); st <- pick("STATELESSNESS"); k <- r + i + st
  pop <- case_when(k == 1 & r ~ "Refugees only", k == 1 & i ~ "IDPs only", k == 1 & st ~ "Stateless persons only",
                   k > 1 ~ "More than one group", TRUE ~ "Other")
  src <- unname(src_lab62[as.character(suppressWarnings(as.numeric(d$FPR05)))]); src[is.na(src)] <- "Unknown"
  loc <- suppressWarnings(as.numeric(d$LOC01))
  lead <- case_when(loc == 1 ~ lab_country, loc %in% c(2, 3) ~ lab_inst, TRUE ~ "Other")   # as the table: CSO-led in institution-led
  base <- tibble(src = src, `Population group` = pop, Region = gain_region(d$egriss_region), `Example lead` = lead)
  bind_rows(lapply(c("Population group", "Region", "Example lead"), function(cat) {
    b <- base %>% transmute(category = cat, label = .data[[cat]], src)
    bind_rows(b %>% count(category, label, source = src), b %>% count(category, label) %>% mutate(source = "Total"))
  }))
}
prev62 <- read.xlsx(gain_hist_file(survey_year - 1, "10 Data", "01 Analysis Ready Files", "analysis_ready_group_roster2.xlsx"))
cur62  <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster2.xlsx"))
col_prev62 <- paste0("future_listed_gain", survey_year - 1)
col_cur62  <- paste0("future_listed_gain", survey_year)
aux62 <- full_join(breakdown62(prev62) %>% rename(!!col_prev62 := n), breakdown62(cur62) %>% rename(!!col_cur62 := n),
                   by = c("category", "label", "source")) %>%
  mutate(across(all_of(c(col_prev62, col_cur62)), ~ coalesce(.x, 0L))) %>%
  arrange(factor(category, levels = c("Population group", "Region", "Example lead")),
          factor(label, levels = c("Refugees only", "IDPs only", "Stateless persons only", "More than one group", lab_country, lab_inst)), label,
          factor(source, levels = c(unname(src_lab62), "Unknown", "Total")))
# Check figures: the survey-year totals equal Table 6.2 (Total column of each block)
stopifnot(all(aux62 %>% filter(source == "Total") %>% group_by(category) %>% summarise(n = sum(.data[[col_cur62]])) %>% pull(n) == nrow(cur62)))
if (bExport == 1) readr::write_csv(aux62, file.path(output_dir, "aux_6.2_compare.csv"), na = "")
message("AR.6.2: aux_6.2_compare.csv written (future examples listed: GAIN ", survey_year - 1, " ", nrow(prev62), ", GAIN ", survey_year, " ", nrow(cur62), ")")
