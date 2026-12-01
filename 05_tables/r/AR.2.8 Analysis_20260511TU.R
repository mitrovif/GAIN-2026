
# ============================================================================================================
# AR.2.8: Overview of Country-Led Examples with Implementation Partnerships (AR: pg. 29)
# 1 Dec 2026 (review note): Table 2.14.a (partnerships and type of support, 2026) is merged into this table as a
# fourth block, "Type of support given by partners", by example lead (all leads). The 2026 roster variables are
# PRO17 (partners involved), PRO18_any_tech / PRO18_any_fin (at least one partner gave technical / financial
# support). Earlier rounds did not ask about the type of support, so their columns show a dash.
# The split by use of the Recommendations and the partner-mention counts of 2.14.a are not carried over;
# partners by name and type of support are in Table 2.9.
# ============================================================================================================

library(dplyr)
library(tidyr)
library(flextable)

# EGRISS Color Scheme
primary_color <- "#4cc3c9"
secondary_color <- "#3b71b3"
accent_color <- "#072d62"
background_color <- "#f0f8ff"

# Load dataset
file_path <- file.path(working_dir, "analysis_ready_group_roster.xlsx")
data <- read.xlsx(file_path)

# Define Ordered Partnership Type Labels
partnership_labels <- c(
  "PRO18.A" = "With national organizations",        # 2026 fix: sentence case
  "PRO18.B" = "With international organizations",
  "PRO18.C" = "With academia"
)

# Define Year Order
year_order <- c("2021", "2022", "2023", "2024", "2025", "2026")

# Count total nationally led projects
nationally_led_count <- data %>%
  filter(g_conled == 1) %>%
  count(ryear) %>%
  pivot_wider(names_from = ryear, values_from = n, values_fill = 0) %>%
  mutate(Partnership_Type = "All country-led examples")   # 2026 fix: "examples", not "projects"

# Count total nationally led projects with partnerships
partnership_count <- data %>%
  filter(g_conled == 1, PRO17 == 1) %>%
  count(ryear) %>%
  pivot_wider(names_from = ryear, values_from = n, values_fill = 0) %>%
  mutate(Partnership_Type = "Country-led examples with partnerships")

# Filter for PRO17 == 1 and g_conled == 1
partnership_data <- data %>%
  filter(g_conled == 1, PRO17 == 1) %>%  # Only nationally led projects with partnerships
  select(ryear, PRO18.A, PRO18.B, PRO18.C) %>%  # Keep necessary columns
  mutate(ryear = as.character(ryear)) %>%  # Ensure ryear is treated as character
  pivot_longer(cols = starts_with("PRO18"), names_to = "Partnership_Type", values_to = "Value") %>%
  mutate(Partnership_Type = recode(Partnership_Type, !!!partnership_labels)) %>%  # Apply Partnership Labels
  filter(Value == 1) %>%  # Keep only rows where partnership exists (Value == 1)
  count(Partnership_Type, ryear) %>%  # Count occurrences per year
  pivot_wider(names_from = ryear, values_from = n, values_fill = 0)  # Convert to wide format

# Combine total count with detailed breakdown
partnership_data <- bind_rows(nationally_led_count, partnership_count, partnership_data)

# Ensure Year Order in Columns
# 2026 fix: partnership types in a fixed order (academia, international, national), no "Overall:" / blank rows here;
# section headings are added below as full-width rows
partnership_data <- partnership_data %>%
  mutate(`Partnership Type` = Partnership_Type) %>%
  arrange(factor(`Partnership Type`, levels = c("All country-led examples", "Country-led examples with partnerships",
                                                "With academia", "With international organizations", "With national organizations"))) %>%
  select(`Partnership Type`, all_of(year_order)) %>%
  mutate(Total = rowSums(across(c(`2021`, `2022`, `2023`, `2024`, `2025`, `2026`)), na.rm = TRUE))

# TABLE ON REGIONS
# 2026 fix: same region rule as Tables 1.5 and 1.6 (gain_region in AR.0.1); PRO17 code 8 (don't know, new in the
# 2026 cleaning) and 9 folded into "Don't know or no response", as missing answers were in 2025.
# Note: this block covers country-led examples USING the Recommendations (PRO09 == 1), so it adds up to fewer
# examples than the first block (all country-led examples); the footnote says so.
partnership_regions <- group_roster %>%
  filter(g_conled == 1 & PRO09 == 1) %>%
  mutate(region = gain_region(egriss_region)) %>%
  mutate(PRO17 = case_when(
    PRO17 == 1 ~ "With partnerships",
    PRO17 == 2 ~ "Without partnerships",
    TRUE       ~ "Don't know or no response"
  )) %>%
  group_by(PRO17, region, year) %>%
  summarize(Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = year, values_from = Count, values_fill = 0) %>%
  mutate(PRO17 = factor(PRO17, levels = c("With partnerships", "Without partnerships", "Don't know or no response"))) %>%
  arrange(PRO17, region) %>%
  mutate(PRO17 = as.character(PRO17)) %>%
  rename(Region = region, Partnerships = PRO17)
for (y in year_order) if (!y %in% names(partnership_regions)) partnership_regions[[y]] <- 0
partnership_regions <- partnership_regions %>%
  select(Partnerships, Region, all_of(year_order)) %>%
  mutate(Total = rowSums(across(all_of(year_order))))

# Combine tables (all character so heading rows can be added)
partnership_data2 <- partnership_data %>%
  transmute(Partnerships = `Partnership Type`, Region = "", across(c(all_of(year_order), Total), as.character)) %>%
  mutate(`2024` = ifelse(Partnerships %in% c("With academia", "With international organizations", "With national organizations"),
                         str_c(`2024`, "*"), `2024`))   # Errata
partnership_regions <- partnership_regions %>% mutate(across(everything(), as.character))

# 1 Dec 2026: type of support, 2026 only (former Table 2.14.a), by example lead (all leads)
lab_sup28 <- c(n = "Examples", p = "Examples with partners",
               t = "With technical support from at least one partner", f = "With financial support from at least one partner")
sup_base28 <- data %>% filter(year == survey_year) %>%
  mutate(lead28 = case_when(g_conled == 1 ~ lab_country, g_conled == 2 ~ lab_inst, g_conled == 3 ~ lab_cso, TRUE ~ "Unknown"))
sup_one28 <- function(d, lead) {
  v <- c(nrow(d), sum(d$PRO17 == 1, na.rm = TRUE), sum(d$PRO18_any_tech == 1, na.rm = TRUE), sum(d$PRO18_any_fin == 1, na.rm = TRUE))
  out <- tibble(Partnerships = lead, Region = unname(lab_sup28))
  for (y in year_order) out[[y]] <- if (y == as.character(survey_year)) as.character(v) else "\u2013"
  out$Total <- as.character(v)   # only one year asked, so the total equals the 2026 figure
  out
}
leads28 <- intersect(c(lab_country, lab_inst, lab_cso), unique(sup_base28$lead28))
support28 <- bind_rows(sup_one28(sup_base28, "Overall"), lapply(leads28, function(l) sup_one28(sup_base28 %>% filter(lead28 == l), l)))
n_support28 <- sum(!is.na(sup_base28$PRO18_any_tech) | !is.na(sup_base28$PRO18_any_fin))
# Check figures: country-led examples with partners in 2026 equal the Overview block
stopifnot(as.numeric(support28[[as.character(survey_year)]][support28$Partnerships == lab_country & support28$Region == lab_sup28["p"]]) ==
          partnership_data[[as.character(survey_year)]][partnership_data$`Partnership Type` == "Country-led examples with partnerships"])

final_table2 <- bind_rows(
  heading_row(partnership_data2, "Overview"),
  partnership_data2 %>% filter(Partnerships %in% c("All country-led examples", "Country-led examples with partnerships")),
  heading_row(partnership_data2, "Type of partnership"),
  partnership_data2 %>% filter(str_detect(Partnerships, "^With ")),
  heading_row(partnership_data2, "Country-led examples using the Recommendations, by region"),
  partnership_regions,
  heading_row(partnership_data2, paste0("Type of support given by partners, ", survey_year, " (all example leads)")),
  support28
)
head_rows <- which(final_table2$Partnerships == final_table2$Total)

# Create visual table
ar.2.8 <- flextable(final_table2) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  border_outer(part = "all", border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 1)) %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  bg(j = ~ `Total`, bg = "#c9daf8") %>%
  bg(j = as.character(survey_year), bg = "#F4CCCC") %>%
  bg(i = head_rows, bg = "#D9D9D9") %>%
  bold(i = head_rows, bold = TRUE) %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 0.6) %>%
  merge_v(j = ~ `Partnerships`) %>%
  merge_h(i = head_rows) %>%                                    # 2026 fix: heading text in one cell (was repeated in Total)
  merge_at(i = 2, j = 1:2) %>%  merge_at(i = 3, j = 1:2) %>%     # first-block rows have no region
  merge_at(i = 5, j = 1:2) %>%  merge_at(i = 6, j = 1:2) %>%  merge_at(i = 7, j = 1:2) %>%
  set_header_labels(Partnerships = "Partnerships or example lead", Region = "Region or type of support") %>%
  add_footer_row(
    # 2026 fix: no 2025 Annual Report page reference; explains why the regional block adds up to fewer examples
    values = notes("Partnerships in country-led examples, by type of partner and year of reporting in GAIN, and by region.",
                   "The first two blocks cover all country-led examples; the regional block covers country-led examples using the Recommendations only, so it adds up to fewer examples",
                   paste0("(in ", survey_year, ": ", sum(as.numeric(partnership_regions[[as.character(survey_year)]])), " of ",
                          partnership_data[[as.character(survey_year)]][partnership_data$`Partnership Type` == "All country-led examples"], ")."),
                   "Respondents can list more than one type of partner.",
                   "Asia and Oceania are shown together.",
                   paste0("The last block (new in GAIN ", survey_year, ") covers all examples reported in ", survey_year, " by example lead; the type of support given by each partner was first asked in ", survey_year,
                          " (\u2013: not asked), and ", n_support28, " examples with partners answered it. A partner can give both technical and financial support, so an example can be counted under both."),
                   note_leads,
                   "* The method for 2024 has been revised; figures differ from those published in 2025."),
    colwidths = ncol(final_table2)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.8: Overview of country-led examples with implementation partnerships, ", span(2021), ", and type of support given by partners in ", survey_year),   # 1 Dec 2026: 2.14.a merged   # 2026 fix: period shown
        props = fp_text(font.family = "Helvetica", font.size = 10)
      )
    )
  ) %>%
  fix_border_issues()

ar.2.8


if (bExport == 1){
  save_as_html(ar.2.8, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.8.html") 
}
