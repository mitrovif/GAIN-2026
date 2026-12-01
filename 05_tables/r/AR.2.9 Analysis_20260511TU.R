
# ============================================================================================================
# AR.2.9: Mentions of Partnership Organizations in Country-Led Examples (AR: pg. 29)
# 1 Dec 2026 (review note): Tables 2.14.b (partners giving financial support) and 2.14.c (partners giving technical
# support) are merged into this table as three 2026 columns: named as a partner, named as giving financial support,
# named as giving technical support. These use the 2026 partner roster (PRO18_p1..p8 with PRO18_fin / PRO18_tech)
# and the shared name harmonisation in AR.2.14.0 (partner_map14 / harmonise14, sourced before this script).
# The year columns 2021-2026 keep the keyword search on the partner list (PRO18) used since 2021, so published
# figures do not change. Partners outside the five tracked since 2021 are added when they are among the ten most
# often named for financial or for technical support (as in the former 2.14.b and 2.14.c); their year columns show a dash.
# ============================================================================================================

library(dplyr)
library(tidyr)
library(flextable)
library(stringr)

# Load dataset
file_path <- file.path(working_dir, "analysis_ready_group_roster.xlsx")
group_roster <- read.xlsx(file_path)

# Step 1: Partnerships Table (based on PRO18)
partnership_summary <- group_roster %>%
  group_by(ryear, PRO18) %>%
  summarise(Count = n(), .groups = 'drop') %>%
  pivot_wider(names_from = ryear, values_from = Count, values_fill = 0) %>%
  mutate(Total = rowSums(across(where(is.numeric))))


# List of terms to sum
terms_to_count <- c("UNHCR", "IOM", "JDC", "UNFPA", "World Bank")

# Function to sum the year values for each term in PRO18 using regex
sum_mentions <- function(term) {
  # Define the regex pattern to match the term, considering different punctuations and spaces around it
  regex_term <- paste0("\\b", term, "\\b")  # Match the exact term as a word (boundary)
  
  # Sum the year values for rows that match the term in PRO18, excluding NA values in PRO18
  partnership_summary %>%
    filter(!is.na(PRO18)) %>%  # Exclude rows with NA in PRO18
    mutate(term_match = str_detect(PRO18, regex(regex_term, ignore_case = TRUE))) %>% # Check if term is in PRO18
    filter(term_match) %>%  # Only keep rows where the term is found in PRO18
    summarise(across(`2021`:`2026`, sum, na.rm = TRUE)) %>% # Sum the values for each year
    mutate(Organization = paste("Mentions of", term)) # Add term label
}



contr_df <- group_roster %>%
  mutate(
    b_UNHCR     = as.integer(str_detect(PRO18, regex("\\bUNHCR\\b", ignore_case = TRUE))),
    b_IOM       = as.integer(str_detect(PRO18, regex("\\bIOM\\b", ignore_case = TRUE))),
    b_JDC       = as.integer(str_detect(PRO18, regex("\\bJDC\\b", ignore_case = TRUE))),
    b_UNFPA     = as.integer(str_detect(PRO18, regex("\\bUNFPA\\b", ignore_case = TRUE))),
    b_WorldBank = as.integer(str_detect(PRO18, regex("\\bWorld Bank\\b", ignore_case = TRUE)))
  ) %>% 
  select(pindex2, year, PRO18, b_UNHCR, b_IOM, b_JDC, b_UNFPA, b_WorldBank, g_conled) %>% 
  group_by(g_conled, year, b_UNHCR, b_IOM, b_JDC, b_UNFPA, b_WorldBank) %>% 
  tally()



test <- contr_df %>% 
  group_by(year) %>% 
  summarise(s_UNHCR     = sum(b_UNHCR, na.rm = T),
            s_IOM       = sum(b_IOM, na.rm = T),
            s_JDC       = sum(b_JDC, na.rm = T),
            s_UNFPA     = sum(b_UNFPA, na.rm = T),
            s_WorldBank = sum(b_WorldBank, na.rm = T)) %>% t()

# if (bExport == 10){
#   write.xlsx(contr_df, 'contr_table_2_8.xlsx')
# }

contr <- group_roster %>% 
  group_by(PRO18) %>% 
  tally()

# Sum mentions for each term
sums <- lapply(terms_to_count, sum_mentions)

# Combine the sums into a single data frame
mention_counts <- bind_rows(sums)

# Print the final sums
mention_counts <- mention_counts %>%
  select(c("Organization", "2021", "2022", "2023", "2024", "2025", "2026")) %>%
  mutate(Total = rowSums(across(c(`2021`, `2022`, `2023`, `2024`, `2025`, `2026`)), na.rm = TRUE)) %>%
  # 2026 fix: rows ranked by the survey-year count (total as tie-break), as the footnote says
  arrange(desc(.data[[as.character(survey_year)]]), desc(Total)) %>%
  # 2026 fix: organization names spelled out on first use
  mutate(Organization = recode(Organization,
    "Mentions of UNHCR"      = "United Nations High Commissioner for Refugees (UNHCR)",
    "Mentions of IOM"        = "International Organization for Migration (IOM)",
    "Mentions of JDC"        = "Joint Data Center on Forced Displacement (JDC)",
    "Mentions of UNFPA"      = "United Nations Population Fund (UNFPA)",
    "Mentions of World Bank" = "World Bank")) %>%
  rename(`Partner organization mentioned` = "Organization")

# ---- 2026 columns: named as a partner / financial support / technical support (former Tables 2.14.b and 2.14.c) ----
sup29_roster <- group_roster %>% filter(year == survey_year)
sup29_long <- bind_rows(lapply(1:8, function(k) tibble(
  ex   = seq_len(nrow(sup29_roster)),
  g_conled = sup29_roster$g_conled,
  name = sup29_roster[[paste0("PRO18_p", k)]],
  fin  = sup29_roster[[paste0("PRO18_fin", k)]],
  tech = sup29_roster[[paste0("PRO18_tech", k)]]
))) %>% filter(!is.na(name), str_squish(name) != "")
sup29_long$partners <- lapply(sup29_long$name, harmonise14)
sup29_long <- sup29_long %>%
  mutate(partner = lapply(partners, function(p) if (length(p)) p else lab_other14b)) %>%
  tidyr::unnest(partner)
sup29_counts <- sup29_long %>% group_by(partner) %>%
  # country-led counts first: summarise() would otherwise see the summarised fin / tech
  summarise(named = n_distinct(ex),
            fin_c = n_distinct(ex[fin %in% 1 & g_conled %in% 1]), tech_c = n_distinct(ex[tech %in% 1 & g_conled %in% 1]),
            fin = n_distinct(ex[fin %in% 1]), tech = n_distinct(ex[tech %in% 1]), .groups = "drop")
# ten most often named for each type of support, ranked as in the former 2.14.b / 2.14.c (total, then country-led, then name)
top29 <- function(col) sup29_counts %>% filter(partner != lab_other14b, .data[[col]] > 0) %>%
  arrange(desc(.data[[col]]), desc(.data[[paste0(col, "_c")]]), partner) %>% head(10) %>% pull(partner)
tracked29 <- mention_counts$`Partner organization mentioned`
stopifnot(all(tracked29 %in% names(partner_map14)))
extra29 <- setdiff(union(top29("fin"), top29("tech")), tracked29)
shown29 <- c(tracked29, extra29)
other29 <- sup29_long %>% filter(!partner %in% shown29)
n_other_names29 <- n_distinct(c(norm_other14(other29$name[other29$partner == lab_other14b]),
                                unique(other29$partner[other29$partner != lab_other14b])))
cnt29 <- function(p) { r <- sup29_counts %>% filter(partner == p); if (nrow(r) == 0) c(0, 0, 0) else c(r$named, r$fin, r$tech) }
sup_cols29 <- c("Named as a partner, 2026", "Named as giving financial support, 2026", "Named as giving technical support, 2026")
names(sup_cols29) <- c("named", "fin", "tech")
sup_cols29 <- gsub("2026", as.character(survey_year), sup_cols29)

yrs29 <- c("2021", "2022", "2023", "2024", "2025", "2026")
tab29_top <- mention_counts %>% mutate(across(all_of(c(yrs29, "Total")), as.character))
for (k in names(sup_cols29)) tab29_top[[sup_cols29[[k]]]] <- as.character(sapply(tracked29, function(p) cnt29(p)[match(k, names(sup_cols29))]))
extra_tab29 <- tibble(`Partner organization mentioned` = extra29)
for (y in c(yrs29, "Total")) extra_tab29[[y]] <- rep("\u2013", length(extra29))
for (k in names(sup_cols29)) extra_tab29[[sup_cols29[[k]]]] <- as.character(sapply(extra29, function(p) cnt29(p)[match(k, names(sup_cols29))]))
extra_tab29 <- extra_tab29 %>% arrange(desc(as.numeric(.data[[sup_cols29[["named"]]]])), `Partner organization mentioned`)
base29 <- function(lab, d) {
  out <- tibble(`Partner organization mentioned` = lab)
  for (y in c(yrs29, "Total")) out[[y]] <- "\u2013"
  out[[sup_cols29[["named"]]]] <- as.character(n_distinct(d$ex))
  out[[sup_cols29[["fin"]]]]   <- as.character(n_distinct(d$ex[d$fin %in% 1]))
  out[[sup_cols29[["tech"]]]]  <- as.character(n_distinct(d$ex[d$tech %in% 1]))
  out
}
lab_other29 <- paste0("Other partners (", n_other_names29, ")")
lab_base29  <- "Examples naming at least one partner"
table29 <- bind_rows(tab29_top, extra_tab29, base29(lab_other29, other29), base29(lab_base29, sup29_long))
total_row29 <- nrow(table29)

# Check figures: the base row equals the examples with at least one financial / technical partner (former 2.14.b / 2.14.c)
stopifnot(as.numeric(table29[[sup_cols29[["fin"]]]][total_row29])  == sum(sup29_roster$PRO18_any_fin == 1, na.rm = TRUE),
          as.numeric(table29[[sup_cols29[["tech"]]]][total_row29]) == sum(sup29_roster$PRO18_any_tech == 1, na.rm = TRUE))

# Step 3: Create FlexTables
# Styling Variables
section_header_color <- "#f3f3f3"  # Light grey for section headers

# Create FlexTable with Styling for specific orgs mentioned
ar.2.9 <- flextable(table29) %>%
  theme_vanilla() %>%  # Base theme
  fontsize(size = 10, part = "all") %>%  # Set font size
  border_outer(part = "all", border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 1)) %>%
  bold(part = "header") %>%  # Bold the header
  bg(part = "header", bg = "#4cc3c9") %>%  # Set header background color
  bg(j = ~ `Total`, bg = "#c9daf8") %>%
  bg(j = as.character(survey_year), bg = "#F4CCCC") %>%
  bg(j = unname(sup_cols29), bg = "#F4CCCC") %>%
  bold(i = total_row29, part = "body") %>%
  autofit() %>%  # Auto-adjust column widths
  set_table_properties(layout = "autofit", width = 1) %>%  # Adjust table sizing (1 Dec 2026: wider, three columns added)
  add_footer_row(
    # 2026 fix: no 2025 Annual Report page reference; says what is counted (all examples, not only country-led:
    # the code has never filtered on g_conled, also in the 2025 edition)
    values = notes("Number of examples with partnerships whose list of partners mentions each organization, by year of reporting in GAIN.",
                   "All example leads are included. Rows are ranked by the", paste0(survey_year), "count.",
                   "Mentions in languages other than English are included since the 2025 edition.",
                   paste0("The last three columns (new in GAIN ", survey_year, ", formerly Tables 2.14.b and 2.14.c) count the examples reported in ", survey_year,
                          " that name the organization in the list of partners, and those in which it was reported to give financial or technical support; an example is counted once per organization, and a partner can give both types of support."),
                   "They use the partner names entered one by one, harmonised across languages and acronyms (for example, ACNUR is counted as UNHCR and Banque Mondiale as World Bank), so they can differ from the year columns, which search the full list of partners for the acronym.",
                   paste0("Organizations below the first five are those among the ten most often named for financial or for technical support in ", survey_year,
                          " (ties ranked by the number of country-led examples); they were not counted in earlier years (\u2013). Other partners groups the remaining ", n_other_names29,
                          " partner names, each example counted once. The last row counts the examples that name at least one partner.")),
    colwidths = ncol(table29)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.9: Mentions of partner organizations in examples with partnerships, ", span(2021), ", and partners named as giving financial or technical support in ", survey_year),   # 1 Dec 2026: 2.14.b and 2.14.c merged   # 2026 fix: says what is counted and the period
        props = fp_text(font.family = "Helvetica", font.size = 10)
      )
    )
  ) %>%
  fix_border_issues()

ar.2.9


if (bExport == 1){
  save_as_html(ar.2.9, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.9.html") 
}