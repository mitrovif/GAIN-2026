# ============================================================================================================
# AR.1.7: Countries using the Recommendations (new in 2026, requested by Natalia Krynsky, Aug-Oct 2026)
#   ar.1.7.a  (merged into Table 1.5 on 1 Dec 2026) Countries using the Recommendations, by year and cumulative
#   ar.1.7.b  ... of which through census, national surveys or administrative data (workshops, trainings,
#             guidance, strategies and similar examples left out)
#   ar.1.7.c  (not built since 1 Dec 2026; see the regional profiles) Country profile for one group of countries
# Uses the analysis-ready example file (excluded examples already removed by the cleaning).
# 1 Dec 2026 (Filip): 1.7.a is merged into Table 1.5 (AR.1.5: by region and year, with cumulative totals) and is no
# longer built here. 1.7.c (country profile) is replaced by the one-page regional profiles in the print version
# (build_print2026.py, members in regional_bodies.csv); its code is kept below as a reference but not run.
# Only 1.7.b is built and exported.
# ============================================================================================================

library(dplyr)
library(tidyr)
library(flextable)
library(officer)

g17 <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx")) %>%
  mutate(across(c(year, ryear, g_conled, PRO09, starts_with("PRO08B."), starts_with("PRO07."), starts_with("PRO10.")), ~ suppressWarnings(as.numeric(.x))),
         yr = coalesce(ryear, year),
         egriss_region = gsub(" ", " ", egriss_region))
yrs <- 2021:survey_year
# house style of the GAIN tables (as AR.1.1): teal header, current year in pink, totals in blue, black outer border, 10pt, caption
style17 <- function(ft, caption, year_col = TRUE, total_cols = character()) {
  cols <- ft$col_keys
  ft <- ft %>% theme_vanilla() %>% fontsize(size = 10, part = "all") %>% bold(part = "header") %>% bg(part = "header", bg = primary_color) %>%
    border_outer(border = fp_border(color = "black", width = 2)) %>% border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5))
  if (year_col && as.character(survey_year) %in% cols) ft <- ft %>% bg(bg = "#f4cccc", j = as.character(survey_year), part = "body")
  for (tc in intersect(total_cols, cols)) ft <- ft %>% bg(bg = "#c9daf8", j = tc, part = "body")
  ft %>% set_caption(caption = as_paragraph(as_chunk(caption, props = fp_text(font.family = "Helvetica", font.size = 10)))) %>%
    set_table_properties(width = 1, layout = "autofit") %>% fix_border_issues()
}

# ---------- a and b: by year, unique and cumulative countries ----------
cum_table <- function(d, label) {
  per <- lapply(yrs, function(y) unique(d$mcountry[d$yr == y & !is.na(d$mcountry)]))
  cum <- Reduce(union, per, accumulate = TRUE)
  tibble(Measure = c(paste0("Examples (", label, ")"), "Countries that year", "Countries, cumulative since 2021"),
         !!!setNames(lapply(seq_along(yrs), function(i) c(sum(d$yr == yrs[i]), length(per[[i]]), length(cum[[i]]))), as.character(yrs)))
}
use_cl <- g17 %>% filter(g_conled == 1, PRO09 == 1)                           # country-led, using the Recommendations
stats_src <- use_cl %>% filter(PRO08B.A == 1 | PRO08B.B == 1 | PRO08B.C == 1)  # A survey, B administrative data, C census

# 1 Dec 2026: 1.7.a is now part of Table 1.5 (same definitions); kept as data only, not built or exported
ar.1.7.a.data <- cum_table(use_cl, "country-led, using the Recommendations")
if (FALSE) ar.1.7.a <- flextable(ar.1.7.a.data) %>% colformat_num(big.mark = "") %>% style17(paste0("Table 1.7.a: Countries using the Recommendations (country-led), by year and cumulative, ", span(2021))) %>%   # 2026 fix: en dash in title
  add_footer_lines(values = paste0("Country-led examples that report using the IRRS, IRIS or IROSS. Cumulative: distinct countries in any round from 2021 to that year. Source: GAIN Survey, ", span(2021), ".")) %>%
  fontsize(size = 7, part = "footer")   # 2026 fix: footnote 7pt like the other tables (was 11pt)

by_src <- function(col) sapply(yrs, function(y) n_distinct(use_cl$mcountry[use_cl$yr == y & use_cl[[col]] %in% 1 & !is.na(use_cl$mcountry)]))
by_src_cum <- function(col) n_distinct(use_cl$mcountry[use_cl[[col]] %in% 1 & !is.na(use_cl$mcountry)])
ar.1.7.b.data <- bind_rows(
  cum_table(stats_src, "census, survey or administrative data"),
  tibble(Measure = c("  of which census", "  of which national survey", "  of which administrative data"),
         !!!setNames(lapply(seq_along(yrs), function(i) c(by_src("PRO08B.C")[i], by_src("PRO08B.A")[i], by_src("PRO08B.B")[i])), as.character(yrs)))) %>%
  mutate(`All years` = c(nrow(stats_src), NA, n_distinct(stats_src$mcountry, na.rm = TRUE), by_src_cum("PRO08B.C"), by_src_cum("PRO08B.A"), by_src_cum("PRO08B.B")))
ar.1.7.b <- flextable(ar.1.7.b.data) %>% colformat_num(big.mark = "", na_str = "") %>% style17(paste0("Table 1.7.b: Countries using the Recommendations through census, national surveys or administrative data, ", span(2021)), total_cols = "All years") %>%
  add_footer_lines(values = paste0("Country-led examples using the Recommendations whose data sources include a census, a national survey or administrative data ",
                          "(any of the sources ticked; from 2021 to 2023 examples had no single main source). Examples that are only workshops, trainings, guidance or strategies are left out. ",
                          "A country can use more than one source, so the 'of which' rows do not add up. Source: GAIN Survey, ", span(2021), ".")) %>%
  fontsize(size = 7, part = "footer")   # 2026 fix: footnote 7pt

# ---------- c: country profile for a group of countries ----------
# 1 Dec 2026: no longer built (replaced by the regional one-page profiles in the print version). Kept as a reference.
if (FALSE) {
profile_name <- if (exists("profile_name")) profile_name else "Arab States"
profile_countries <- if (exists("profile_countries")) profile_countries else c(
  "Algeria", "Bahrain", "Comoros", "Djibouti", "Egypt", "Iraq", "Jordan", "Kuwait", "Lebanon", "Libya", "Mauritania", "Morocco",
  "Oman", "State of Palestine", "Qatar", "Saudi Arabia", "Somalia", "Sudan", "Syrian Arab Republic", "Tunisia", "United Arab Emirates", "Yemen")  # League of Arab States
src_txt <- function(d) {   # e.g. "Census, survey, administrative"
  s <- c(census = any(d$PRO08B.C == 1, na.rm = TRUE), survey = any(d$PRO08B.A == 1, na.rm = TRUE), administrative = any(d$PRO08B.B == 1, na.rm = TRUE))
  if (!any(s)) return("Not specified")
  x <- paste(names(s)[s], collapse = ", "); paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))
}
prof <- g17 %>% filter(mcountry %in% profile_countries)
ar.1.7.c.data <- prof %>% group_by(Country = mcountry) %>% group_modify(~ tibble(
  Examples = nrow(.x), `Country-led` = sum(.x$g_conled == 1, na.rm = TRUE),
  Refugees = sum(.x$PRO07.A == 1, na.rm = TRUE), IDPs = sum(.x$PRO07.B == 1, na.rm = TRUE), Stateless = sum(.x$PRO07.C == 1, na.rm = TRUE),
  IRRS = sum(.x$PRO09 == 1 & .x$PRO10.A == 1, na.rm = TRUE), IRIS = sum(.x$PRO09 == 1 & .x$PRO10.B == 1, na.rm = TRUE), IROSS = sum(.x$PRO09 == 1 & .x$PRO10.C == 1, na.rm = TRUE),
  `Data sources described` = src_txt(.x), `Latest year reported` = max(.x$yr, na.rm = TRUE))) %>% ungroup() %>% arrange(desc(Examples), Country)
ar.1.7.c.total <- ar.1.7.c.data %>% summarise(Country = "Total", across(Examples:IROSS, sum), `Data sources described` = "", `Latest year reported` = max(`Latest year reported`))
ar.1.7.c <- flextable(bind_rows(ar.1.7.c.data, ar.1.7.c.total)) %>% colformat_num(j = "Latest year reported", big.mark = "") %>% style17(paste0("Table 1.7.c: Country profile: ", profile_name, ", ", span(2021)), year_col = FALSE, total_cols = "Examples") %>% bold(i = nrow(ar.1.7.c.data) + 1) %>%
  add_footer_lines(values = paste0(profile_name, ": ", sum(ar.1.7.c.data$Examples), " GAIN examples from ", nrow(ar.1.7.c.data), " countries from 2021 to ", survey_year, ", ",
                          sum(ar.1.7.c.data$`Country-led`), " of them country-led. The IRRS, IRIS and IROSS columns count examples that report using that set of the Recommendations ",
                          "(an example can use more than one). Stateless: stateless persons; IDPs: internally displaced persons. Countries with no GAIN example are not listed. Source: GAIN Survey, ", span(2021), ".")) %>%
  fontsize(size = 7, part = "footer")   # 2026 fix: footnote 7pt, prose "from 2021 to 2026"
}   # end of the 1.7.c reference code (not run)

if (bExport == 1) {
  save_as_html(ar.1.7.b, path = file.path(output_dir, "ar.1.7.b.html"))
}
message("AR.1.7: ", tail(ar.1.7.a.data[[as.character(survey_year)]], 1), " countries cumulative (all country-led using the Recommendations, now in Table 1.5); ",
        ar.1.7.b.data$`All years`[3], " through census, survey or administrative data")
