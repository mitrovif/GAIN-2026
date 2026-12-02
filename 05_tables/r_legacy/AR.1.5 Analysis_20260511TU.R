# ============================================================================================================
# AR.1.5: Countries Reporting IRRS, IRIS and IROSS Implementation Examples, by Region and Year, with Cumulative
#         Totals, 2021-[YEAR] (Not in AR)
# 1 Dec 2026 (Filip, B3): Tables 1.5 (countries by region and year) and 1.7.a (countries by year and cumulative)
# are merged into this one table; 1.7.a is removed (1.7.b keeps its number).
# Definitions, unchanged from the two old tables: country-led examples (g_conled == 1) that report using the
# Recommendations (PRO09 == 1), counted by country (mcountry) in the year they were reported in GAIN (ryear, or
# year where ryear is missing, as 1.7.a). Regions follow the shared rule gain_region() in AR.0.1.
# Rows:  countries reporting in the year, by region and in total (= old 1.5 and the 1.7.a "countries that year" row);
#        new countries in the year, i.e. reporting such an example for the first time (by region and in total);
#        countries cumulative since 2021 and the number of examples (= old 1.7.a rows).
# Columns: 2021 to [YEAR], then distinct countries over the whole period. The old 1.5 Total column (countries
# added across years, so a country reporting in several years was counted several times) is replaced by it.
# ============================================================================================================

yrs15 <- 2021:survey_year
yr_cols15 <- as.character(yrs15)
cum_col15 <- paste0("Cumulative ", span(2021))   # 2 Dec 2026 (Filip): the examples row has its total here too

base15 <- group_roster %>%
  mutate(across(c(year, ryear, g_conled, PRO09), ~ suppressWarnings(as.numeric(.x))),
         yr = coalesce(ryear, year)) %>%
  filter(g_conled == 1, PRO09 == 1, !is.na(mcountry), yr %in% yrs15) %>%
  mutate(Region = gain_region(egriss_region))

region_order15 <- c("Africa", "Americas", "North America", "South America", "Asia and Oceania", "Europe", "Middle East")
regions15 <- c(intersect(region_order15, unique(base15$Region)), sort(setdiff(unique(base15$Region), region_order15)))

# first year in which each country reported such an example
first15 <- base15 %>% group_by(mcountry) %>% summarise(first_yr = min(yr), Region = first(Region), .groups = "drop")

row15 <- function(label, d, d_first) {
  vals <- sapply(yrs15, function(y) n_distinct(d$mcountry[d$yr == y]))
  tibble(Region = label, !!!setNames(as.list(as.integer(vals)), yr_cols15), !!cum_col15 := as.integer(n_distinct(d$mcountry)))
}
new_row15 <- function(label, f) {
  vals <- sapply(yrs15, function(y) sum(f$first_yr == y))
  tibble(Region = label, !!!setNames(as.list(as.integer(vals)), yr_cols15), !!cum_col15 := as.integer(nrow(f)))
}

head_year15 <- "Countries reporting in the year"
head_new15  <- "New countries in the year (reporting for the first time)"
head_all15  <- "All regions"
lab_cum15   <- "Countries, cumulative since 2021"
lab_ex15    <- "Examples (country-led, using the Recommendations)"

block_year15 <- bind_rows(lapply(regions15, function(r) row15(r, base15 %>% filter(Region == r))), row15("Total", base15))
block_new15  <- bind_rows(lapply(regions15, function(r) new_row15(r, first15 %>% filter(Region == r))), new_row15("Total", first15))
cum15 <- tibble(Region = lab_cum15,
                !!!setNames(as.list(as.integer(sapply(yrs15, function(y) n_distinct(base15$mcountry[base15$yr <= y])))), yr_cols15),
                !!cum_col15 := as.integer(n_distinct(base15$mcountry)))
ex15 <- tibble(Region = lab_ex15,
               !!!setNames(as.list(as.integer(sapply(yrs15, function(y) sum(base15$yr == y)))), yr_cols15),
               !!cum_col15 := as.integer(nrow(base15)))   # 2 Dec 2026 (Filip): all examples 2021-2026 (not distinct countries)

hd15 <- function(text) heading_row(block_year15 %>% mutate(across(everything(), as.character)), text)
chr15 <- function(d) d %>% mutate(across(everything(), as.character))
final_unique_country_table <- bind_rows(
  hd15(head_year15), chr15(block_year15),
  hd15(head_new15),  chr15(block_new15),
  hd15(head_all15),  chr15(bind_rows(cum15, ex15))
) %>% mutate(across(everything(), ~ ifelse(is.na(.x), "", .x)))

head_rows15  <- which(final_unique_country_table$Region %in% c(head_year15, head_new15, head_all15))
total_rows15 <- which(final_unique_country_table$Region %in% c("Total", lab_cum15))

# Checks (the old tables): the yearly Total row must equal the old 1.5 Total row and the 1.7.a "countries that
# year" row; the cumulative row the 1.7.a cumulative row; new countries add up to the cumulative count
stopifnot(all(cumsum(unlist(block_new15[block_new15$Region == "Total", yr_cols15])) == unlist(cum15[, yr_cols15])))
contr15 <- list(year_total = block_year15 %>% filter(Region == "Total"), new_total = block_new15 %>% filter(Region == "Total"),
                cumulative = cum15, examples = ex15)

# Beautify and create FlexTable for Word (house style as the old 1.5 and 2.12.b: teal header, current year pink,
# distinct-countries column blue, heading rows grey, total rows dark blue)
ar.1.5 <- flextable(final_unique_country_table) %>%
  theme_vanilla() %>%
  bold(part = "header") %>%
  bg(part = "header", bg = primary_color) %>%
  color(part = "header", color = "black") %>%
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%
  bg(bg = "#c9daf8", j = cum_col15) %>%
  merge_h(i = head_rows15) %>%
  bg(bg = "#D9D9D9", i = head_rows15) %>%
  bold(i = head_rows15, part = "body") %>%
  bg(i = total_rows15, bg = secondary_color) %>%
  color(i = total_rows15, color = "white") %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(border = fp_border(color = "gray", width = 0.5)) %>%
  set_table_properties(width = 0.5, layout = "autofit") %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  add_footer_row(
    values = notes(
      "Countries with at least one country-led example using the Recommendations (IRRS, IRIS or IROSS), by region and year of reporting in GAIN.",
      "Country-led examples are led by a national statistical office or another part of the national statistical system.",
      "A country is counted once a year, however many examples it reported, so country counts differ from the example counts in Table 1.6.",
      paste0("New countries in the year: countries reporting such an example for the first time since 2021. ",
             "For countries, the last column counts each country once over ", span(2021), ", so it equals the sum of the new countries; ",
             "the cumulative row counts the distinct countries from 2021 to each year. For examples, the last column is the total for ", span(2021), "."),
      "Asia and Oceania are shown together."),
    colwidths = ncol(final_unique_country_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 1.5: Countries reporting IRRS, IRIS and IROSS implementation examples, by region and year, with cumulative totals, ", span(2021)),
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  ) %>%
  fix_border_issues()

# Display Table
ar.1.5

if (bExport == 1){
  save_as_html(ar.1.5, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.1.5.html")
}
