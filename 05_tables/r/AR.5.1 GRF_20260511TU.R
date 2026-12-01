# ============================================================================================================
# AR.5.1: Breakdown of GRF Pledges
# 1 Dec 2026 (review note): 2024 and 2025 are shown next to 2026, to compare. Each year uses the pledge-progress
# file of its GAIN round (one row per GRF pledge on statistical inclusion, with stage_final and source_pledge):
#   2024: EGRISS GAIN Survey 2024/10 Data/Analysis Ready Files/Statistical_Inclusion_Pledges_Updated.csv (region in 'region')
#   2025: EGRISS GAIN Survey 2025/10 Data/01 Analysis Ready Files/Stat_Inclusion_Pledges_Upd.xlsx (region in 'egriss_region')
#   2026: this round's Stat_Inclusion_Pledges_Upd.xlsx (working_dir)
# The same recodes are applied to every year (regions: North and South America shown as Americas; sentence case).
# Columns: for each year, pledges by stage (planning, in progress, fulfilled) and all pledges; "reported" (with a
# progress update) is the sum of the three stages, given in the footnote for the totals.
# Note (1 Dec 2026): the 2026 file is byte-identical to the 2025 file, so the 2025 and 2026 columns are the same
# until progress reported in GAIN 2026 or a newer GRF database extract is added by the cleaning; the footnote says so.
# ============================================================================================================

# Load necessary libraries
library(readxl)
library(dplyr)
library(flextable)

years51 <- c(survey_year - 2, survey_year - 1, survey_year)
files51 <- list(
  gain_hist_file(survey_year - 2, "10 Data", "Analysis Ready Files", "Statistical_Inclusion_Pledges_Updated.csv"),
  gain_hist_file(survey_year - 1, "10 Data", "01 Analysis Ready Files", "Stat_Inclusion_Pledges_Upd.xlsx"),
  file.path(working_dir, "Stat_Inclusion_Pledges_Upd.xlsx")
)
read51 <- function(f) if (grepl("\\.csv$", f)) read.csv(f, check.names = TRUE) else read.xlsx(f)

# Clean data: fill missing region or entity-type (same rules as the 2026 table)
clean51 <- function(d) {
  reg <- if ("egriss_region" %in% names(d)) d$egriss_region else d$region
  reg <- gsub("\u00a0", " ", reg)   # some files write region names with non-breaking spaces
  d %>% mutate(
    region                  = ifelse(is.na(reg), "Region or country not reported", reg),   # 2026 fix: sentence case
    region                  = case_when(str_detect(region, "America") ~ "Americas", TRUE ~ region),
    Submitting.Entity.Type  = ifelse(is.na(Submitting.Entity.Type), "Not reported", Submitting.Entity.Type),
    # 2026 fix: sentence case labels (counts unchanged)
    Submitting.Entity.Type  = recode(Submitting.Entity.Type, "Academics and Researchers" = "Academics and researchers",
                                     "Civil Society Organizations" = "Civil society organizations", "International Organizations" = "International organizations",
                                     "Private Sector Organizations" = "Private sector organizations", "Sports Organizations" = "Sports organizations"),
    source_lab              = case_when(source_pledge == 1 ~ "GRF Database", source_pledge == 2 ~ "GAIN Survey data", TRUE ~ "No data available")
  )
}
pledges51 <- lapply(files51, function(f) clean51(read51(f)))
names(pledges51) <- as.character(years51)
same_file51 <- identical(unname(tools::md5sum(files51[[2]])), unname(tools::md5sum(files51[[3]])))

# Counts for one year and one grouping column
stage51 <- function(d, by, yr) {
  d %>% group_by(Label = .data[[by]]) %>%
    summarise(p = sum(stage_final == "Planning stage", na.rm = TRUE), i = sum(stage_final == "In progress", na.rm = TRUE),
              f = sum(stage_final == "Fulfilled", na.rm = TRUE), t = n(), .groups = "drop") %>%
    rename_with(~ paste0(.x, "_", yr), c(p, i, f, t))
}
block51 <- function(by, levels_first = NULL) {
  out <- Reduce(function(a, b) full_join(a, b, by = "Label"),
                lapply(names(pledges51), function(y) stage51(pledges51[[y]], by, y)))
  out %>% mutate(across(-Label, ~ coalesce(.x, 0L)))
}
src51 <- block51("source_lab") %>% arrange(factor(Label, levels = c("GRF Database", "GAIN Survey data", "No data available")))
reg51 <- block51("region") %>% arrange(Label == "Region or country not reported", Label)
ent51 <- block51("Submitting.Entity.Type") %>% arrange(Label %in% c("Other", "Not reported"), Label)   # 2026 fix: Other and Not reported last
tot51 <- Reduce(function(a, b) bind_cols(a, b), lapply(names(pledges51), function(y) {
  d <- pledges51[[y]]
  tibble(p = sum(d$stage_final == "Planning stage", na.rm = TRUE), i = sum(d$stage_final == "In progress", na.rm = TRUE),
         f = sum(d$stage_final == "Fulfilled", na.rm = TRUE), t = nrow(d)) %>% rename_with(~ paste0(.x, "_", y))
})) %>% mutate(Label = "Total", .before = 1)

# Check figures: each block adds up to the total, year by year
for (b in list(src51, reg51, ent51)) stopifnot(all(colSums(b[, -1]) == unlist(tot51[1, -1])))

hd51 <- function(text) tot51[0, ] %>% add_row(Label = text)   # heading row: label only, counts empty
merged_summary <- bind_rows(
  hd51("Source"), src51,
  hd51("Region"), reg51,
  hd51("Pledge lead"), ent51,   # 2026 fix: sentence case
  tot51
)
head_rows51 <- which(merged_summary$Label %in% c("Source", "Region", "Pledge lead"))
total_row51 <- nrow(merged_summary)
reported51 <- sapply(names(pledges51), function(y) sum(unlist(tot51[1, paste0(c("p", "i", "f"), "_", y)])))

# Styling constants
section_header_color <- "#D9D9D9"
sub_labels51 <- c(p = "Planning stage", i = "Implementation (in progress)", f = "Completed (fulfilled)", t = "All pledges")
hdr51 <- setNames(as.list(c("Progress of Global Refugee Forum (GRF) pledges",
                            rep(unname(sub_labels51), length(years51)))), names(merged_summary))

# Create and style flextable -----------------------------------------------------------------------------

ar.5.1 <- flextable(merged_summary) %>%
  set_header_labels(values = hdr51) %>%
  add_header_row(values = c("", as.character(years51)), colwidths = c(1, rep(4, length(years51)))) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  align(part = "header", i = 1, align = "center") %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 0.5)) %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 1) %>%
  colformat_int(na_str = "") %>% colformat_num(na_str = "") %>%
  bg(j = paste0("t_", years51), bg = "#c9daf8", part = "body") %>%   # all pledges, each year
  bg(j = paste0(c("p", "i", "f"), "_", survey_year), bg = "#F4CCCC", part = "body") %>%   # current year
  bg(i = head_rows51, bg = section_header_color, part = "body") %>%
  bold(i = head_rows51, part = "body") %>%
  bg(i = total_row51, bg = "#3B71B3", part = "body") %>%
  color(i = total_row51, color = "white", part = "body") %>%
  bold(i = total_row51, part = "body") %>%
  # Footer
  add_footer_row(
    values = paste0(
      notes("Progress of GRF pledges on statistical inclusion, by source of the progress update, region of the pledge and type of pledge lead, as known at each GAIN round.",
            paste0("Pledges with a progress update (planning, in progress or fulfilled): ", paste0(reported51, " of ", unlist(tot51[1, paste0("t_", years51)]),
                   " in ", years51, collapse = "; "), "."),
            paste0("Each year uses the pledge file prepared for that GAIN round; the set of pledges differs slightly between years."),
            if (same_file51) paste0("No newer pledge-progress data were available for ", survey_year, ": the ", survey_year,
                                    " columns use the same file as ", survey_year - 1, " (GRF database extract of January ", survey_year,
                                    " and progress reported in GAIN ", survey_year - 1, "), so the two are the same.") else NULL,
            "North and South America are shown together as Americas.")
    ),
    colwidths = ncol(merged_summary)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 5.1: Update on implementation of GRF pledges on statistical inclusion, ", span(survey_year - 2)),   # 1 Dec 2026: 2024 and 2025 added
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10
        )
      )
    )
  ) %>%
  fix_border_issues()

# Display the table
print(ar.5.1)



if (bExport == 1){
  save_as_html(ar.5.1, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.5.1.html") 
}
