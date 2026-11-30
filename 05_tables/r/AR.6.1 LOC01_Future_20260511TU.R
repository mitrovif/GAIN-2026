
# =============================================================================================================
# AR.6.1: Future Examples Using Main Type of Data Source or Tool by Implementation Group (AR: Figure 7, pg. 31)
# =============================================================================================================

group_roster_file2 <- file.path(working_dir, "analysis_ready_group_roster2.xlsx")
group_roster2 <- read.xlsx(group_roster_file2)

fpr05_columns <- grep("^FPR05", names(group_roster2), value = TRUE)

sapply(group_roster2[, fpr05_columns], class)
group_roster2 <- group_roster2 %>%
  mutate(across(all_of(fpr05_columns), ~ as.numeric(.)))

contr <- group_roster2 %>% 
  group_by(LOC01, FPR05) %>% 
  tally()

contr <- group_roster2 %>% 
  filter(is.na(LOC01)) %>% 
  dplyr::select(pindex2)

# Step 1: Create the Source column and count the number of times each source is used
source_summary <- group_roster2 %>%
  mutate(
    `Future Example Source` = case_when(
      FPR05 == 11 ~ "Survey",
      # 2026 fix: sentence case labels
      FPR05 == 12 ~ "Administrative data",
      FPR05 == 13 ~ "Census",
      FPR05 == 14 ~ "Data integration",
      FPR05 == 15 ~ "Non-traditional",
      FPR05 == 16 ~ "Strategy",
      FPR05 == 17 ~ "Guidance/toolkit",
      FPR05 == 18 ~ "Workshop/training",
      FPR05 == 96 ~ "Other",
      TRUE ~ "Unknown"),
      `Reported for` = case_when(
        # 2026 fix: house lead labels (country-led, institution-led, CSO-led or other)
        LOC01 == 1 ~ lab_country,
        LOC01 == 2 ~ lab_inst,
        LOC01 == 3 ~ lab_cso,
        TRUE ~ "Unknown"
    )
  ) %>%
  group_by(`Reported for`, `Future Example Source`) %>% 
  summarise(n = n()) %>% 
  rename(`Future Examples (2026/2027)` = n) %>%
  ungroup()

# 2026 fix: leads in the house order and a Total row per lead (as in Tables 1.3 and 2.1); the overall total is in the footnote
fut_levels <- c("Survey", "Census", "Administrative data", "Data integration", "Non-traditional", "Strategy",
                "Guidance/toolkit", "Workshop/training", "Other", "Unknown", "Total")
lead_tot61 <- source_summary %>% group_by(`Reported for`) %>%
  summarise(`Future Examples (2026/2027)` = sum(`Future Examples (2026/2027)`), .groups = "drop") %>%
  mutate(`Future Example Source` = "Total")
source_summary <- bind_rows(source_summary, lead_tot61) %>%
  arrange(factor(`Reported for`, levels = c(lab_country, lab_inst, lab_cso, "Unknown")),
          factor(`Future Example Source`, levels = fut_levels))
tot_rows61 <- which(source_summary$`Future Example Source` == "Total")
n_future61 <- sum(lead_tot61$`Future Examples (2026/2027)`)


# Create a FlexTable for Word
ar.6.1 <- flextable(source_summary) %>%
  theme_booktabs() %>%
  bold(part = "header") %>%
  bg(bg = "#c9daf8", j = ~ `Future Examples (2026/2027)`) %>%  # Highlight the Count column
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(border = fp_border(color = "gray", width = 0.5), part = "all") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  fontsize(size = 10, part = "all") %>%  # Set font size
  merge_v(j = "Reported for") %>%
  bg(i = tot_rows61, bg = "#3B71B3") %>% color(i = tot_rows61, color = "white", part = "body") %>%   # 2026 fix: Total rows
  set_header_labels(`Reported for` = "Example lead", `Future Example Source` = "Main data source or tool",
                    `Future Examples (2026/2027)` = "Future examples (2026/2027)") %>%   # 2026 fix: sentence case
  autofit() %>%
  add_footer_row(
    values = paste0(
      # 2026 fix: no 2025 Annual Report page reference or "replicated above"
      notes("Future examples planned for 2026 and 2027, by example lead and main data source or tool.",
            "Each future example is counted once, under its main data source or tool.",
            paste0("In total, ", n_future61, " future examples were reported."))
    ),
    colwidths = ncol(source_summary)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        "Table 6.1: Future examples using main type of data source or tool by implementation group",
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )



ar.6.1         


if (bExport == 1){
  save_as_html(ar.6.1, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.6.1.html") 
}
