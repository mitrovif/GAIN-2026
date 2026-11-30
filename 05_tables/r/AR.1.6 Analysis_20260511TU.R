
# ============================================================================================================
# AR.1.6: Overall Country-Led Examples by Region in [YEAR] (Figure 4, pg. 26 in New Version of AR)
# ============================================================================================================

# Step 1: Extract Country-led Examples Using Recommendations
regional_data_using_recs <- group_roster %>%
  filter(PRO09 == 1, g_conled == 1) %>%
  rename(region = egriss_region) %>% 
  group_by(region, ryear) %>%
  summarise(count = n(), .groups = "drop") %>%
  pivot_wider(names_from = ryear, values_from = count, values_fill = 0) %>%
  mutate(`Example Lead` = "Country-led examples using the Recommendations")

# Step 2: Extract Overall Country-led Examples (Including those without use of recommendations)
regional_data_overall <- group_roster %>%
  filter(g_conled == 1) %>%
  rename(region = egriss_region) %>% 
  group_by(region, ryear) %>%
  summarise(count = n(), .groups = "drop") %>%
  pivot_wider(names_from = ryear, values_from = count, values_fill = 0) %>%
  mutate(`Example Lead` = "Overall country-led examples")

# Step 3: Combine both datasets
regional_data_combined <- bind_rows(regional_data_using_recs, regional_data_overall) %>%
  rename(Region = region) %>%
  select(`Example Lead`, Region, everything())  # Ensure correct column order

# Define your region mapping
region_map <- c(
  "Asia" = "Asia and Oceania",
  "Oceania" = "Asia and Oceania",
  "North America" = "Americas",
  "South America" = "Americas"
)

# Apply the mapping and summarize
regional_data_combined <- regional_data_combined %>%
  mutate(Region = gain_region(Region)) %>%   # 2026 fix: shared region rule (AR.0.1); region_map above had non-breaking spaces and no longer matched
  group_by(`Example Lead`, Region) %>%
  summarise(
    `2021` = sum(`2021`, na.rm = TRUE),
    `2022` = sum(`2022`, na.rm = TRUE),
    `2023` = sum(`2023`, na.rm = TRUE),
    `2024` = sum(`2024`, na.rm = TRUE),
    `2025` = sum(`2025`, na.rm = TRUE), `2026` = sum(`2026`, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Total = rowSums(select(., starts_with("20")))) # add total column

# 2026 fix: Total row for each lead group (house style, as Table 1.5)
regional_data_combined <- regional_data_combined %>%
  bind_rows(regional_data_combined %>% group_by(`Example Lead`) %>%
              summarise(across(c(starts_with("20"), Total), sum), .groups = "drop") %>% mutate(Region = "Total")) %>%
  arrange(factor(`Example Lead`, levels = c("Country-led examples using the Recommendations", "Overall country-led examples")), Region == "Total", Region) %>%
  rename(`Example lead` = `Example Lead`)

# Define border styles
highlight_border <- fp_border(color = "#3b71b3", width = 1.5)  # Blue for Graph Data section
default_border <- fp_border(color = "black", width = 1)  # Default black border for Overall section
header_color <- "#4cc3c9"  # Primary color for header row
header_border <- fp_border(color = "black", width = 1)  # Black border for header

# Step 4: Create FlexTable
ar.1.6 <- flextable(regional_data_combined) %>%
  theme_vanilla() %>%
  bold(part = "header") %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%  # Set font size 10 for body text
  merge_v(j = ~ `Example lead`) %>%  # Merge vertical cells for "Example Lead"
  autofit() %>%
  
  # Header Styling
  bg(part = "header", bg = header_color) %>%
  color(part = "header", color = "black") %>%  # Black font in header for better contrast
  border(part = "header", border.top = header_border, border.bottom = header_border) %>%  # Header Border
  
  # Apply blue border styling for "Country-led Example Using EGRISS Recommendations"
  border(i = which(regional_data_combined$`Example lead` == "Country-led examples using the Recommendations"), 
         border.top = highlight_border, 
         border.bottom = highlight_border) %>% 
  # border.left = highlight_border, 
  # border.right = highlight_border) %>%
  
  # Apply black border styling for "Overall Country-led Examples"
  border(i = which(regional_data_combined$`Example lead` == "Overall country-led examples"), 
         border.top = fp_border(color = "gray", width = 0.5), 
         border.bottom = fp_border(color = "gray", width = 0.5)) %>% 
  # border.left = fp_border(color = "gray", width = 0.5), 
  # border.right = fp_border(color = "gray", width = 0.5)) %>%
  
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  
  # Highlight Key Year Columns
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%
  bg(bg = "#c9daf8", j = ~ Total) %>%
  bg(i = ~ Region == "Total", bg = "#3B71B3") %>%                  # 2026 fix: Total rows as in Table 1.5
  color(i = ~ Region == "Total", color = "white", part = "body") %>%
  
  # Footer details
  add_footer_row(
    # 2026 fix: no 2025 Annual Report figure/page reference, no "replicated above"
    values = notes("Country-led examples using the Recommendations, and all country-led examples whether or not they used the Recommendations, by region and year of reporting in GAIN.",
                   "Asia and Oceania are shown together."),
    colwidths = ncol(regional_data_combined)  # Ensure footer spans full table width
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 1.6: Overall country-led examples by region, ", span(2021)),   # 2026 fix: period shown
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )%>%
  fix_border_issues()

# Display the table
ar.1.6


if (bExport == 1){
  save_as_html(ar.1.6, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.1.6.html") 
}