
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

# Step 4: Create FlexTable
# 1 Dec 2026: structure only; the look comes from gain_style() in AR.0.1
ar.1.6 <- flextable(regional_data_combined) %>%
  gain_style(
    caption = paste0("Table 1.6: Overall country-led examples by region, ", span(2021)),   # 2026 fix: period shown
    # 2026 fix: no 2025 Annual Report figure/page reference, no "replicated above"
    note = notes("Country-led examples using the Recommendations, and all country-led examples whether or not they used the Recommendations, by region and year of reporting in GAIN.",
                 "Asia and Oceania are shown together.")
  )

# Display the table
ar.1.6


if (bExport == 1){
  save_as_html(ar.1.6, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.1.6.html") 
}