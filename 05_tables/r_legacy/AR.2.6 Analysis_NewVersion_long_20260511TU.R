# ============================================================================================================
# AR.2.6: Overview of Examples Facing Challenges with Implementation, Including Types of Challenges Faced in [YEAR] (AR: Figure 6, pg. 29)
# ============================================================================================================

library(flextable)
library(dplyr)
library(tidyr)

# Custom Colors
header_color <- "#4cc3c9"      # Light Blue Header
gray_highlight <- "#D9D9D9"   # Gray for Key Rows
border_style <- fp_border(color = "black", width = 1)

# PRO19 Responses - Transposed and with Labels

response_labels <- c(
  "Challenges faced" = "Challenges faced",
  "No challenges faced" = "No challenges faced",
  "No response on challenges or don't know" = "No response on challenges or don't know"
)

pro19_summary <- group_roster %>%
  filter(ryear %in% c(2024, 2025, 2026)) %>%
  # filter(ryear %in% c(2024, 2025, 2026), g_conled == 1) %>%
  # filter(ryear %in% c(2024, 2025, 2026), g_conled == 1, PRO09 == 1) %>%
  select(ryear, PRO19) %>%
  mutate(Response = case_when(
    PRO19 == 2 | PRO19 == "NO" ~ "No challenges faced",
    PRO19 == 1 | PRO19 == "YES" ~ "Challenges faced",
    PRO19 == 9 | PRO19 == "NO RESPONSE" ~ "No response on challenges or don't know",
    PRO19 == 8 | PRO19 == "DON'T KNOW" ~ "No response on challenges or don't know",
    is.na(PRO19) ~ "No response on challenges or don't know",
    TRUE ~ as.character(PRO19)
  )) %>%
  mutate(Response = recode(Response, !!!response_labels)) %>%
  group_by(Response, ryear) %>%
  summarize(Count = n(), .groups = 'drop') %>%
  complete(Response = names(response_labels), ryear = c(2024, 2025, 2026), fill = list(Count = 0)) %>%
  pivot_wider(names_from = ryear, values_from = Count) %>%
  mutate(Total = rowSums(across(c(`2024`, `2025`, `2026`)), na.rm = TRUE))

pro19_summary <- pro19_summary %>%
  mutate(`Example Lead` = 'Overall', .before = Response) %>% 
  mutate(across(c(`2024`, `2025`, `2026`), as.character)) %>%  # Convert to character for compatibility
  rename(`Challenges in Example Implementation` = Response) 

# Version 2 review (Filip's comment on V4, 1 Dec 2026): the first block is also counted for country-led and institution-led
# examples (CSO-led or other included, as in the types block), not only overall
p19_lead <- function(d, lead_label) {
  d %>% filter(ryear %in% c(2024, 2025, 2026)) %>% select(ryear, PRO19) %>%
    mutate(Response = case_when(PRO19 == 2 | PRO19 == "NO" ~ "No challenges faced", PRO19 == 1 | PRO19 == "YES" ~ "Challenges faced",
                                TRUE ~ "No response on challenges or don't know")) %>%
    group_by(Response, ryear) %>% summarize(Count = n(), .groups = 'drop') %>%
    complete(Response = names(response_labels), ryear = c(2024, 2025, 2026), fill = list(Count = 0)) %>%
    pivot_wider(names_from = ryear, values_from = Count) %>%
    mutate(Total = rowSums(across(c(`2024`, `2025`, `2026`)), na.rm = TRUE),
           Response = factor(Response, levels = names(response_labels))) %>% arrange(Response) %>%
    mutate(Response = as.character(Response), `Example Lead` = lead_label, .before = Response) %>%
    mutate(across(c(`2024`, `2025`, `2026`), as.character)) %>%
    rename(`Challenges in Example Implementation` = Response)
}
pro19_summary <- bind_rows(pro19_summary,
                           p19_lead(filter(group_roster, g_conled == 1), lab_country),
                           p19_lead(filter(group_roster, g_conled %in% c(2, 3)), lab_inst))


# Challenges Reported (Figure 9) - Transposed and with Labels
challenge_labels <- c(
  "PRO20.A" = "Non-response bias",
  "PRO20.B" = "Sampling errors",
  "PRO20.C" = "Identification of populations",
  "PRO20.D" = "Data confidentiality and privacy",
  "PRO20.E" = "Resource constraints",
  "PRO20.F" = "Political issues",
  "PRO20.G" = "Safety concerns",
  "PRO20.H" = "Timeliness and data quality",
  "PRO20.I" = "Limited technical capacity",
  "PRO20.J" = "Lack of accessible guidance",
  "PRO20.K" = "No suitable sampling frame",   # 2026 fix: new 2026 option; without a label these rows showed values but no label
  "PRO20.X" = "Other",
  "PRO20.Z" = "Don't know"
)

challenges_data <- group_roster %>%
  filter(ryear %in% c(2024, 2025, 2026)) %>%
  # filter(ryear %in% c(2024, 2025, 2026), g_conled == 1) %>%
  # filter(ryear %in% c(2024, 2025, 2026), g_conled == 1, PRO09 == 1) %>%
  select(ryear, g_conled, starts_with("PRO20.")) %>%
  pivot_longer(cols = starts_with("PRO20."), names_to = "Challenge", values_to = "Reported") %>%
  filter(Reported == 1) %>%
  mutate(Challenge = recode(Challenge, !!!challenge_labels),
         g_conled_name = ifelse(g_conled == 1, lab_country, 
                         ifelse(g_conled %in% c(2, 3), lab_inst, NA))) %>%
  group_by(Challenge, g_conled_name, ryear) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = c(ryear), values_from = Count, values_fill = list(Count = 0)) %>%
  mutate(Total = rowSums(across(c(`2024`, `2025`, `2026`)), na.rm = TRUE))

challenges_data <- challenges_data %>%
  rename("Challenges in Example Implementation" = Challenge,
         `Example Lead` = g_conled_name) %>%
  mutate(across(c(`2024`, `2025`, `2026`), as.character))  # Convert to character for compatibility



challenges_data <- challenges_data %>%
  mutate(
    `Challenges in Example Implementation` = factor(
      `Challenges in Example Implementation`,
      levels = c(
        "Non-response bias",
        "Sampling errors",
        "Identification of populations",
        "Data confidentiality and privacy",
        "Resource constraints",
        "Political issues",
        "Safety concerns",
        "Timeliness and data quality",
        "Limited technical capacity",
        "Lack of accessible guidance",
        "No suitable sampling frame",
        "Other",
        "Don't know"
      )
    )
  )


challenges_data <- challenges_data %>%
  mutate(
    `Example Lead` = factor(
      `Example Lead`,
      levels = c(lab_country, lab_inst)
    )
  )

challenges_data <- challenges_data %>%
  arrange(`Example Lead`, `Challenges in Example Implementation`)


#OVerall
challenges_data_overall <- group_roster %>%
  filter(ryear %in% c(2024, 2025, 2026)) %>%
  select(ryear, starts_with("PRO20.")) %>%
  pivot_longer(cols = starts_with("PRO20."), names_to = "Challenge", values_to = "Reported") %>%
  filter(Reported == 1) %>%
  mutate(Challenge = recode(Challenge, !!!challenge_labels)) %>%
  group_by(Challenge, ryear) %>%
  summarise(Count = n(), .groups = "drop") %>%
  pivot_wider(names_from = ryear, values_from = Count, values_fill = list(Count = 0)) %>%
  mutate(Total = rowSums(across(c(`2024`, `2025`, `2026`)), na.rm = TRUE))

challenges_data_overall <- challenges_data_overall %>%
  mutate(across(c(`2024`, `2025`, `2026`), as.character)) %>% # Convert to character for compatibility
  rename("Challenges in Example Implementation" = Challenge) %>%
  mutate(`Example Lead` = "Overall") #%>%
  # mutate(across(c(`2024`, `2025`, `2026`), as.character)) # Convert to character for compatibility
  

challenges_data_overall <- challenges_data_overall %>% 
  mutate(
  `Challenges in Example Implementation` = factor(
    `Challenges in Example Implementation`,
    levels = c(
      "Non-response bias",
      "Sampling errors",
      "Identification of populations",
      "Data confidentiality and privacy",
      "Resource constraints",
      "Political issues",
      "Safety concerns",
      "Timeliness and data quality",
      "Limited technical capacity",
      "Lack of accessible guidance",
      "No suitable sampling frame",
      "Other",
      "Don't know"
    )
  )
) %>%
  arrange(`Challenges in Example Implementation`)

# Combining Both Tables into One Stacked Table
# 2026 fix: section headings fill the whole row (merged below) instead of sitting in the second column;
# the empty "Overall" spacer row is gone
body_26 <- bind_rows(pro19_summary, challenges_data_overall, challenges_data) %>%
  mutate(across(everything(), as.character))
h1 <- heading_row(body_26, "Examples facing challenges")
h2 <- heading_row(body_26, "Types of challenge faced")
combined_data <- bind_rows(
  h1,
  pro19_summary %>% mutate(across(everything(), as.character)),
  h2,
  bind_rows(challenges_data_overall, challenges_data) %>% mutate(across(everything(), as.character))
)

# Identify row indices dynamically
highlight_rows <- which(combined_data$`Challenges in Example Implementation` %in% 
                          c("Examples facing challenges", "Types of challenge faced"))

# Create the flextable
ar.2.6 <- flextable(combined_data) %>%
  theme_vanilla() %>%
  
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%   
  bold(part = "header") %>%
  bg(i = highlight_rows, bg = gray_highlight, part = "body") %>% 
  merge_v(j = ~ `Example Lead`) %>%
  bg(part = "header", bg = header_color) %>%  # Light Blue Header
  bg(bg = "#c9daf8", j = ~ Total) %>%   # Highlight the Total column
  bg(bg = "#f4cccc", j = as.character(survey_year)) %>%   # Highlight the 2025 column
  bg(i = highlight_rows, bg = gray_highlight, part = "body") %>%  # Highlight Correct Rows
  merge_h(i = highlight_rows) %>% bold(i = highlight_rows, part = "body") %>%   # 2026 fix: one heading cell
  set_header_labels(`Example Lead` = "Example lead", `Challenges in Example Implementation` = "Challenge in implementation") %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%  # Outer Border for Entire Table
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 0.5)) %>%
  # merge_v(j = ~ `Example Lead`) %>% 
  autofit() %>%
  add_footer_row(
    # 2026 fix: no 2025 Annual Report figure/page reference, no "replicated above"
    values = notes("Examples that did or did not face challenges in implementation, and the types of challenge faced, by example lead and year of reporting in GAIN.",
                   "The question was first asked in 2023; the table shows 2024 onwards.", note_multi, note_inst_incl_cso)
    ,
    colwidths = ncol(combined_data)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  # Updated Caption
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.6: Overview of examples facing challenges with implementation, including types of challenges faced, ", span(2024)),   # 2026 fix: period shown
        props = fp_text(
          font.family = "Helvetica",
          font.size   = 10,
          italic      = FALSE
        )
      )
    )
  )%>%
  fix_border_issues()

# Version 2 review V4 (Filip, 2 Dec 2026: "use proposed version, lay out as other challenges table 2.7"):
# leads as columns, years and Total under each lead, as in Table 2.7
v4_long <- bind_rows(
  pro19_summary %>% mutate(across(everything(), as.character), block = "Examples facing challenges"),
  bind_rows(challenges_data_overall, challenges_data) %>% mutate(across(everything(), as.character), block = "Types of challenge faced")
) %>%
  mutate(across(c(`2024`, `2025`, `2026`, Total), as.numeric),
         `Challenges in Example Implementation` = as.character(`Challenges in Example Implementation`)) %>%
  rename(`Example lead` = `Example Lead`, `Challenge in implementation` = `Challenges in Example Implementation`)
ar.2.6 <- lead_wide_ft(v4_long, "Challenge in implementation", c("2024", "2025", "2026", "Total"),
  paste0("Table 2.6: Overview of examples facing challenges with implementation, including types of challenges faced, ", span(2024)),
  paste0("Examples that did or did not face challenges in implementation, and the types of challenge faced, by example lead and year of reporting in GAIN. ",
         "The question was first asked in 2023; the table shows 2024 onwards. Multiple-choice question for the types: an example can be counted in more than one row. ",
         "Institution-led examples include CSO-led or other examples. All examples: all examples."))

print(ar.2.6)


if (bExport == 1){
  save_as_html(ar.2.6, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.6.html") 
}