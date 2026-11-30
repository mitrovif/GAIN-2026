# ============================================================================================================
# AR.2.14.b: Partners Most Often Named as Providing Financial Support in [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). For each 2026 example, the partners PRO18_p1..p8 whose PRO18_fin{k} == 1.
# Partner names are free text in several languages, so they are harmonised with the visible mapping below
# (case-insensitive regular expressions). A cell that names several known partners counts for each of them;
# a cell that matches none of them counts under "Other partners". Each example counts once per partner.
# ============================================================================================================

library(stringr)

fin_roster <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx")) %>%
  filter(year == survey_year)

# ---- Name harmonisation: partner shown in the table = pattern (case-insensitive) ---------------------------
# Order matters only for the JDC: its text ("World Bank-UNHCR Joint Data Center") is removed before the
# World Bank and UNHCR patterns are tried, so it is not also counted under them.
# \u escapes keep accented and Arabic letters independent of the R locale.
partner_map14 <- c(
  "Joint Data Center on Forced Displacement (JDC)" =
    "(world bank\\s*[-–/]?\\s*unhcr\\s*)?joint data cent(er|re)[a-z ]*|\\bJDC\\b",
  "World Bank" =
    "world bank|word bank|banque mondiale|banco mundial|\\bWB\\b|\\(BM\\)",
  "European Union (EU)" =
    "european union|unión europea|union européenne|union europeenne|\\bEU\\b|\\bUE\\b",
  "United Nations High Commissioner for Refugees (UNHCR)" =
    "unhcr|acnur|\\bHCR\\b|un refugee agency|high commissioner for refugees",
  "International Organization for Migration (IOM)" =
    "\\bIOM\\b|\\bOIM\\b|international organi[sz]ation for migration",
  "United Nations Population Fund (UNFPA)" =
    paste0("unfpa|fnuap|united nations population fund|fondo de poblaci(ó|o)n de las naciones unidas|",
           "صندوق الامم المتحدة للسكان"),
  "International Labour Organization (ILO)" =
    "\\bILO\\b|\\bOIT\\b|international labou?r organi[sz]ation",
  "United Nations Development Programme (UNDP)" =
    "\\bUNDP\\b|\\bPNUD\\b|united nations development programme",
  "United Nations Children's Fund (UNICEF)" =
    "unicef|fondo de las naciones unidas para la infancia",
  "Statistics Sweden" =
    "stat[a-z]*stics swe+den|\\bSCB\\b",
  "World Food Programme (WFP)" =
    "\\bWFP\\b|\\bPAM\\b|world food programme|programme alimentaire mondial",
  "Economic and Social Commission for Asia and the Pacific (ESCAP)" =
    "\\bESCAP\\b",
  "Deutsche Gesellschaft für Internationale Zusammenarbeit (GIZ)" =
    "\\bGIZ\\b"
)
lab_other14b <- "Other partners"

harmonise14 <- function(txt) {
  hits <- character(0)
  rest <- txt
  for (nm in names(partner_map14)) {
    rx <- regex(partner_map14[[nm]], ignore_case = TRUE)
    if (str_detect(rest, rx)) {
      hits <- c(hits, nm)
      if (grepl("JDC", nm)) rest <- str_remove_all(rest, rx)
    }
  }
  hits
}

# Normalised text of unmatched names, to count distinct other partners
norm_other14 <- function(x) {
  x <- tolower(str_squish(x))
  x <- str_remove(x, "^[-0-9.)\\s]+")
  x <- str_remove(x, "^the ")
  str_squish(x)
}

fin_long <- bind_rows(lapply(1:8, function(k) {
  tibble(
    ex       = seq_len(nrow(fin_roster)),
    g_conled = fin_roster$g_conled,
    name     = fin_roster[[paste0("PRO18_p", k)]],
    fin      = fin_roster[[paste0("PRO18_fin", k)]]
  )
})) %>%
  filter(fin %in% 1, !is.na(name), str_squish(name) != "")

fin_long$partners <- lapply(fin_long$name, harmonise14)
fin_long <- fin_long %>%
  mutate(partner = lapply(partners, function(p) if (length(p)) p else lab_other14b)) %>%
  tidyr::unnest(partner)

n_other_names14 <- fin_long %>% filter(partner == lab_other14b) %>% distinct(o = norm_other14(name)) %>% nrow()

# Examples per partner (an example counts once per partner), by lead
fin_counts <- fin_long %>%
  distinct(ex, g_conled, partner) %>%
  group_by(partner) %>%
  summarise(
    c = sum(g_conled == 1), i = sum(g_conled == 2), o = sum(g_conled == 3), Total = n(),
    .groups = "drop"
  )

known14 <- fin_counts %>%
  filter(partner != lab_other14b) %>%
  arrange(desc(Total), desc(c), partner)
top14   <- head(known14, 10)
rest14  <- known14 %>% slice(-(1:min(10, n())))

# Other partners = unmatched names plus known partners outside the top 10, counted once per example
other_ex14 <- fin_long %>%
  filter(partner == lab_other14b | partner %in% rest14$partner) %>%
  distinct(ex, g_conled)
n_other14 <- n_other_names14 + nrow(rest14)
other_row14 <- tibble(
  partner = paste0(lab_other14b, " (", n_other14, ")"),
  c = sum(other_ex14$g_conled == 1), i = sum(other_ex14$g_conled == 2), o = sum(other_ex14$g_conled == 3),
  Total = nrow(other_ex14)
)

# Partners outside the top 10 with the same count as the 10th (ties at the cut-off), named in the note
tied14 <- if (nrow(top14) == 10) rest14 %>% filter(Total == top14$Total[10]) else rest14[0, ]
short14 <- function(x) ifelse(grepl("\\(([A-Z]+)\\)$", x), sub(".*\\(([A-Z]+)\\)$", "\\1", x), x)
num_words14 <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")
in_words14 <- function(n) ifelse(n >= 1 & n <= 9, num_words14[pmax(n, 1)], as.character(n))
and_list14 <- function(x) if (length(x) <= 1) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
note_tie14 <- if (nrow(tied14) > 0) paste0(
  "Ties are ranked by the number of country-led examples. ", tools::toTitleCase(in_words14(nrow(tied14))), " further partner",
  if (nrow(tied14) > 1) "s were" else " was", " also named in ", in_words14(top14$Total[10]), " examples each (",
  and_list14(short14(tied14$partner)), ") and ", if (nrow(tied14) > 1) "are" else "is", " counted under Other partners.") else NULL

fin_ex14 <- fin_long %>% distinct(ex, g_conled)
total_row14 <- tibble(
  partner = "Examples with financial support from at least one partner",
  c = sum(fin_ex14$g_conled == 1), i = sum(fin_ex14$g_conled == 2), o = sum(fin_ex14$g_conled == 3),
  Total = nrow(fin_ex14)
)

fin_table <- bind_rows(top14, other_row14, total_row14)
total_row_idx14 <- nrow(fin_table)

# Check figures: the base row must equal the examples with PRO18_any_fin == 1
contr14b <- list(
  base_from_partners = nrow(fin_ex14),
  any_fin            = sum(fin_roster$PRO18_any_fin == 1, na.rm = TRUE),
  mentions           = nrow(distinct(fin_long, ex, name)),
  harmonised         = fin_long %>% distinct(name, partner) %>% arrange(partner, name)
)
if (contr14b$base_from_partners != contr14b$any_fin) {
  warning("Table 2.14.b: examples with a financial partner (", contr14b$base_from_partners,
          ") differ from PRO18_any_fin (", contr14b$any_fin, ")")
}

ar.2.14.b <- flextable(fin_table) %>%
  set_header_labels(partner = "Partner organization named", c = lab_country, i = lab_inst, o = lab_cso, Total = "Total") %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  border_outer(part = "all", border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 1)) %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  bg(j = ~ Total, bg = "#c9daf8") %>%
  bold(i = total_row_idx14, part = "body") %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 0.6) %>%
  add_footer_row(
    values = notes(
      "Table 2.14.b is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("Number of examples reported in ", survey_year,
             " in which the partner was named and was reported to give financial support; rows are ranked by the total."),
      "An example can name several partners, so the rows add up to more than the number of examples with financial support from at least one partner.",
      "Partner names were entered as free text and are harmonised across languages and acronyms (for example, Banque Mondiale and Banco Mundial are counted as World Bank, and ACNUR as UNHCR).",
      paste0("Other partners groups the remaining partner names (", n_other14,
             " different names), each example counted once."),
      note_tie14,
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other).",
      note_leads),
    colwidths = ncol(fin_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.14.b: Partners most often named as providing financial support in ", survey_year),
        props = fp_text(font.family = "Helvetica", font.size = 10)
      )
    )
  ) %>%
  fix_border_issues()

ar.2.14.b

if (bExport == 1){
  save_as_html(ar.2.14.b, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.14.b.html")
}
