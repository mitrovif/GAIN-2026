# ============================================================================================================
# AR.2.14.c: Partners Most Often Named as Providing Technical Support in [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). For each 2026 example, the partners PRO18_p1..p8 whose PRO18_tech{k} == 1.
# Partner names are harmonised with partner_map14 / harmonise14 in AR.2.14.0 Partner_Map_2026_20261130.R
# (shared with Table 2.14.b and sourced by AR.0.1). Each example counts once per partner.
# ============================================================================================================

tech_roster <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx")) %>%
  filter(year == survey_year)

tech_long <- bind_rows(lapply(1:8, function(k) {
  tibble(
    ex       = seq_len(nrow(tech_roster)),
    g_conled = tech_roster$g_conled,
    name     = tech_roster[[paste0("PRO18_p", k)]],
    tech     = tech_roster[[paste0("PRO18_tech", k)]]
  )
})) %>%
  filter(tech %in% 1, !is.na(name), str_squish(name) != "")

tech_long$partners <- lapply(tech_long$name, harmonise14)
tech_long <- tech_long %>%
  mutate(partner = lapply(partners, function(p) if (length(p)) p else lab_other14b)) %>%
  tidyr::unnest(partner)

n_other_names14c <- tech_long %>% filter(partner == lab_other14b) %>% distinct(o = norm_other14(name)) %>% nrow()

# Examples per partner (an example counts once per partner), by lead
tech_counts <- tech_long %>%
  distinct(ex, g_conled, partner) %>%
  group_by(partner) %>%
  summarise(
    c = sum(g_conled == 1), i = sum(g_conled == 2), o = sum(g_conled == 3), Total = n(),
    .groups = "drop"
  )

known14c <- tech_counts %>%
  filter(partner != lab_other14b) %>%
  arrange(desc(Total), desc(c), partner)
top14c   <- head(known14c, 10)
rest14c  <- known14c %>% slice(-(1:min(10, n())))

# Other partners = unmatched names plus known partners outside the top 10, counted once per example
other_ex14c <- tech_long %>%
  filter(partner == lab_other14b | partner %in% rest14c$partner) %>%
  distinct(ex, g_conled)
n_other14c <- n_other_names14c + nrow(rest14c)
other_row14c <- tibble(
  partner = paste0(lab_other14b, " (", n_other14c, ")"),
  c = sum(other_ex14c$g_conled == 1), i = sum(other_ex14c$g_conled == 2), o = sum(other_ex14c$g_conled == 3),
  Total = nrow(other_ex14c)
)

# Partners outside the top 10 with the same count as the 10th (ties at the cut-off), named in the note
tied14c <- if (nrow(top14c) == 10) rest14c %>% filter(Total == top14c$Total[10]) else rest14c[0, ]
note_tie14c <- if (nrow(tied14c) > 0) paste0(
  "Ties are ranked by the number of country-led examples. ", tools::toTitleCase(in_words14(nrow(tied14c))), " further partner",
  if (nrow(tied14c) > 1) "s were" else " was", " also named in ", in_words14(top14c$Total[10]), " examples each (",
  and_list14(short14(tied14c$partner)), ") and ", if (nrow(tied14c) > 1) "are" else "is", " counted under Other partners.") else NULL

tech_ex14c <- tech_long %>% distinct(ex, g_conled)
total_row14c <- tibble(
  partner = "Examples with technical support from at least one partner",
  c = sum(tech_ex14c$g_conled == 1), i = sum(tech_ex14c$g_conled == 2), o = sum(tech_ex14c$g_conled == 3),
  Total = nrow(tech_ex14c)
)

tech_table <- bind_rows(top14c, other_row14c, total_row14c)
total_row_idx14c <- nrow(tech_table)

# Check figures: the base row must equal the examples with PRO18_any_tech == 1
contr14c <- list(
  base_from_partners = nrow(tech_ex14c),
  any_tech           = sum(tech_roster$PRO18_any_tech == 1, na.rm = TRUE),
  mentions           = nrow(distinct(tech_long, ex, name)),
  harmonised         = tech_long %>% distinct(name, partner) %>% arrange(partner, name)
)
if (contr14c$base_from_partners != contr14c$any_tech) {
  warning("Table 2.14.c: examples with a technical partner (", contr14c$base_from_partners,
          ") differ from PRO18_any_tech (", contr14c$any_tech, ")")
}

ar.2.14.c <- flextable(tech_table) %>%
  set_header_labels(partner = "Partner organization named", c = lab_country, i = lab_inst, o = lab_cso, Total = "Total") %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  border_outer(part = "all", border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "body", border = fp_border(color = "gray", width = 1)) %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  bg(j = ~ Total, bg = "#c9daf8") %>%
  bold(i = total_row_idx14c, part = "body") %>%
  autofit() %>%
  set_table_properties(layout = "autofit", width = 0.6) %>%
  add_footer_row(
    values = notes(
      "Table 2.14.c is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("Number of examples reported in ", survey_year,
             " in which the partner was named and was reported to give technical support; rows are ranked by the total."),
      "An example can name several partners, so the rows add up to more than the number of examples with technical support from at least one partner.",
      "Partner names were entered as free text and are harmonised across languages and acronyms (for example, OIM is counted as IOM, ACNUR as UNHCR, and STATAFRIC under the African Union Commission); the harmonisation is the same as in Table 2.14.b.",
      paste0("Other partners groups the remaining partner names (", n_other14c,
             " different names), each example counted once."),
      note_tie14c,
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other).",
      note_leads),
    colwidths = ncol(tech_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.14.c: Partners most often named as providing technical support in ", survey_year),
        props = fp_text(font.family = "Helvetica", font.size = 10)
      )
    )
  ) %>%
  fix_border_issues()

ar.2.14.c

# Version 2 review V7 (Filip, 1 Dec 2026): Tables 2.14.b (financial support) and 2.14.c (technical support) in one Table
# 2.14.b: every partner in either top ten, with its full count under both types of support; Other partners = examples
# naming only partners outside that list (each example once); last row: examples with support from at least one partner.
listed14 <- union(top14$partner, top14c$partner)
grab14 <- function(cnt, p) { r <- cnt[cnt$partner == p, ]; if (nrow(r)) c(r$c, r$i, r$o, r$Total) else c(0, 0, 0, 0) }
rows14 <- lapply(listed14, function(p) c(grab14(fin_counts, p), grab14(tech_counts, p)))
m14 <- do.call(rbind, rows14)
oth_f <- fin_long %>% filter(!partner %in% listed14) %>% distinct(ex, g_conled)
oth_t <- tech_long %>% filter(!partner %in% listed14) %>% distinct(ex, g_conled)
cnt4 <- function(d) c(sum(d$g_conled == 1), sum(d$g_conled == 2), sum(d$g_conled == 3), nrow(d))
v7 <- data.frame(Partner = c(listed14, "Other partners", "Examples with support from at least one partner"),
                 rbind(m14, c(cnt4(oth_f), cnt4(oth_t)), c(cnt4(fin_ex14), cnt4(tech_ex14c))), check.names = FALSE, stringsAsFactors = FALSE)
names(v7) <- c("Partner", paste0(rep(c("Financial support", "Technical support"), each = 4), "_", rep(c("Country-led", "Institution-led", "CSO-led or other", "Total"), 2)))
ord14 <- order(-(v7[seq_along(listed14), 5] + v7[seq_along(listed14), 9]), -v7[seq_along(listed14), 9])
v7 <- v7[c(ord14, length(listed14) + 1:2), ]
hdr14 <- data.frame(col_keys = names(v7), top = c("Partner organization named", sub("_.*$", "", names(v7)[-1])),
                    bottom = c("Partner organization named", sub("^[^_]*_", "", names(v7)[-1])), stringsAsFactors = FALSE)
nr14 <- nrow(v7)
ar.2.14.b <- flextable(v7) %>% set_header_df(mapping = hdr14, key = "col_keys") %>% merge_h(part = "header") %>% merge_v(part = "header") %>%
  theme_vanilla() %>% fontsize(size = 9, part = "all") %>% bold(part = "header") %>% bg(part = "header", bg = "#4cc3c9") %>%
  align(j = 2:9, align = "center", part = "all") %>% bg(j = c(5, 9), bg = "#c9daf8", part = "body") %>% bold(i = nr14, part = "body") %>%
  add_footer_row(values = paste0("Number of examples reported in ", survey_year, " in which the partner was named and reported to give financial or technical support; ",
    "the partners are those in the top ten of either type of support, ranked by the two totals, each with its full count under both types. ",
    "An example can name several partners, so the rows add up to more than the number of examples with support. Partner names were entered as free text and are harmonised across languages and acronyms. ",
    "Other partners: examples naming only partners outside this list, each example counted once. Former Tables 2.14.b and 2.14.c."), colwidths = ncol(v7)) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(caption = as_paragraph(as_chunk(paste0("Table 2.14.b: Partners most often named as giving financial or technical support in ", survey_year),
                                              props = fp_text(font.family = "Helvetica", font.size = 10)))) %>%
  autofit() %>% fix_border_issues()
if (bExport == 1) {
  save_as_html(ar.2.14.b, path = "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.14.b.html")   # 2.14.c no longer exported
}
