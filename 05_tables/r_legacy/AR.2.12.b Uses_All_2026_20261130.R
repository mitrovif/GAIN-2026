# ============================================================================================================
# AR.2.12.b: Uses of the Results of All Examples Reported or Updated in [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026); replaces the earlier draft Table 2.12. Three blocks of rows:
#   - examples reported in 2026: PRO14B_use.A-Z (group roster, 2026 rows; base: examples that answered), as Table 2.11
#   - updates on examples reported in 2023-2025: UPD04.A-Z (analysis_ready_updates_2026.xlsx), as Table 2.12.a
#   - all examples, new and updated: the sum of the two blocks
# The two questions offer the same eight answers, so the columns are shared. The two sources cover different
# examples (new in 2026 versus reported in an earlier round), so the sums do not double-count an example
# across sources; an earlier example updated by several respondents is counted once per update.
# ============================================================================================================

# Read into their own objects so the shared group_roster used by later scripts is not changed
uses12b_roster  <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx"))
uses12b_updates <- read.xlsx(file.path(working_dir, "analysis_ready_updates_2026.xlsx"))

uses12b_codes  <- c("A", "B", "C", "D", "E", "X", "Y", "Z")
uses12b_off    <- c("A", "B", "C", "D", "E", "X")   # official uses
uses12b_labels <- c(
  "National or sub-national strategy, plan or policy",
  "Law or regulation",
  "Decisions on budget or funding",
  "Reporting to international bodies, for example SDG or Global Compact on Refugees reporting",
  "Humanitarian or development response plan or programme",
  "Other official purpose",
  "Not used for any official purpose, as far as I know",
  "Don't know"
)
lab_n12b   <- "Examples or updates"
lab_off12b <- "At least one official use"
lab_pct12b <- "At least one official use (%)"
lab_all12b <- "Total"
leads12b   <- c(lab_country, lab_inst, lab_cso)

uses12b_lead <- function(x) case_when(
  x == 1 ~ lab_country,
  x == 2 ~ lab_inst,
  x == 3 ~ lab_cso,
  TRUE   ~ "Unknown"
)

# Harmonise one source to lead + use_A..use_Z + official (0/1 per row)
prep12b <- function(df, pre) {
  vars <- paste0(pre, uses12b_codes)
  df <- df %>% filter(rowSums(!is.na(across(all_of(vars)))) > 0)
  out <- tibble(lead12b = uses12b_lead(df$g_conled))
  for (k in uses12b_codes) out[[paste0("use_", k)]] <- as.integer(df[[paste0(pre, k)]] %in% 1)
  out$official <- as.integer(rowSums(out[, paste0("use_", uses12b_off)]) > 0)
  out
}

# One block: rows by lead (always all three leads, in house order) plus Total; counts only
count12b <- function(d) {
  c(sapply(uses12b_codes, function(k) sum(d[[paste0("use_", k)]])), n = nrow(d), off = sum(d$official))
}
block12b <- function(df) {
  rows <- lapply(leads12b, function(l) count12b(df %>% filter(lead12b == l)))
  rows <- c(rows, list(count12b(df)))
  m <- do.call(rbind, rows)
  as_tibble(m) %>% mutate(`Example lead` = c(leads12b, lab_all12b), .before = 1)
}

new12b <- prep12b(uses12b_roster %>% filter(year == survey_year), "PRO14B_use.")
upd12b <- prep12b(uses12b_updates, "UPD04.")

block_new12b <- block12b(new12b)
block_upd12b <- block12b(upd12b)
block_all12b <- block_new12b %>%
  mutate(across(-`Example lead`, ~ .x + block_upd12b[[cur_column()]]))

first_round12b <- min(uses12b_updates$ref_year, na.rm = TRUE)
last_round12b  <- max(uses12b_updates$ref_year, na.rm = TRUE)
head_new12b <- paste0("Examples reported in ", survey_year)
head_upd12b <- paste0("Updates on examples reported in ", span(first_round12b, last_round12b))
head_all12b <- "All examples, new and updated"

fmt12b <- function(b) {
  b %>%
    mutate(pct = ifelse(n > 0, paste0(round(100 * off / n), "%"), "–")) %>%
    mutate(across(everything(), as.character)) %>%
    select(`Example lead`, all_of(uses12b_codes), n, off, pct) %>%
    setNames(c("Example lead", uses12b_labels, lab_n12b, lab_off12b, lab_pct12b))
}
hd12b <- function(b, text) heading_row(fmt12b(b), text)

uses12b_table <- bind_rows(
  hd12b(block_new12b, head_new12b), fmt12b(block_new12b),
  hd12b(block_upd12b, head_upd12b), fmt12b(block_upd12b),
  hd12b(block_all12b, head_all12b), fmt12b(block_all12b)
)

head_rows12b  <- which(uses12b_table$`Example lead` %in% c(head_new12b, head_upd12b, head_all12b))
total_rows12b <- which(uses12b_table$`Example lead` == lab_all12b)
no_cso_upd12b <- sum(upd12b$lead12b == lab_cso) == 0

# Check figures: the combined Total row equals Table 2.11 plus Table 2.12.a, use by use
contr12b <- list(
  new_answered = nrow(new12b),
  updates      = nrow(upd12b),
  new_total    = block_new12b %>% filter(`Example lead` == lab_all12b),
  upd_total    = block_upd12b %>% filter(`Example lead` == lab_all12b),
  all_total    = block_all12b %>% filter(`Example lead` == lab_all12b)
)

ar.2.12.b <- flextable(uses12b_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  width(j = 1, width = 1.5) %>%
  width(j = 2:9, width = 0.8) %>%
  width(j = 10:12, width = 0.8) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  bg(bg = "#c9daf8", j = 10) %>%
  merge_h(i = head_rows12b) %>%
  bg(bg = "#D9D9D9", i = head_rows12b) %>%
  bold(i = head_rows12b, part = "body") %>%
  bold(i = total_rows12b, part = "body") %>%
  add_footer_row(
    values = notes(
      "Table 2.12.b is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("The first block counts examples reported in ", survey_year, " that answered the question on the uses of their results (",
             nrow(new12b), " examples, as in Table 2.11)."),
      paste0("The second block counts updates given in ", survey_year, " on examples first reported in GAIN from ", first_round12b,
             " to ", last_round12b, " (", nrow(upd12b), " updates on ", n_distinct(uses12b_updates$proj_code),
             " distinct examples, as in Table 2.12.a); the lead of an update is that of the respondent's organization.",
             if (no_cso_upd12b) " No updates were given on CSO-led or other examples." else ""),
      "The third block adds the first two. The two sources cover different examples, so the sums are meaningful; an earlier example updated by several respondents is counted once per update.",
      "Several uses could be selected, so the uses add up to more than the number of examples or updates.",
      "At least one official use: any use other than 'not used for any official purpose' and 'don't know'; the percentage is of the examples or updates in the row.",
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other).",
      note_leads),
    colwidths = ncol(uses12b_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.12.b: Uses of the results of all examples reported or updated in ", survey_year),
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
ar.2.12.b

# Review V9 (Filip, 2 Dec 2026): Tables 2.11, 2.12.a and 2.12.b in one Table 2.12, for country-led examples only
# (no institution-led table for now). Blocks: examples reported in survey_year by use of the Recommendations; updates on
# earlier examples by round first reported; all, new and updated. Same uses and official-use rule as 2.12.b.
prep12 <- function(df, pre, grp) {
  vars <- paste0(pre, uses12b_codes)
  df <- df %>% filter(rowSums(!is.na(across(all_of(vars)))) > 0)
  out <- tibble(grp12 = grp(df))
  for (k in uses12b_codes) out[[paste0("use_", k)]] <- as.integer(df[[paste0(pre, k)]] %in% 1)
  out$official <- as.integer(rowSums(out[, paste0("use_", uses12b_off)]) > 0)
  out
}
cl_new12 <- prep12(uses12b_roster %>% filter(year == survey_year, g_conled == 1), "PRO14B_use.",
                   function(d) ifelse(d$PRO09 %in% 1, "Using the Recommendations", "Not using the Recommendations and other*"))
cl_upd12 <- prep12(uses12b_updates %>% filter(g_conled == 1), "UPD04.", function(d) paste("GAIN", d$ref_year))
rows12 <- function(d, levels) {
  m <- do.call(rbind, c(lapply(levels, function(l) count12b(d %>% filter(grp12 == l))), list(count12b(d))))
  as_tibble(m) %>% mutate(`Example lead` = c(levels, "Total"), .before = 1)
}
b_new12 <- rows12(cl_new12, c("Using the Recommendations", "Not using the Recommendations and other*"))
b_upd12 <- rows12(cl_upd12, sort(unique(cl_upd12$grp12)))
b_all12 <- count12b(bind_rows(cl_new12, cl_upd12)); b_all12 <- as_tibble(t(b_all12)) %>% mutate(`Example lead` = "Total", .before = 1)
t12 <- bind_rows(hd12b(b_new12, head_new12b), fmt12b(b_new12), hd12b(b_upd12, head_upd12b), fmt12b(b_upd12), hd12b(b_all12, head_all12b), fmt12b(b_all12)) %>%
  rename(`Country-led examples` = `Example lead`)
# short column headers (full wording in the footnote), so the table fits a portrait page
names(t12) <- c("Country-led examples", "Strategy, plan or policy", "Law or regulation", "Budget or funding", "International reporting",
                "Response plan or programme", "Other official purpose", "Not used for an official purpose", "Don't know",
                lab_n12b, lab_off12b, "At least one official use (%)")
h12 <- which(t12$`Country-led examples` %in% c(head_new12b, head_upd12b, head_all12b)); tr12 <- which(t12$`Country-led examples` == "Total")
ar.2.12 <- flextable(t12) %>%
  theme_vanilla() %>% fontsize(size = 9, part = "all") %>% bold(part = "header") %>% bg(part = "header", bg = "#4cc3c9") %>%
  align(j = 2:ncol(t12), align = "center", part = "all") %>%
  merge_h(i = h12, part = "body") %>% bg(i = h12, bg = "#d9d9d9", part = "body") %>% bold(i = h12, part = "body") %>% bold(i = tr12, part = "body") %>%
  bg(j = c(lab_n12b, lab_off12b, "At least one official use (%)"), bg = "#c9daf8", part = "body") %>%
  add_footer_row(values = paste0(
    "Country-led examples reported in ", survey_year, " that answered the question on the uses of their results (first block, by use of the Recommendations), ",
    "updates given in ", survey_year, " on country-led examples first reported in earlier rounds (second block, by round), and both together (third block). ",
    "Uses: national or sub-national strategy, plan or policy; law or regulation; decisions on budget or funding; reporting to international bodies, for example SDG or Global Compact on Refugees reporting; humanitarian or development response plan or programme; other official purpose; not used for any official purpose, as far as the respondent knows; don't know. ",
    "Several uses could be selected, so the uses add up to more than the number of examples or updates. At least one official use: any use other than 'not used for any official purpose' and 'don't know'. ",
    "Institution-led examples (including CSO-led and other examples) are not shown here. Replaces Legacy Tables 2.11, 2.12.a and 2.12.b. ", note_other), colwidths = ncol(t12)) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(caption = as_paragraph(as_chunk(paste0("Table 2.4: Uses of the results of country-led examples reported or updated in ", survey_year),
                                              props = fp_text(font.family = "Helvetica", font.size = 10)))) %>%
  autofit() %>% fix_border_issues()
stopifnot(t12[[lab_n12b]][tr12[1]] == as.character(sum(new12b$lead12b == lab_country)))   # same country-led examples as 2.12.b
if (bExport == 1){
  save_as_html(ar.2.12, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.4.html")   # 2 Dec 2026 (Filip): placed after Table 2.3, numbered 2.4   # 2.12.b itself not exported (review V9)
}
