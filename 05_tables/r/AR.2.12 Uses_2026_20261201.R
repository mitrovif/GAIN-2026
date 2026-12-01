# ============================================================================================================
# AR.2.12: Uses of the Results of Examples Reported or Updated in [YEAR] (Not in AR)
# New on 1 Dec 2026 (review note): Tables 2.12.a and 2.12.b are merged into this one table, exported as ar.2.12.html.
# Built from AR.2.12.b (which already held the 2026 block, the updates and the sum); the updates block now has,
# for each lead and for the Total, one row per GAIN round in which the example was first reported (from 2.12.a)
# and a Total row, so every figure of 2.12.a and 2.12.b is here. Three blocks of rows:
#   - examples reported in 2026: PRO14B_use.A-Z (group roster, 2026 rows; base: examples that answered), each lead
#     split by use of the Recommendations (PRO09: using / not using and other), as in the former Table 2.11
#   - updates on examples reported in 2023-2025: UPD04.A-Z (analysis_ready_updates_2026.xlsx), each lead split by
#     the round first reported (ref_year)
#   - all examples, new and updated: the sum of the two blocks, by lead
# The two questions offer the same eight answers, so the columns are shared. The two sources cover different
# examples (new in 2026 versus reported in an earlier round), so the sums do not double-count an example
# across sources; an earlier example updated by several respondents is counted once per update.
# AR.2.12.a and AR.2.12.b are kept in the folder but no longer run.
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
lab_sub12b   <- "Use of the Recommendations (new examples) or round first reported (updates)"
lab_using12b <- "Using the Recommendations"
lab_not12b   <- "Not using the Recommendations and other*"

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
  out <- tibble(lead12b = uses12b_lead(df$g_conled),
                rec12b  = if ("PRO09" %in% names(df)) ifelse(df$PRO09 %in% 1, lab_using12b, lab_not12b) else NA_character_,   # PRO09 == 2 or 8: not using and other
                round12b = if ("ref_year" %in% names(df)) paste("GAIN", df$ref_year) else NA_character_)   # updates: round first reported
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
  as_tibble(m) %>% mutate(`Example lead` = c(leads12b, lab_all12b), `Use of the Recommendations` = "", .before = 1)
}
# 2026 block (was Table 2.11): each lead and the Total split by use of the Recommendations, then the lead total
block12b_split <- function(df) {
  rows <- list(); labs <- character(); uses <- character()
  for (l in c(leads12b, lab_all12b)) {
    d <- if (l == lab_all12b) df else df %>% filter(lead12b == l)
    for (u in c(lab_using12b, lab_not12b, lab_all12b)) {
      rows <- c(rows, list(count12b(if (u == lab_all12b) d else d %>% filter(rec12b == u))))
      labs <- c(labs, l); uses <- c(uses, u)
    }
  }
  as_tibble(do.call(rbind, rows)) %>% mutate(`Example lead` = labs, `Use of the Recommendations` = uses, .before = 1)
}

# Updates block (was Table 2.12.a): each lead and the Total split by the round first reported, then the lead total.
# A lead with no updates shows its Total row only (zeros).
block12b_round <- function(df, rounds) {
  rows <- list(); labs <- character(); subs <- character()
  for (l in c(leads12b, lab_all12b)) {
    d <- if (l == lab_all12b) df else df %>% filter(lead12b == l)
    rr <- if (nrow(d) > 0) c(rounds, lab_all12b) else lab_all12b
    for (u in rr) {
      rows <- c(rows, list(count12b(if (u == lab_all12b) d else d %>% filter(round12b == u))))
      labs <- c(labs, l); subs <- c(subs, u)
    }
  }
  as_tibble(do.call(rbind, rows)) %>% mutate(`Example lead` = labs, `Use of the Recommendations` = subs, .before = 1)
}

new12b <- prep12b(uses12b_roster %>% filter(year == survey_year), "PRO14B_use.")
upd12b <- prep12b(uses12b_updates, "UPD04.")

block_new12b <- block12b(new12b)
block_upd12b <- block12b(upd12b)
block_all12b <- block_new12b %>%
  mutate(across(-c(`Example lead`, `Use of the Recommendations`), ~ .x + block_upd12b[[cur_column()]]))
block_split12b <- block12b_split(new12b)
rounds12b <- paste("GAIN", sort(unique(uses12b_updates$ref_year)))
block_round12b <- block12b_round(upd12b, rounds12b)
stopifnot(all(block_round12b %>% filter(`Use of the Recommendations` == lab_all12b) %>% select(-`Use of the Recommendations`) ==
              block_upd12b %>% select(-`Use of the Recommendations`)))   # the lead totals equal the unsplit updates block
stopifnot(all(block_split12b %>% filter(`Use of the Recommendations` == lab_all12b) %>% select(-`Use of the Recommendations`) ==
              block_new12b %>% select(-`Use of the Recommendations`)))   # the lead totals equal the unsplit 2026 block

first_round12b <- min(uses12b_updates$ref_year, na.rm = TRUE)
last_round12b  <- max(uses12b_updates$ref_year, na.rm = TRUE)
head_new12b <- paste0("Examples reported in ", survey_year)
head_upd12b <- paste0("Updates on examples reported in ", span(first_round12b, last_round12b))
head_all12b <- "All examples, new and updated"

fmt12b <- function(b) {
  b %>%
    mutate(pct = ifelse(n > 0, paste0(round(100 * off / n), "%"), "–")) %>%
    mutate(across(everything(), as.character)) %>%
    select(`Example lead`, `Use of the Recommendations`, all_of(uses12b_codes), n, off, pct) %>%
    setNames(c("Example lead", lab_sub12b, uses12b_labels, lab_n12b, lab_off12b, lab_pct12b))
}
hd12b <- function(b, text) heading_row(fmt12b(b), text)

uses12b_table <- bind_rows(
  hd12b(block_new12b, head_new12b), fmt12b(block_split12b),
  hd12b(block_upd12b, head_upd12b), fmt12b(block_round12b),
  hd12b(block_all12b, head_all12b), fmt12b(block_all12b)
)

head_rows12b  <- which(uses12b_table$`Example lead` %in% c(head_new12b, head_upd12b, head_all12b))
total_rows12b <- which(uses12b_table$`Example lead` == lab_all12b | uses12b_table[[lab_sub12b]] == lab_all12b)
nosplit_rows12b <- which(uses12b_table[[lab_sub12b]] == "" & !(seq_len(nrow(uses12b_table)) %in% head_rows12b))
no_cso_upd12b <- sum(upd12b$lead12b == lab_cso) == 0

# Check figures: the combined Total row equals the 2026 block (former Table 2.11) plus Table 2.12.a, use by use
contr12b <- list(
  new_answered = nrow(new12b),
  updates      = nrow(upd12b),
  new_total    = block_new12b %>% filter(`Example lead` == lab_all12b),
  upd_total    = block_upd12b %>% filter(`Example lead` == lab_all12b),
  all_total    = block_all12b %>% filter(`Example lead` == lab_all12b)
)

ar.2.12 <- flextable(uses12b_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  width(j = 1, width = 1.3) %>%
  width(j = 2, width = 1.4) %>%
  width(j = 3:10, width = 0.8) %>%
  width(j = 11:13, width = 0.8) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  bg(bg = "#c9daf8", j = 11) %>%
  merge_v(j = 1) %>%
  merge_h(i = head_rows12b) %>%
  bg(bg = "#D9D9D9", i = head_rows12b) %>%
  bold(i = head_rows12b, part = "body") %>%
  bold(i = total_rows12b, part = "body") %>%
  (function(ft) { for (i in nosplit_rows12b) ft <- merge_at(ft, i = i, j = 1:2); ft }) %>%   # updates and all: lead over both label columns
  add_footer_row(
    values = notes(
      "Table 2.12 is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("The first block counts examples reported in ", survey_year, " that answered the question on the uses of their results (",
             nrow(new12b), " examples), by example lead and use of the Recommendations; the Total rows of each lead give the lead as a whole."),
      paste0("The second block counts updates given in ", survey_year, " on examples first reported in GAIN from ", first_round12b,
             " to ", last_round12b, " (", nrow(upd12b), " updates on ", n_distinct(uses12b_updates$proj_code),
             " distinct examples), by example lead and by the GAIN round in which the example was first reported; the lead of an update is that of the respondent's organization.",
             if (no_cso_upd12b) " No updates were given on CSO-led or other examples." else ""),
      "The third block adds the first two. The two sources cover different examples, so the sums are meaningful; an earlier example updated by several respondents is counted once per update.",
      "Several uses could be selected, so the uses add up to more than the number of examples or updates.",
      "At least one official use: any use other than 'not used for any official purpose' and 'don't know'; the percentage is of the examples or updates in the row.",
      "Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other).",
      "Use of the Recommendations is shown for the examples reported in", paste0(survey_year, " only."),
      note_leads, note_recs, note_other),
    colwidths = ncol(uses12b_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.12: Uses of the results of examples reported or updated in ", survey_year),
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
ar.2.12

if (bExport == 1){
  save_as_html(ar.2.12, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.12.html")
}
