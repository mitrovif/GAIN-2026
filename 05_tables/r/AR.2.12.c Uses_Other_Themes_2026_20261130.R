# ============================================================================================================
# AR.2.12.c: How the Results Were Used: Other Official Purposes Described, [YEAR] (Not in AR)
# New in GAIN 2026 (30 Nov 2026). Follows Tables 2.12.a and 2.12.b (2.11 merged into 2.12.b on 1 Dec 2026), which count the option
# "Other official purpose" (PRO14B_use.X / UPD04.X); this table shows what respondents described under it.
# Sources:
#   - examples reported in 2026: PRO14B_other_cat (group roster, 2026 rows), the open follow-up
#     "Please specify the other official purpose" coded by hand into one theme per answer
#   - updates on examples reported in 2023-2025: UPD04_other_cat (analysis_ready_updates_2026.xlsx), coded the same way
# Rows: the eight themes in a fixed order, then Total. Columns: new examples by lead, updates by lead, all.
# The English text of the answers (PRO14B_other_en / UPD04_other_en) is written to aux_2.12.d.csv by AR.2.12.d.
# 1 Dec 2026 (review note, "expand a bit from the previous two"): two column groups are added, the breakdowns that
# Tables 2.12.a and 2.12.b (now Table 2.12) had and this table lacked: new examples by use of the Recommendations
# (PRO09: using / not using and other), and updates by the GAIN round in which the example was first reported (ref_year).
# ============================================================================================================

# Read into their own objects so the shared group_roster used by later scripts is not changed
oth12c_roster  <- read.xlsx(file.path(working_dir, "analysis_ready_group_roster.xlsx"))
oth12c_updates <- read.xlsx(file.path(working_dir, "analysis_ready_updates_2026.xlsx"))

# Themes, in the order shown (shared with Table 2.12.d)
themes12c <- c(
  "Policy, strategy and planning",
  "Law and regulation",
  "Programmes, operations and humanitarian response",
  "Official statistics and publications",
  "Reporting",
  "Methodological guidance and capacity development",
  "Research and education",
  "Not a use or no information"
)
lab_none12c  <- "Not a use or no information"

# Numbers rule for the notes: one to nine in words when no number in the series is 10 or more
num_words12c <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")
in_words12c <- function(...) {
  x <- c(...)
  if (any(x >= 10)) as.character(x) else ifelse(x >= 1 & x <= 9, num_words12c[pmax(x, 1)], as.character(x))
}
lab_total12c <- "Total"

lead12c <- function(x) case_when(
  x == 1 ~ "c",
  x == 2 ~ "i",
  x == 3 ~ "o",
  TRUE   ~ "u"
)

# One row per coded answer: source, lead, theme
new12c <- oth12c_roster %>%
  filter(year == survey_year, !is.na(PRO14B_other_cat)) %>%
  transmute(lead = lead12c(g_conled), theme = PRO14B_other_cat, rec = ifelse(PRO09 %in% 1, "using", "not"))
upd12c <- oth12c_updates %>%
  filter(!is.na(UPD04_other_cat)) %>%
  transmute(lead = lead12c(g_conled), theme = UPD04_other_cat, round = ref_year)

# Every coded theme must be one of the eight
bad12c <- setdiff(c(new12c$theme, upd12c$theme), themes12c)
if (length(bad12c) > 0) stop("AR.2.12.c: theme(s) not in the list: ", paste(bad12c, collapse = "; "))

cnt12c <- function(d, ld = NULL) {
  if (!is.null(ld)) d <- d %>% filter(lead == ld)
  as.integer(table(factor(d$theme, levels = themes12c)))
}
cnt_by12c <- function(d, col, val) as.integer(table(factor(d$theme[d[[col]] %in% val], levels = themes12c)))
rounds12c <- sort(unique(oth12c_updates$ref_year))

oth12c_table <- tibble(
  theme = themes12c,
  n_c   = cnt12c(new12c, "c"),
  n_i   = cnt12c(new12c, "i"),
  n_o   = cnt12c(new12c, "o"),
  n_t   = cnt12c(new12c),
  r_u   = cnt_by12c(new12c, "rec", "using"),
  r_n   = cnt_by12c(new12c, "rec", "not"),
  u_c   = cnt12c(upd12c, "c"),
  u_i   = cnt12c(upd12c, "i"),
  u_t   = cnt12c(upd12c)
)
for (y in rounds12c) oth12c_table[[paste0("y", y)]] <- cnt_by12c(upd12c, "round", y)
oth12c_table <- oth12c_table %>% mutate(all = n_t + u_t)
stopifnot(all(oth12c_table$r_u + oth12c_table$r_n == oth12c_table$n_t),
          all(rowSums(oth12c_table[, paste0("y", rounds12c), drop = FALSE]) == oth12c_table$u_t))
oth12c_table <- bind_rows(
  oth12c_table,
  oth12c_table %>% summarise(across(-theme, sum)) %>% mutate(theme = lab_total12c, .before = 1)
)

total_row12c  <- nrow(oth12c_table)
first_round12c <- min(oth12c_updates$ref_year, na.rm = TRUE)
last_round12c  <- max(oth12c_updates$ref_year, na.rm = TRUE)
head_new12c <- paste0("New examples (", survey_year, ")")
head_upd12c <- paste0("Updates on ", span(first_round12c, last_round12c), " examples")
n_none_new12c <- sum(new12c$theme == lab_none12c)
n_none_upd12c <- sum(upd12c$theme == lab_none12c)
no_cso_upd12c <- sum(upd12c$lead == "o") == 0

# Check figures: the coded answers match the "other official purpose" option (PRO14B_use.X / UPD04.X)
contr12c <- list(
  new_coded   = nrow(new12c),
  new_x       = sum(oth12c_roster$PRO14B_use.X[oth12c_roster$year == survey_year] == 1, na.rm = TRUE),
  new_text    = sum(!is.na(oth12c_roster$PRO14B_other[oth12c_roster$year == survey_year])),
  upd_coded   = nrow(upd12c),
  upd_x       = sum(oth12c_updates$UPD04.X == 1, na.rm = TRUE),
  upd_text    = sum(!is.na(oth12c_updates$UPD04_other)),
  unknown_led = sum(c(new12c$lead, upd12c$lead) == "u"),
  cso_upd     = sum(upd12c$lead == "o")
)
if (contr12c$new_coded != contr12c$new_x || contr12c$upd_coded != contr12c$upd_x)
  message("AR.2.12.c: coded answers differ from the 'other official purpose' option (new ", contr12c$new_coded, " vs ",
          contr12c$new_x, "; updates ", contr12c$upd_coded, " vs ", contr12c$upd_x, ")")

oth12c_table <- oth12c_table %>% select(theme, n_c, n_i, n_o, n_t, r_u, r_n, u_c, u_i, u_t, all_of(paste0("y", rounds12c)), all)
ncol_y12c <- length(rounds12c)
ar.2.12.c <- flextable(oth12c_table) %>%
  set_header_labels(values = c(list(
    theme = "Theme",
    n_c = "Country-led", n_i = "Institution-led", n_o = "CSO-led or other", n_t = "Total",
    r_u = "Using the Recommendations", r_n = "Not using the Recommendations and other*",
    u_c = "Country-led", u_i = "Institution-led", u_t = "Total",
    all = "All"), setNames(as.list(paste("GAIN", rounds12c)), paste0("y", rounds12c)))) %>%
  add_header_row(
    values = c("", paste0(head_new12c, ", by example lead"), paste0(head_new12c, ", by use of the Recommendations"),
               paste0(head_upd12c, ", by example lead"), paste0(head_upd12c, ", by round first reported"), ""),
    colwidths = c(1, 4, 2, 3, ncol_y12c, 1)
  ) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  align(part = "header", i = 1, align = "center") %>%
  autofit() %>%
  width(j = 1, width = 2.4) %>%
  width(j = 2:(ncol(oth12c_table) - 1), width = 0.75) %>%
  width(j = ncol(oth12c_table), width = 0.7) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 10, part = "body") %>%
  bg(bg = "#c9daf8", j = c("n_t", "u_t"), part = "body") %>%
  bold(j = "all", part = "body") %>%
  bold(i = total_row12c, part = "body") %>%
  add_footer_row(
    values = notes(
      "Table 2.12.c is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("When the results were used for an 'other official purpose' (see Table 2.12), respondents were asked to specify it. ",
             "The answers were coded into themes by the EGRISS Secretariat: ", nrow(new12c), " answers on examples reported in ",
             survey_year, " and ", nrow(upd12c), " on updates given on examples first reported in GAIN from ", first_round12c,
             " to ", last_round12c, "."),
      "Each answer has one theme, so the themes add up to the number of answers.",
      paste0("'Not a use or no information' covers placeholders, answers left blank and answers that describe no use yet (",
             in_words12c(n_none_new12c, n_none_upd12c)[1], " on new examples and ", in_words12c(n_none_new12c, n_none_upd12c)[2], " on updates)."),
      "New examples are also shown by use of the Recommendations, and updates by the GAIN round in which the example was first reported; each of these column groups adds up to its Total.",
      paste0("Examples are disaggregated by example lead (country-led, institution-led, CSO-led or other); the lead of an update is that of the respondent's organization.",
             if (no_cso_upd12c) " No updates on CSO-led or other examples described an other official purpose." else ""),
      note_leads, note_other),
    colwidths = ncol(oth12c_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.12.c: How the results were used: other official purposes described, ", survey_year),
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
ar.2.12.c

if (bExport == 1){
  save_as_html(ar.2.12.c, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.12.c.html")
}
