# ============================================================================================================
# AR.2.12.d: Other Official Purposes Described in [YEAR], by Theme (Not in AR)
# New in GAIN 2026 (30 Nov 2026). A listing of the answers counted in Table 2.12.c (run AR.2.12.c first:
# it reads the files and holds the theme order, themes12c).
#   - examples reported in 2026: PRO14B_other_en (English text; the original where already in English), PRO14B_other_cat
#   - updates on examples reported in 2023-2025: UPD04_other_en, UPD04_other_cat
# Answers coded "Not a use or no information" are left out and counted in the note.
# Answers are shown verbatim and cut at 300 characters. They hold no names of people; names of organizations are kept.
# 1 Dec 2026 (review note): no longer exported as a table. The listing is written to aux_2.12.d.csv in the Export
# Tables folder (theme, source, example lead, answer in English, full and shortened); the print version turns it
# into text above Table 2.12.c. The flextable code is kept below but not run.
# ============================================================================================================

lab_src_new12d <- "New example"
lab_src_upd12d <- "Update"
max_chars12d   <- 300
lead_levels12d <- c("Country-led", "Institution-led", "CSO-led or other", "Unknown")

lead12d <- function(x) case_when(
  x == 1 ~ "Country-led",
  x == 2 ~ "Institution-led",
  x == 3 ~ "CSO-led or other",
  TRUE   ~ "Unknown"
)

# Cut long answers at the last word boundary before the limit and close with an ellipsis
cut12d <- function(x, n = max_chars12d) {
  long <- !is.na(x) & nchar(x) > n
  x[long] <- paste0(sub("[[:space:][:punct:]]*[^[:space:]]*$", "", substr(x[long], 1, n - 1)), "…")
  x
}

ans12d <- bind_rows(
  oth12c_roster %>%
    filter(year == survey_year, !is.na(PRO14B_other_cat)) %>%
    transmute(theme = PRO14B_other_cat, src = lab_src_new12d, lead = lead12d(g_conled), answer = PRO14B_other_en),
  oth12c_updates %>%
    filter(!is.na(UPD04_other_cat)) %>%
    transmute(theme = UPD04_other_cat, src = lab_src_upd12d, lead = lead12d(g_conled), answer = UPD04_other_en)
) %>%
  mutate(answer = trimws(gsub("\\s+", " ", answer)), seq = row_number())

n_none12d     <- sum(ans12d$theme == lab_none12c)
n_none_new12d <- sum(ans12d$theme == lab_none12c & ans12d$src == lab_src_new12d)
n_none_upd12d <- sum(ans12d$theme == lab_none12c & ans12d$src == lab_src_upd12d)

list12d <- ans12d %>%
  filter(theme != lab_none12c) %>%
  arrange(factor(theme, levels = themes12c),
          factor(src, levels = c(lab_src_new12d, lab_src_upd12d)),
          factor(lead, levels = lead_levels12d),
          seq)

# Every listed answer must have its English text
if (any(is.na(list12d$answer) | list12d$answer == "")) stop("AR.2.12.d: a listed answer has no English text")
n_cut12d <- sum(nchar(list12d$answer) > max_chars12d)

oth12d_table <- list12d %>%
  transmute(
    `Theme`                       = theme,
    `Source`                      = src,
    `Example lead`                = lead,
    `Answer (English)`            = cut12d(answer)
  )

# Check figures: listed + left out = all coded answers in Table 2.12.c
contr12d <- list(
  listed   = nrow(oth12d_table),
  left_out = n_none12d,
  coded    = nrow(ans12d),
  by_theme = table(factor(list12d$theme, levels = themes12c)),
  cut      = n_cut12d
)

# 1 Dec 2026: aux file for the print version, instead of the table
aux12d <- list12d %>%
  transmute(
    theme_order    = match(theme, themes12c),
    theme          = theme,
    source         = src,
    example_lead   = lead,
    answer_english = answer,
    answer_short   = cut12d(answer)
  )
if (bExport == 1) {
  readr::write_csv(aux12d, file.path(output_dir, "aux_2.12.d.csv"), na = "")
}
message("AR.2.12.d: aux_2.12.d.csv, ", nrow(aux12d), " answers listed (", n_none12d, " coded 'Not a use or no information' left out, ",
        nrow(ans12d), " coded in all)")

if (FALSE) {   # 1 Dec 2026: table no longer built or exported (see aux_2.12.d.csv)
ar.2.12.d <- flextable(oth12d_table) %>%
  theme_vanilla() %>%
  fontsize(size = 10, part = "all") %>%
  bold(part = "header") %>%
  bg(part = "header", bg = "#4cc3c9") %>%
  autofit() %>%
  width(j = 1, width = 1.6) %>%
  width(j = 2, width = 0.9) %>%
  width(j = 3, width = 1.0) %>%
  width(j = 4, width = 4.5) %>%
  border_outer(border = fp_border(color = "black", width = 2)) %>%
  border_inner_h(part = "all", border = fp_border(color = "gray", width = 0.5)) %>%
  fontsize(size = 10, part = "header") %>%
  fontsize(size = 9, part = "body") %>%
  valign(valign = "top", part = "body") %>%
  merge_v(j = ~ Theme) %>%
  bold(j = 1, part = "body") %>%
  add_footer_row(
    values = notes(
      "Table 2.12.d is new in GAIN 2026 and is not featured in the 2025 Annual Report.",
      paste0("It lists the answers counted in Table 2.12.c: the other official purposes described for examples reported in ",
             survey_year, " (new examples) and in updates given on examples first reported in GAIN from ", first_round12c,
             " to ", last_round12c, " (updates), by the theme assigned by the EGRISS Secretariat."),
      paste0("The ", in_words12c(n_none12d, n_none_new12d, n_none_upd12d)[1], " answers coded 'Not a use or no information' (",
             in_words12c(n_none12d, n_none_new12d, n_none_upd12d)[2], " on new examples and ",
             in_words12c(n_none12d, n_none_new12d, n_none_upd12d)[3], " on updates) are not listed.",
             " The table shows ", nrow(oth12d_table), " of the ", nrow(ans12d), " answers."),
      paste0("Answers are shown as given; answers in other languages are shown in English translation.",
             if (n_cut12d > 0) paste0(" Answers longer than ", max_chars12d, " characters are shortened (…).") else ""),
      "The lead of an update is that of the respondent's organization.",
      note_leads),
    colwidths = ncol(oth12d_table)
  ) %>%
  fontsize(size = 7, part = "footer") %>%
  set_caption(
    caption = as_paragraph(
      as_chunk(
        paste0("Table 2.12.d: Other official purposes described in ", survey_year, ", by theme"),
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
ar.2.12.d

if (bExport == 1){
  save_as_html(ar.2.12.d, path= "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/ar.2.12.d.html")
}
}   # end of the 2.12.d table code (not run)
