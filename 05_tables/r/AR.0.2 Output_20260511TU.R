# ======================================================
# Add to Word document
# ======================================================

library(officer)
library(glue)

# ======================================================
# Page layout definitions
# ======================================================

footer_section <- fpar(
  ftext("Page ", prop = fp_text(font.family = "Arial", font.size = 10)),
  run_word_field(field = "PAGE"),
  ftext(" of ", prop = fp_text(font.family = "Arial", font.size = 10)),
  run_word_field(field = "NUMPAGES")
)

default_section <- prop_section(
  page_size      = page_size(),
  page_margins   = page_mar(top=0.5, bottom=0.5, left=0.5, right=0.5, header=0.1, footer=0.1),
  footer_default = block_list(footer_section)
)

landscape_section <- prop_section(
  page_size      = page_size(orient = "landscape"),
  page_margins   = page_mar(top=0.5, bottom=0.5, left=0.5, right=0.5, header=0.5, footer=0.1),
  footer_default = block_list(footer_section)
)

# ======================================================
# Helper: center flextables
# ======================================================

center_table <- function(ft) {
  set_table_properties(ft, layout = "autofit", width = 1, align = "center")
}

table_names <- c(
  "ar.1.1", "ar.1.2", "ar.1.3", "ar.1.4.a", "ar.1.4.b", "ar.1.5", "ar.1.6", "ar.1.7.a", "ar.1.7.b", "ar.1.7.c",
  "ar.2.1", "ar.2.2", "ar.2.3", "ar.2.4", "ar.2.5", "ar.2.6", "ar.2.7", "ar.2.8", "ar.2.9", "ar.2.10", "ar.2.11",
  "ar.2.12.a", "ar.2.12.b", "ar.2.12.c", "ar.2.12.d", "ar.2.13", "ar.2.14.a", "ar.2.14.b", "ar.2.14.c", "ar.2.15",
  "ar.3.1", "ar.3.2",
  "ar.4.1", "ar.4.2",
  "ar.5.1", "ar.5.2",
  "ar.6.1", "ar.6.2"
)

for (name in table_names) {
  if (exists(name)) assign(name, center_table(get(name)))
}

# ======================================================
# Helper: AR reference text
# ar_refs and survey_year come from AR.0.1
# ======================================================

get_ar_ref <- function(key) {
  if (!is.null(key) && key %in% names(ar_refs)) {
    glue("Annual Report: {ar_refs[key]}")
  } else {
    "Not in Annual Report"
  }
}

# ======================================================
# Helper: table heading block (styled fpar only, NOT a Word heading)
#
# Table names are formatted text that looks like a heading —
# they do NOT appear in the Word ToC. Only section headings do.
#
# Structure:
#   1. Table name    - bold, secondary_color, 12pt
#   2. AR reference  - italic, 9pt, dark gray
#   3. [KEY FINDING] - bold, black
#   4. [NARRATIVE]   - italic, gray
# ======================================================

add_table_header <- function(doc, table_label, table_title, ar_key = NULL) {
  
  doc <- body_add_fpar(doc, fpar(
    ftext(
      glue("Table {table_label}: {table_title}"),
      prop = fp_text(font.family = "Arial", font.size = 12, bold = TRUE, color = secondary_color)
    ),
    fp_p = fp_par(text.align = "left", line_spacing = 1.15, padding.top = 8, padding.bottom = 4)
  ))
  
  doc <- body_add_fpar(doc, fpar(
    ftext(
      glue("({get_ar_ref(ar_key)})"),
      prop = fp_text(font.family = "Arial", font.size = 9, italic = TRUE, color = "#595959")
    ),
    fp_p = fp_par(text.align = "left", line_spacing = 1.15, padding.top = 2, padding.bottom = 6)
  ))
  
  doc <- body_add_fpar(doc, fpar(
    ftext(
      "[KEY FINDING - replace with bold lead sentence summarising the main result]",
      prop = fp_text(font.family = "Arial", font.size = 10, bold = TRUE, color = "black")
    ),
    fp_p = fp_par(text.align = "left", line_spacing = 1.15, padding.top = 4, padding.bottom = 6)
  ))
  
  doc <- body_add_fpar(doc, fpar(
    ftext(
      "[NARRATIVE - add 1-2 paragraphs of analysis here]",
      prop = fp_text(font.family = "Arial", font.size = 10, italic = TRUE, color = "#767676")
    ),
    fp_p = fp_par(text.align = "left", line_spacing = 1.15, padding.top = 4, padding.bottom = 10)
  ))
  
  doc
}

# ======================================================
# Initialize document
# ======================================================

word_doc <- read_docx() %>%
  body_set_default_section(default_section)

# ======================================================
# Cover / title page
# ======================================================

word_doc <- word_doc %>%
  body_add_fpar(fpar(
    ftext(
      paste0("GAIN Survey Annex to EGRISS ", survey_year, " Annual Report"),
      prop = fp_text(font.family = "Arial", font.size = 16, bold = TRUE)
    ),
    fp_p = fp_par(text.align = "center")
  ))

# Manual ToC list (unchanged from original)
list_items <- c(
  "", "", "", "", "", "",
  "List of Tables:",
  "", "", "", "",
  "Section 1: Overall Trends:",
  glue("    Table 1.1: Trend of IRRS, IRIS and IROSS implementation examples by year (AR: {ar_refs['1.1']})"),
  glue("    Table 1.2: Breakdown of IRRS, IRIS and IROSS implementation examples in {survey_year} (AR: {ar_refs['1.2']})"),
  glue("    Table 1.3: Breakdown of mixed-use examples of IRRS, IRIS and IROSS implementation in {survey_year} (AR: {ar_refs['1.3']})"),
  glue("    Table 1.4.a: Overview of all data sources and tools in reported examples in {survey_year} (AR: {ar_refs['1.4.a']})"),
  glue("    Table 1.4.b: Overview of main data source and tools in reported examples, {survey_year} (Not in AR)"),
  glue("    Table 1.5: Count of countries reporting IRRS, IRIS and IROSS implementation examples by region in {survey_year} (Not in AR)"),
  glue("    Table 1.6: Overall country-led examples by region in {survey_year} (AR: {ar_refs['1.6']})"),
  "",
  "Section 2: Analysis of example implementation:",
  glue("    Table 2.1: Institution-led examples by level of implementation in {survey_year} (AR: {ar_refs['2.1']})"),
  glue("    Table 2.2: Inclusion of national population in reported census, survey and administrative data examples, in {survey_year} (Not in AR)"),
  glue("    Table 2.3: Policy use awareness among IRRS, IRIS and IROSS implementation examples in {survey_year} (AR: {ar_refs['2.3']})"),
  glue("    Table 2.4: Breakdown of policy use awareness among IRRS, IRIS and IROSS implementation examples by main data source in {survey_year} (Not in AR)"),
  glue("    Table 2.5: Components of IRRS, IRIS and IROSS Recommendations most frequently used by example lead in {survey_year} (AR: {ar_refs['2.5']})"),
  glue("    Table 2.6: Overview of examples facing challenges with implementation, including types of challenges faced, in {survey_year} (AR: {ar_refs['2.6']})"),
  glue("    Table 2.7: Overview of examples facing challenges with IRRS, IRIS and IROSS application, including types of challenges faced in {survey_year} (Not in AR)"),
  glue("    Table 2.8: Overview of country-led examples with implementation partnerships in {survey_year} (AR: {ar_refs['2.8']})"),
  glue("    Table 2.9: Mentions of partnership organizations in country-led examples in {survey_year} (AR: {ar_refs['2.9']})"),
  glue("    Table 2.10: Expected length of time for implementation of examples reported in {survey_year} (Not in AR)"),
  glue("    Table 2.11: Uses of the results of IRRS, IRIS and IROSS implementation examples in {survey_year} (Not in AR)"),
  glue("    Table 2.12.a: Uses of the results of examples reported in earlier rounds, updated in {survey_year} (Not in AR)"),
  glue("    Table 2.12.b: Uses of the results of all examples reported or updated in {survey_year} (Not in AR)"),
  glue("    Table 2.12.c: How the results were used: other official purposes described, {survey_year} (Not in AR)"),
  glue("    Table 2.12.d: Other official purposes described in {survey_year}, by theme (Not in AR)"),
  glue("    Table 2.13: Status and progress of examples reported in earlier rounds, {survey_year} (Not in AR)"),
  glue("    Table 2.14.a: Partnerships and type of support in {survey_year} (Not in AR)"),
  glue("    Table 2.14.b: Partners most often named as providing financial support in {survey_year} (Not in AR)"),
  glue("    Table 2.14.c: Partners most often named as providing technical support in {survey_year} (Not in AR)"),
  glue("    Table 2.15: Sources of financing of examples in {survey_year} (Not in AR)"),
  "",
  "Section 3: Methodological developments:",
  glue("    Table 3.1: Analysis of GAIN respondents by position and coverage of migration statistics in {survey_year} (Not in AR)"),
  glue("    Table 3.2: Breakdown of identification questions used in survey and census sources by example lead in {survey_year} (Not in AR)"),
  "",
  "Section 4: EGRISS publications:",
  glue("    Table 4.1: Visibility of IRRS, IRIS and IROSS publications in {survey_year} (Not in AR)"),
  glue("    Table 4.2: Impact of EGRISS-developed publications on example implementation in {survey_year} (Not in AR)"),
  "",
  "Section 5: GRF Pledges:",
  glue("    Table 5.1: Update on implementation of GRF pledges on statistical inclusion in {survey_year} (Not in AR)"),
  glue("    Table 5.2: Linkages of GAIN {survey_year} Examples with GRF pledges on statistical inclusion (Not in AR)"),
  "",
  "Section 6: Future Examples:",
  glue("    Table 6.1: Future examples using main type of data source or tool by implementation group (AR: {ar_refs['6.1']})"),
  glue("    Table 6.2: Breakdown of future example implementation by population group, region, example lead, and main data source (Not in AR)")
)

for (item in list_items) {
  word_doc <- word_doc %>%
    body_add_fpar(fpar(
      ftext(item, prop = fp_text(font.family = "Arial", font.size = 8)),
      fp_p = fp_par(text.align = "left", line_spacing = 1)
    ))
}

# ======================================================
# Document body
#
# Section headings use body_add_par(..., style = "heading X")
# so they appear in Word's automatic Table of Contents.
# If your Word template adds numbering to heading styles,
# remove it via: Home > Multilevel List > None.
# ======================================================

word_doc <- body_add_break(word_doc)

# ----------------------------------------------------------
# Introduction  (heading 1 — appears in ToC)
# ----------------------------------------------------------

word_doc <- body_add_par(word_doc, "Introduction", style = "heading 1")
word_doc <- body_add_fpar(word_doc, fpar(
  ftext(
    "[Introduction text goes here]",
    prop = fp_text(font.family = "Arial", font.size = 10, italic = TRUE, color = "#767676")
  ),
  fp_p = fp_par(text.align = "left", line_spacing = 1.15, padding.bottom = 8)
))
word_doc <- body_add_break(word_doc)

# ----------------------------------------------------------
# Tables  (heading 1 — appears in ToC)
# ----------------------------------------------------------

word_doc <- body_add_par(word_doc, "Tables", style = "heading 1")

# ==========================================================
# Section 1  (heading 2 — appears in ToC)
# ==========================================================

word_doc <- body_add_par(word_doc, "Section 1. Overall Trends", style = "heading 2")

word_doc <- add_table_header(word_doc, "1.1",
                             "Trend of IRRS, IRIS and IROSS implementation examples by year", "1.1")
word_doc <- body_add_flextable(word_doc, ar.1.1)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "1.2",
                             glue("Breakdown of IRRS, IRIS and IROSS implementation examples in {survey_year}"), "1.2")
word_doc <- body_add_flextable(word_doc, ar.1.2)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "1.3",
                             glue("Breakdown of mixed-use examples of IRRS, IRIS and IROSS implementation in {survey_year}"), "1.3")
word_doc <- body_add_flextable(word_doc, ar.1.3)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "1.4.a",
                             glue("Overview of all data sources and tools in reported examples in {survey_year}"), "1.4.a")
word_doc <- body_add_flextable(word_doc, ar.1.4.a)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "1.4.b",
                             glue("Overview of main data source and tools in reported examples, {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.1.4.b)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "1.5",
                             glue("Count of countries reporting IRRS, IRIS and IROSS implementation examples by region in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.1.5)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "1.6",
                             glue("Overall country-led examples by region in {survey_year}"), "1.6")
word_doc <- body_add_flextable(word_doc, ar.1.6)
word_doc <- body_add_break(word_doc)

# New in 2026 (AR.1.7): countries using the Recommendations, and a country profile
word_doc <- add_table_header(word_doc, "1.7.a", glue("Countries using the Recommendations (country-led), by year and cumulative, 2021-{survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.1.7.a)
word_doc <- add_table_header(word_doc, "1.7.b", glue("Countries using the Recommendations through census, national surveys or administrative data, 2021-{survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.1.7.b)
word_doc <- body_add_break(word_doc)
word_doc <- add_table_header(word_doc, "1.7.c", glue("Country profile: {profile_name}, GAIN 2021-{survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.1.7.c)
word_doc <- body_add_break(word_doc)

# ==========================================================
# Section 2  (heading 2 — appears in ToC)
# ==========================================================

word_doc <- body_add_par(word_doc, "Section 2. Analysis of Implementation Examples", style = "heading 2")

word_doc <- add_table_header(word_doc, "2.1",
                             glue("Institution-led examples by level of implementation in {survey_year}"), "2.1")
word_doc <- body_add_flextable(word_doc, ar.2.1)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.2",
                             glue("Inclusion of national population in reported census, survey and administrative data examples, in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.2)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.3",
                             glue("Policy use awareness among IRRS, IRIS and IROSS implementation examples in {survey_year}"), "2.3")
word_doc <- body_add_flextable(word_doc, ar.2.3)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.4",
                             glue("Breakdown of policy use awareness among IRRS, IRIS and IROSS implementation examples by main data source in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.4)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.5",
                             glue("Components of IRRS, IRIS and IROSS Recommendations most frequently used by example lead in {survey_year}"), "2.5")
word_doc <- body_add_flextable(word_doc, ar.2.5)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.6",
                             glue("Overview of examples facing challenges with implementation, including types of challenges faced, in {survey_year}"), "2.6")
word_doc <- body_add_flextable(word_doc, ar.2.6)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.7",
                             glue("Overview of examples facing challenges with IRRS, IRIS and IROSS application, including types of challenges faced in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.7)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.8",
                             glue("Overview of country-led examples with implementation partnerships in {survey_year}"), "2.8")
word_doc <- body_add_flextable(word_doc, ar.2.8)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.9",
                             glue("Mentions of partnership organizations in country-led examples in {survey_year}"), "2.9")
word_doc <- body_add_flextable(word_doc, ar.2.9)
word_doc <- body_add_break(word_doc)

# -- Switch to landscape for 2.10 and 3.1 --
word_doc <- body_end_section_portrait(word_doc)

word_doc <- add_table_header(word_doc, "2.10",
                             glue("Expected length of time for implementation of examples reported in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.10)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.11",
                             glue("Uses of the results of IRRS, IRIS and IROSS implementation examples in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.11)
word_doc <- body_add_break(word_doc)

# New in 2026: uses of results incl. updates, updates on earlier examples, partnerships, financing
word_doc <- add_table_header(word_doc, "2.12.a",
                             glue("Uses of the results of examples reported in earlier rounds, updated in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.12.a)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.12.b",
                             glue("Uses of the results of all examples reported or updated in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.12.b)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.12.c",
                             glue("How the results were used: other official purposes described, {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.12.c)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.12.d",
                             glue("Other official purposes described in {survey_year}, by theme"))
word_doc <- body_add_flextable(word_doc, ar.2.12.d)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.13",
                             glue("Status and progress of examples reported in earlier rounds, {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.13)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.14.a",
                             glue("Partnerships and type of support in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.14.a)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.14.b",
                             glue("Partners most often named as providing financial support in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.14.b)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.14.c",
                             glue("Partners most often named as providing technical support in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.14.c)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "2.15",
                             glue("Sources of financing of examples in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.2.15)
word_doc <- body_add_break(word_doc)

# ==========================================================
# Section 3  (heading 2 — appears in ToC)
# ==========================================================

word_doc <- body_add_par(word_doc, "Section 3. Methodological Developments", style = "heading 2")

word_doc <- add_table_header(word_doc, "3.1",
                             glue("Analysis of GAIN respondents by position and coverage of migration statistics in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.3.1)
word_doc <- body_add_break(word_doc)

# -- Back to portrait --
word_doc <- body_end_section_landscape(word_doc)

word_doc <- add_table_header(word_doc, "3.2",
                             glue("Breakdown of identification questions used in survey and census sources by example lead in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.3.2)
word_doc <- body_add_break(word_doc)

# ==========================================================
# Section 4  (heading 2 — appears in ToC)
# ==========================================================

word_doc <- body_add_par(word_doc, "Section 4. EGRISS Publications", style = "heading 2")

word_doc <- add_table_header(word_doc, "4.1",
                             glue("Visibility of IRRS, IRIS and IROSS publications in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.4.1)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "4.2",
                             glue("Impact of EGRISS-developed publications on example implementation in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.4.2)
word_doc <- body_add_break(word_doc)

# ==========================================================
# Section 5  (heading 2 — appears in ToC)
# ==========================================================

word_doc <- body_add_par(word_doc, "Section 5. Global Refugee Forum Pledges", style = "heading 2")

word_doc <- add_table_header(word_doc, "5.1",
                             glue("Update on implementation of GRF pledges on statistical inclusion in {survey_year}"))
word_doc <- body_add_flextable(word_doc, ar.5.1)
word_doc <- body_add_break(word_doc)

word_doc <- add_table_header(word_doc, "5.2",
                             glue("Linkages of GAIN {survey_year} Examples with GRF pledges on statistical inclusion"))
word_doc <- body_add_flextable(word_doc, ar.5.2)
word_doc <- body_add_break(word_doc)

# ==========================================================
# Section 6  (heading 2 — appears in ToC)
# ==========================================================

word_doc <- body_add_par(word_doc, "Section 6. Future/Expected Examples", style = "heading 2")

word_doc <- add_table_header(word_doc, "6.1",
                             "Future examples using main type of data source or tool by implementation group", "6.1")
word_doc <- body_add_flextable(word_doc, ar.6.1)
word_doc <- body_add_break(word_doc)

# -- Switch to landscape for 6.2 --
word_doc <- body_end_section_portrait(word_doc)

word_doc <- add_table_header(word_doc, "6.2",
                             glue("Breakdown of future example implementation by population group, region, example lead, and main data source"))
word_doc <- body_add_flextable(word_doc, ar.6.2)
word_doc <- body_add_break(word_doc)

# -- Back to portrait --
word_doc <- body_end_section_landscape(word_doc)

# ==========================================================
# Maps of Examples  (heading 1 — appears in ToC)
# ==========================================================

word_doc <- body_add_par(word_doc, "Maps of Examples", style = "heading 1")
word_doc <- body_add_par(word_doc, paste0("Map of Examples (", survey_year, ")"), style = "Image Caption")
map_png <- "EGRISS GAIN Survey 2026/08 Output/13 Export Tables/final_combined_maps.png"   # made by the map script (AR.7.1), not run by default
if (file.exists(map_png)) {
  word_doc <- body_add_img(word_doc, src = map_png, width = 5.5, height = 7.5)
} else {
  word_doc <- body_add_par(word_doc, "[Map to be added: run the map script for 2026 to create final_combined_maps.png]", style = "Normal")
}

# ==========================================================
# Annexes  (heading 1 — appears in ToC, content added manually)
# ==========================================================

word_doc <- body_add_par(word_doc, "Annexes", style = "heading 1")
word_doc <- body_add_fpar(word_doc, fpar(
  ftext(
    "[Annex content goes here]",
    prop = fp_text(font.family = "Arial", font.size = 10, italic = TRUE, color = "#767676")
  ),
  fp_p = fp_par(text.align = "left", line_spacing = 1.15, padding.bottom = 8)
))

word_doc <- body_end_section_continuous(word_doc)

# ======================================================
# Save the Word Document
# ======================================================

current_date     <- format(Sys.Date(), "%Y-%m-%d")
word_output_file <- file.path(working_dir, paste0("GAIN_Tables_", survey_year, "_", current_date, ".docx"))
print(word_doc, target = word_output_file)
message("GAIN ", survey_year, " tables saved at: ", word_output_file)