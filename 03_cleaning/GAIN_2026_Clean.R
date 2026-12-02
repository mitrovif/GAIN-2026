# ======================================================================
# GAIN 2026: Kobo export -> analysis-ready files (2021-2026)
# Written 29 Nov 2026. Replaces the 2025 "R Clean and Align" script for this round:
#   - columns are matched by their Kobo LABEL (not by position), so a changed form cannot silently mislabel them;
#   - the 2025 analysis-ready files are the history (2021-2025) and are appended to, never re-cleaned;
#   - derived variables follow the 2025 rules (g_conled step 34, g_recuse step 45, regions step 37, country names step 36);
#   - the review decisions (Data review tab of the GAIN Outreach Desk) decide which forms and examples are excluded:
#       06 Data Cleaning/01 Input/GAIN_2026_review_decisions.csv  (final = exclude | keep).
# Outputs in 10 Data/01 Analysis Ready Files/:
#   analysis_ready_group_roster.xlsx      examples 2021-2026, excluded 2026 examples removed (what the tables read)
#   analysis_ready_main_roster.xlsx       respondents 2021-2026, duplicate forms and consent "No" removed
#   analysis_ready_group_roster2.xlsx     future examples reported in 2026 (planned for 2027), same layout as 2025
#   analysis_ready_repeat_PRO11_PRO12.xlsx  components of the recommendations used, 2025 + 2026
#   audit_2026_examples.xlsx              every 2026 example with g_exclude / g_dup / g_threshold / g_repeat and the reason
# ======================================================================

suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(readxl); library(openxlsx); library(stringr); library(purrr) })

survey_year <- 2026
base <- Sys.getenv("GAIN_BASE", unset = file.path(path.expand("~"), "Library", "CloudStorage", "OneDrive-SharedLibraries-UNHCR 2",
  "EGRISS Secretariat - Documents", "905 - Implementation of Recommendations", "01_GAIN Survey", "Integration & GAIN Survey"))
y26 <- file.path(base, "EGRISS GAIN Survey 2026"); y25 <- file.path(base, "EGRISS GAIN Survey 2025")
export_file <- list.files(file.path(y26, "05 Data Collection", "Data Archive"), pattern = "^Global_Annual_Inclusion_Survey_2026.*\\.xlsx$", full.names = TRUE) %>% sort() %>% tail(1)
hist_dir    <- file.path(y25, "10 Data", "01 Analysis Ready Files")
clean_wb    <- file.path(y25, "06 Data Cleaning", "01 Input", "EGRISS_GAIN_2025_-_Data Clean.xlsx")   # iso_mapping, country_name, inst_code_errata
decisions_f <- Sys.getenv("GAIN_DECISIONS", file.path(y26, "06 Data Cleaning", "01 Input", "GAIN_2026_review_decisions.csv"))   # GAIN_DECISIONS: a test decisions file
out_dir     <- Sys.getenv("GAIN_OUT", unset = file.path(y26, "10 Data", "01 Analysis Ready Files"))   # set GAIN_OUT to a local folder if OneDrive is slow to sync
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
message("Kobo export: ", basename(export_file))

# ---------- helpers ----------
strip <- function(x) x %>% str_replace_all("<[^>]+>", "") %>% str_replace_all("\\*\\*", "") %>% str_replace_all("\\$\\{[^}]+\\}", "X") %>% str_squish() %>% str_to_lower()   # 1 Dec 2026: also drops markdown bold (**...**), used in the ESCWA form
# 1 Dec 2026 (data cleaning issue 13): the ESCWA Kobo form ("GAIN 2026 + ESCWA regional module") has the same GAIN questions
# and was not read before. Its rows are added to every sheet of the main export: each main column takes the ESCWA column with
# the same label (formatting removed; the k-th column of a label takes the k-th one), the ESCWA module (ESC_ questions) is not
# read, and ESCWA row numbers (_index, _parent_index) get ESCWA_OFFSET added so they never meet the main form's.
# The ESCWA form has no consent question (INT02 stays empty, so its forms count as consenting) and no text on how results are used (PRO14C).
escwa_file <- list.files(file.path(y26, "05 Data Collection", "Data Archive"), pattern = "^GAIN_2026__ESCWA.*\\.xlsx$", full.names = TRUE) %>% sort() %>% tail(1)
ESCWA_OFFSET <- 9000
if (length(escwa_file)) message("ESCWA Kobo export: ", basename(escwa_file))
read_one <- function(f, sheet) read_excel(f, sheet = sheet, col_types = "text", .name_repair = "minimal")
read_sheet <- function(sheet) {
  d <- read_one(export_file, sheet); lab <- strip(names(d))
  sname <- if (is.numeric(sheet)) excel_sheets(export_file)[sheet] else sheet
  if (length(escwa_file) && (is.numeric(sheet) || sname %in% excel_sheets(escwa_file))) {
    e <- read_one(escwa_file, sheet); le <- strip(names(e))
    key <- function(l) paste0(l, "#", ave(seq_along(l), l, FUN = seq_along))
    pos <- match(key(lab), key(le))
    # main-form columns with no same-label column in the ESCWA form, taken from the ESCWA question that holds the same answer
    alias <- c("pro09" = "^when preparing and implementing x, have you included components from")   # use of the Recommendations (main: calculated PRO09, 01/02/08; ESCWA: the question, Yes/No/Don't know)
    for (k in names(alias)) { j <- which(lab == k & is.na(pos)); i <- which(str_detect(le, alias[[k]])); if (length(j) && length(i)) pos[j[1]] <- i[1] }
    cols <- lapply(seq_along(lab), function(j) {
      v <- if (is.na(pos[j])) rep(NA_character_, nrow(e)) else e[[pos[j]]]
      if (names(d)[j] %in% c("_index", "_parent_index")) v <- ifelse(is.na(v), v, as.character(as.numeric(v) + ESCWA_OFFSET))
      v })
    d <- tibble::as_tibble(setNames(lapply(seq_along(lab), function(j) c(d[[j]], cols[[j]])), names(d)), .name_repair = "minimal")
    message("  ", sname, ": ", nrow(e), " ESCWA rows added (", sum(!is.na(pos)), " of ", length(lab), " columns found in the ESCWA form)")
  }
  attr(d, "lab") <- lab; d
}
# column whose stripped label matches `pat` (regex); nth match; NA vector if absent
pick <- function(d, pat, nth = 1, fixed = FALSE) {
  i <- which(if (fixed) attr(d, "lab") == strip(pat) else str_detect(attr(d, "lab"), pat))
  if (length(i) < nth) { warning("No column for: ", pat); return(rep(NA_character_, nrow(d))) }
  d[[i[nth]]]
}
yn <- function(x) case_when(x %in% c("Yes", "01", "1") ~ 1, x %in% c("No", "02", "2") ~ 2, x %in% c("Don't know", "08", "8") ~ 8, x %in% c("No response", "09", "9") ~ 9, TRUE ~ NA_real_)
num <- function(x) suppressWarnings(as.numeric(x))
# years: Kobo date answers come as Excel day numbers (46023 = 2026-01-01); 2958101 (31 Dec 9999) = open-ended, kept as 9999 like 2025
yr  <- function(x) { n <- suppressWarnings(as.numeric(x)); ifelse(!is.na(n) & n > 3000, as.numeric(format(as.Date(pmin(n, 2958101), origin = "1899-12-30"), "%Y")), suppressWarnings(as.numeric(substr(x, 1, 4)))) }
# 2026 recode (Filip, 29 Nov 2026): present 2026 recommendation labels the way 2021-2025 did (upper-case English)
rec_map <- c("None of these were used in this example" = "NONE OF THESE WERE USED IN THIS EXAMPLE",
             "Ninguna de estas se utiliz\u00f3 en este ejemplo" = "NONE OF THESE WERE USED IN THIS EXAMPLE",
             "Aucune de ces recommandations n'a \u00e9t\u00e9 utilis\u00e9e dans cet exemple" = "NONE OF THESE WERE USED IN THIS EXAMPLE",
             "\u041d\u0438 \u043e\u0434\u043d\u0430 \u0438\u0437 \u043d\u0438\u0445 \u043d\u0435 \u0438\u0441\u043f\u043e\u043b\u044c\u0437\u043e\u0432\u0430\u043b\u0430\u0441\u044c \u0432 \u044d\u0442\u043e\u043c \u043f\u0440\u0438\u043c\u0435\u0440\u0435" = "NONE OF THESE WERE USED IN THIS EXAMPLE",
             "\u0627\u0644\u062a\u0648\u0635\u064a\u0627\u062a \u0627\u0644\u062f\u0648\u0644\u064a\u0629 \u0628\u0634\u0623\u0646 \u0625\u062d\u0635\u0627\u0621\u0627\u062a \u0627\u0644\u0644\u0627\u062c\u0626\u064a\u0646" = "IRRS",
             "Don't know" = "DON'T KNOW", "NO SABE" = "DON'T KNOW", "No sabe" = "DON'T KNOW", "NE SAIT PAS" = "DON'T KNOW", "Ne sait pas" = "DON'T KNOW",
             # fix request 30 Nov: every "don't know" in one code whatever the language; Arabic IRIS label
             "Je ne sais pas" = "DON'T KNOW", "JE NE SAIS PAS" = "DON'T KNOW", "No lo s\u00e9" = "DON'T KNOW", "NO LO S\u00c9" = "DON'T KNOW", "No s\u00e9" = "DON'T KNOW",
             "\u041d\u0435 \u0437\u043d\u0430\u044e" = "DON'T KNOW", "\u041d\u0415 \u0417\u041d\u0410\u042e" = "DON'T KNOW", "\u0644\u0627 \u0623\u0639\u0631\u0641" = "DON'T KNOW",
             "\u0625\u064a\u0631\u0633" = "IRIS", "DON\u2019T KNOW" = "DON'T KNOW", "Don\u2019t know" = "DON'T KNOW")   # one apostrophe for "don't know" in every year
rec26 <- function(x) { x <- str_squish(x); for (k in names(rec_map)) x <- str_replace_all(x, fixed(k), rec_map[[k]]); x }
dummy <- function(d, stem, opt) num(pick(d, paste0(stem, ".*/", opt, "$")))
# option column with the most answers when Kobo exported two versions of the same option (an older form version left an empty copy)
dummy_best <- function(d, stem, opt) { i <- which(str_detect(attr(d, "lab"), paste0(stem, ".*/", opt, "$"))); if (!length(i)) return(rep(NA_real_, nrow(d)))
  num(d[[i[which.max(sapply(i, function(j) sum(!is.na(d[[j]]))))]]]) }

# ---------- read ----------
main_raw  <- read_sheet(1)
group_raw <- read_sheet("group_roster")
g2_raw    <- read_sheet("group_roster2")
rep_raw   <- read_sheet("repeat_PRO11_PRO12")
upd_raw   <- read_sheet("repeat_prev_projects")   # 2026 updates on examples reported in earlier rounds
dec <- read.csv(decisions_f, stringsAsFactors = FALSE, na.strings = c("", "NA"), colClasses = "character")
message(nrow(main_raw), " forms, ", nrow(group_raw), " examples, ", nrow(dec), " review decisions")

# ---------- respondents (main roster) ----------
main <- tibble(
  index         = num(main_raw[["_index"]]),
  `_id` = main_raw[["_id"]], `_uuid` = main_raw[["_uuid"]], `_submission_time` = main_raw[["_submission_time"]],
  `_validation_status` = main_raw[["_validation_status"]], `_submitted_by` = main_raw[["_submitted_by"]], `__version__` = main_raw[["__version__"]],   # 2026 align: Kobo metadata as in 2025
  start = main_raw[["start"]], end = main_raw[["end"]],
  INT02         = pick(main_raw, "^the egriss secretariat conducts the"),
  LOC01_lab     = pick(main_raw, "^are you filling information on behalf of a national statistical office"),
  LOC03         = pick(main_raw, "^what country is your organization located in"),
  LOC04_lab     = pick(main_raw, "^are you reporting on examples at the national level"),
  organization  = main_raw[["organization"]],
  morganization = main_raw[["morganization"]],
  FOC02         = pick(main_raw, "^please provide information about your position in"),
  PRO01         = yn(pick(main_raw, "^has x started planning, implementing or has completed any example")),
  PRO01A        = yn(pick(main_raw, "^if there were no relevant activities to report on from")),
  count_PRO02A  = num(main_raw[["count_PRO02A"]]),
  FPR01         = yn(pick(main_raw, "^are there specific upcoming relevant examples in")),
  ACT02         = yn(pick(main_raw, "would x be interested in finding out more about egriss membership")),
  ACT03         = yn(pick(main_raw, "^have you ever seen or received any of the egriss publications")),
  ACT05         = yn(pick(main_raw, "^did x impact your work or organization")),
  FOL04         = pick(main_raw, "^do you have any additional comments or suggestions")
) %>% mutate(
  year = survey_year, pindex2 = as.numeric(sprintf("%d%04d", survey_year, index)),
  LOC01 = case_when(str_detect(LOC01_lab, "^Country NSS") ~ 1, str_detect(LOC01_lab, "^International") ~ 2,
                    str_detect(LOC01_lab, "^Civil society|^Academia") ~ 3, TRUE ~ NA_real_),
  LOC04 = case_when(str_detect(LOC04_lab, "^National") ~ 1, str_detect(LOC04_lab, "^Sub") ~ 2, !is.na(LOC04_lab) ~ 6, TRUE ~ NA_real_),
  morganization = str_to_upper(coalesce(morganization, organization)), mcountry = LOC03,
  # FOC02A (position scope) was coded by hand in earlier rounds; this is a keyword draft for 2026, flagged for review
  FOC02A = case_when(is.na(FOC02) | str_squish(FOC02) == "" ~ 9,
                     str_detect(str_to_lower(FOC02), "director|head|chief|deputy|commissioner|president|chair|representative|manager of the") ~ 3,
                     str_detect(str_to_lower(FOC02), "migra") ~ 1,
                     str_detect(str_to_lower(FOC02), "refugee|idp|displac|stateless|asylum|protection") ~ 2,
                     TRUE ~ 8),
  FOC02A_auto = 1)
# ACT04 publications seen, ACT06 impacts (multi-select dummies, 2025 letters)
act4 <- c(A = "irrs recommendations", B = "iris recommendations", C = "iross recommendations", D = "external publications", E = "annual report",
          F = "promotional materials", G = "revised compilers manual", H = "methodological paper", I = "gain tables", J = "webinars", X = "other", Z = "don't know")
for (k in names(act4)) main[[paste0("ACT04.", k)]] <- num(pick(main_raw, paste0("^what egriss publications have you ever received or seen\\?/", act4[[k]])))
# 2026 align: 2025 letters are A-E (2025 step 20 renamed ACT06/B..F to ACT06.A..E; ACT06 itself is the list), plus X other and Z don't know
act6 <- c(A = "increased general knowledge", B = "enhanced data collection", C = "supported training", D = "aided in effective dissemination", E = "facilitated data integration",
          X = "other$", Z = "don't know$")
for (k in names(act6)) main[[paste0("ACT06.", k)]] <- num(pick(main_raw, paste0("impact your organization\\?/", act6[[k]])))

# 2026 align: respondent fields carried by 2021-2025 (2025 var_main names), same sheet (main), same coding as 2025
lst <- function(x) str_replace_all(str_to_upper(str_squish(x)), "DON'T KNOW", "DON\u2019T KNOW")   # multi-select list: upper-case labels joined by spaces, 2025 apostrophe
up_lab <- function(x) ifelse(is.na(x) | x == "Other", x, str_to_upper(str_squish(x)))             # select_one organisation labels were upper-case in 2024-2025 ("Other" kept)
inst <- function(n) pick(main_raw, "^name of your institution/organization:$", nth = n)            # 1 academia, 2 international org, 3 national (NSS), 4 CSO/other (form order)
main <- bind_cols(main, tibble(   # tibble(), not mutate(): inside mutate() dplyr reads pick() as its own verb
  today         = main_raw[["today"]],
  LOC01A        = case_when(pick(main_raw, "^are you providing information about work of your civil society organization") == "Global" ~ 1,
                            pick(main_raw, "^are you providing information about work of your civil society organization") == "National" ~ 2, TRUE ~ NA_real_),  # 2025 step 21: GLOBAL 1, NATIONAL 2
  LOC01B        = up_lab(pick(main_raw, "^please select your organization\\.$")),
  LOC01B_label  = main_raw[["LOC01B_label"]],
  LOC02         = pick(main_raw, "^what region is your organization located in\\?$"),
  LOC04A        = pick(main_raw, "^please elaborate on other administrative level you are reporting on"),
  LOC05         = pick(main_raw, "^what administrative unit within the country are you reporting for"),
  LOC06         = up_lab(inst(2)),
  LOC06_UNCT    = pick(main_raw, "^please select the country of the un country team"),
  LOC06A        = up_lab(inst(3)),
  UNHCR_Level   = str_to_upper(pick(main_raw, "^are you providing information on behalf of regional unhcr bureau or a country office")),
  Bureau        = pick(main_raw, "^what bureau is your office located in"),
  LOC06C        = pick(main_raw, "^which country office are you located in"),
  LOC06_3       = coalesce(inst(4), inst(1)),   # free-text name (CSO/other); academia (a 2026 list) went here in 2025 too
  LOC06_2_other = pick(main_raw, "^if other, please specify$"),
  LOC06_2_label = main_raw[["LOC06_2_label"]], LOC06_2_label2 = main_raw[["LOC06_2_label2"]],
  LOC06_label   = main_raw[["LOC06_label"]],   LOC06_label2   = main_raw[["LOC06_label2"]], LOC06_4 = main_raw[["LOC06_4"]],
  FOC01A        = pick(main_raw, "^first name\\?$", nth = 1), FOC01B = pick(main_raw, "^last name\\?$", nth = 1),
  FOC01C        = pick(main_raw, "^title \\(mr, ms"), NameFOC01 = main_raw[["NameFOC01"]],
  FOC03A        = pick(main_raw, "^please provide your email\\.$"),
  FOC04A        = yn(pick(main_raw, "^are there any more people from x you would like to acknowledge")),
  !!!setNames(lapply(1:10, function(i) main_raw[[paste0("NameFOC04_", i)]]), paste0("NameFOC04_", 1:10)),
  FOL01         = yn(pick(main_raw, "^are there any additional focal points for follow-up questions")),
  FOL02A        = pick(main_raw, "^first name\\?$", nth = 2), FOL02B = pick(main_raw, "^last name\\?$", nth = 2),
  FOL02C        = pick(main_raw, "^title \\(mr, mrs"), FOL02D = pick(main_raw, "^email address\\?$"),
  FOL03         = pick(main_raw, "^can you please provide a focal person's email"),
  `_status`     = main_raw[["_status"]],
  UPD01         = pick(main_raw, "^based on information provided in previous egriss monitoring surveys"),
  count_prev_projects = main_raw[["count_prev_projects"]],
  count_FPR02   = main_raw[["count_FPR02"]], organizationGRF = main_raw[["organizationGRF"]], pledgesavailable = main_raw[["pledgesavailable"]],
  GRF02         = yn(pick(main_raw, "^are you aware of the multistakeholder pledges on the inclusion")),
  GRF03         = pick(main_raw, "has submitted this pledge/these pledges during grf"),
  count_pledges = main_raw[["count_pledges"]],
  ACT04         = lst(pick(main_raw, "^what egriss publications have you ever received or seen\\?$")), count_ACT04 = main_raw[["count_ACT04"]],
  ACT06         = lst(pick(main_raw, "^how did x impact your organization\\?$")),
  ACT06_other   = pick(main_raw, "^please specify how else x impacted your organization"),
  END01         = pick(main_raw, "^thank you for taking the time to participate in our survey")))

# ---------- examples (group roster) ----------
G <- group_raw
src_code <- c("Survey" = "SURVEY", "Administrative data" = "ADMINISTRATIVE DATA", "Census" = "CENSUS", "Data integration" = "DATA INTEGRATION",
              "Non-traditional" = "NON-TRADITIONAL", "Strategy" = "STRATEGY", "Guidance/toolkit" = "GUIDANCE/TOOLKIT", "Workshop/training" = "WORKSHOP/TRAINING", "Other" = "OTHER")
src_letter <- c(A = "survey", B = "administrative data", C = "census", D = "data integration", E = "non-traditional", F = "strategy", G = "guidance/toolkit", H = "workshop/training", X = "other")
grp <- tibble(
  index = num(G[["_index"]]), parent_index = num(G[["_parent_index"]]), parent_table_name = G[["_parent_table_name"]],
  submission__id = G[["_submission__id"]], submission__uuid = G[["_submission__uuid"]], submission__submission_time = G[["_submission__submission_time"]],
  # 2026 align: the other Kobo metadata columns the 2025 file carries
  submission__validation_status = G[["_submission__validation_status"]], submission__status = G[["_submission__status"]], submission__submitted_by = G[["_submission__submitted_by"]],
  submission___version__ = G[["_submission___version__"]],
  PRO02A = G[["_PRO02A"]],
  PRO03B_lab = pick(G, "^is (the )?x implemented on global, regional or country level"),
  PRO03C = pick(G, "^please select the country:?$"),
  PRO03D_lab = pick(G, "^is x led mainly by a national organization or by an international"),
  PRO04 = pick(G, "^what year did x start"), PRO05 = pick(G, "^what year is x intended to be finished"),
  phase_lab = pick(G, "^in which phase of implementation is the x currently in"),
  PRO06A = pick(G, "^please elaborate on other phase of implementation"),
  PRO07 = pick(G, "^which of these populations is x focusing on\\?$"),
  PRO07.A = dummy(G, "which of these populations is x focusing on\\?", "refugees"),
  PRO07.B = dummy(G, "which of these populations is x focusing on\\?", "idps"),
  PRO07.C = dummy(G, "which of these populations is x focusing on\\?", "stateless"),
  PRO07.X = dummy(G, "which of these populations is x focusing on\\?", "other"),
  PRO07.H = dummy(G, "which of these populations is x focusing on\\?", "host communities"),
  PRO07a = pick(G, "^please elaborate on other populations captured in"),
  PRO08_lab = pick(G, "^what is the main data source or tool used to collect data on"),
  PRO08_other = pick(G, "^please elaborate on other sources used for"),
  PRO08A = yn(pick(G, "^in addition to x, does x use any other data sources or tools")),
  PRO08B_other = pick(G, "^please specify what other data sources or tools are used for"),
  PRO08C_lab = pick(G, "^does x cover only x, or the national population as well"),
  PRO09 = yn(G[["PRO09"]]),
  PRO10 = pick(G, "^which recommendations developed within egriss have you included in your x\\?$"),
  PRO10.A = dummy(G, "which recommendations developed within egriss have you included", "irrs"),
  PRO10.B = dummy(G, "which recommendations developed within egriss have you included", "iris"),
  PRO10.C = dummy(G, "which recommendations developed within egriss have you included", "iross"),
  PRO10.Z = dummy(G, "which recommendations developed within egriss have you included", "don't know"),
  count_recommendations = num(G[["count_recommendations"]]), recommendations = na_if(str_squish(str_remove_all(G[["recommendations"]], "\\bundefined\\b")), ""),
  PRO13 = pick(G, "^please provide a short description of the x:?$"),
  PRO13B = yn(pick(G, "^does your organization use identification questions to collect data")),
  PRO13CA = dummy(G, "which of the identification question have been used", "forced to flee"),
  PRO13CB = dummy(G, "which of the identification question have been used", "habitual residency"),
  PRO13CC = dummy(G, "which of the identification question have been used", "crossing a border"),
  PRO13CD = dummy(G, "which of the identification question have been used", "citizenship"),
  PRO13CE = dummy(G, "which of the identification question have been used", "international protection"),
  PRO13CX = dummy(G, "which of the identification question have been used", "other"),
  PRO13C_other = pick(G, "^please specify the other identification questions used"),
  PRO14 = yn(pick(G, "^are results \\(complete or partial\\) of the x publicly available")),
  PRO14A = pick(G, "^please share a link to the result of the x"),
  PRO14B_lab = pick(G, "have the results of the x been used, or are they planned to be used, for any of the following\\?$"),
  # fix request 30 Nov: in 2026 this is a multi-select of the uses (2025 asked yes/no plus an open PRO14C); kept as new 2026 variables for separate analysis
  PRO14B_use   = str_to_upper(str_squish(pick(G, "have the results of the x been used, or are they planned to be used, for any of the following\\?$"))),
  PRO14B_use.A = dummy(G, "for any of the following\\?", "national or sub-national strategy, plan or policy"),
  PRO14B_use.B = dummy(G, "for any of the following\\?", "law or regulation"),
  PRO14B_use.C = dummy(G, "for any of the following\\?", "decisions on budget or funding"),
  PRO14B_use.D = dummy(G, "for any of the following\\?", "reporting to international bodies.*"),
  PRO14B_use.E = dummy(G, "for any of the following\\?", "humanitarian or development response plan or programme"),
  PRO14B_use.X = dummy(G, "for any of the following\\?", "other official purpose"),
  PRO14B_use.Y = dummy(G, "for any of the following\\?", "not used for any official purpose.*"),
  PRO14B_use.Z = num(pick(G, "for any of the following\\?/don't know$", nth = 2)),
  PRO14B_other = pick(G, "^please specify the other official purpose"),   # request 30 Nov: how the results were used (open text, other purpose)   # the 1st "don't know" column belongs to an earlier yes/no version of the question
  PRO14C = pick(G, "^please provide a short description of how the results of this example are being used"),
  PRO15 = yn(pick(G, "^is the questionnaire for the x available")),
  PRO16 = pick(G, "^please share a link to the questionnaire used for the x"),
  PRO17 = yn(pick(G, "^next to x, were any partners, national or international ones, involved")),
  PRO18 = pick(G, "^please list partners that were involved in the x"),
  PRO19 = yn(pick(G, "^while implementing the x did your organization face any challenges\\?$")),
  PRO20A = pick(G, "^can you specify what other type of challenges you have faced"),
  PRO21 = yn(pick(G, "challenges in implementing recommendations")),
  # 2026 recode: the combined list columns 2024-2025 carry (ticked options as upper-case labels), built from the Kobo list columns
  PRO20  = str_to_upper(str_squish(pick(G, "^can you identify what type of challenges you have faced with the x\\?$"))),
  PRO22  = str_to_upper(str_squish(pick(G, "^what challenges did your organization face when implementing the recommendations in x\\?$"))),
  PRO13C = str_to_upper(str_squish(pick(G, "^which of the identification question have been used in x\\?$"))),
  PRO08B = str_to_upper(str_squish(pick(G, "^in addition to x, what other data sources or tools does x use\\?$"))),
  PRO22AA = pick(G, "^can you specify the other challenges your organization faced when implementing the recommendations")
)
p20 <- c(A = "non-response bias", B = "sampling errors", C = "identification of popu", D = "data confidentiality", E = "resource constraints", F = "political issues",
         G = "safety concerns", H = "timeliness and data qu", I = "limited technical capa", J = "lack of accessible gui", K = "no suitable sampling f", X = "other", Z = "don't know")
# ---- request 30 Nov: theme of each "other official purpose" answer (coded by hand in 01 Input; English given where the answer is not)
use_code_f <- file.path(y26, "06 Data Cleaning", "01 Input", "GAIN_2026_other_official_use_coding.csv")
use_code <- if (file.exists(use_code_f)) readr::read_csv(use_code_f, show_col_types = FALSE, col_types = readr::cols(.default = "c")) %>% mutate(index = as.numeric(index)) else NULL
if (!is.null(use_code)) {
  m <- use_code %>% filter(source == "new")
  grp$PRO14B_other_cat <- m$use_category[match(grp$index, m$index)]
  grp$PRO14B_other_en  <- coalesce(na_if(m$text_en_if_not_english_or_note[match(grp$index, m$index)], ""), grp$PRO14B_other)
}
# ---- request 30 Nov: financing and partner support (new 2026 questions), for the new financing and partnership tables
fin_opts <- c(A = "national government budget", B = "organization's own core budget", C = "international donor or organization",
              D = "private, ngo or foundation funding", E = "in-kind contributions", X = "other", Z = "don't know")
grp$PRO16A <- str_to_upper(str_squish(pick(G, "^what sources of financing were used for the x\\?$")))
for (k in names(fin_opts)) grp[[paste0("PRO16A.", k)]] <- dummy_best(G, "what sources of financing were used for the x\\?", fin_opts[[k]])
grp$PRO16A_other <- pick(G, "^please specify the other source of financing")
grp$PRO18B <- pick(G, "please name any donors or funding institutions that financed")
raw_names <- names(G)
sup_col <- function(k, what) { i <- which(str_detect(raw_names, paste0("_PRO18_p", k, "\\}(</span>)?/", what, "$"))); if (!length(i)) return(rep(NA_real_, nrow(G)))
  num(G[[i[which.max(sapply(i, function(j) sum(!is.na(G[[j]]))))]]]) }
split_partners <- function(x) lapply(str_split(coalesce(x, ""), "\\s*[,;\u060c\n]\\s*"), function(v) v[v != ""])   # Kobo asks to separate partners with commas
pl <- split_partners(grp$PRO18)
for (k in 1:8) {
  kp <- paste0("_PRO18_p", k)   # Kobo's own split of the partner list (comma-separated), as shown to the respondent
  grp[[paste0("PRO18_p", k)]]    <- if (kp %in% raw_names) na_if(str_squish(G[[kp]]), "") else vapply(pl, function(v) if (length(v) >= k) v[k] else NA_character_, "")
  grp[[paste0("PRO18_tech", k)]] <- sup_col(k, "Technical support")
  grp[[paste0("PRO18_fin", k)]]  <- sup_col(k, "Financial support")
}
grp$PRO18_n       <- ifelse(grp$PRO17 %in% 1, pmin(lengths(pl), 8), NA)
grp$PRO18_n_tech  <- rowSums(as.data.frame(grp[paste0("PRO18_tech", 1:8)]) == 1, na.rm = TRUE)
grp$PRO18_n_fin   <- rowSums(as.data.frame(grp[paste0("PRO18_fin", 1:8)]) == 1, na.rm = TRUE)
answered_sup      <- rowSums(!is.na(as.data.frame(grp[c(paste0("PRO18_tech", 1:8), paste0("PRO18_fin", 1:8))]))) > 0
grp$PRO18_any_tech <- ifelse(answered_sup, as.numeric(grp$PRO18_n_tech > 0), NA)
grp$PRO18_any_fin  <- ifelse(answered_sup, as.numeric(grp$PRO18_n_fin > 0), NA)
grp$PRO18_n_tech[!answered_sup] <- NA; grp$PRO18_n_fin[!answered_sup] <- NA
for (k in names(p20)) grp[[paste0("PRO20.", k)]] <- num(pick(G, paste0("challenges you have faced with the x\\?/", p20[[k]])))
p22 <- strip(names(G))[str_detect(strip(names(G)), "^what challenges did your organization face when implementing the recommendations in x\\?/")]
p22_letters <- c("A", "B", "C", "D", "E", "F")[seq_len(min(6, length(p22) - 1))]
for (i in seq_along(p22_letters)) grp[[paste0("PRO22", p22_letters[i])]] <- num(G[[which(strip(names(G)) == p22[i])]])
grp[["PRO22X"]] <- num(pick(G, "^what challenges did your organization face when implementing the recommendations in x\\?/oth"))
for (k in names(src_letter)) {
  add <- num(pick(G, paste0("^in addition to x, what other data sources or tools does x use\\?/", str_replace_all(src_letter[[k]], "/", "\\\\/"), "$")))
  grp[[paste0("PRO08B.", k)]] <- add
}

# partner type (2025 PRO18.A national, .B international, .C academia) is no longer asked: derive it from the partner names
IGO_RX  <- "united nations|\\bun[- ]?[a-z]{2,}\\b|unhcr|unicef|unfpa|undp|unops|unrwa|unesco|ocha|iom\\b|international organi[sz]ation for migration|world bank|\\bwb\\b|\\bilo\\b|\\bwho\\b|\\bwfp\\b|\\bfao\\b|european|\\beu\\b|eurostat|jips|idmc|impact initiatives|\\breach\\b|nrc|norwegian refugee|drc|danish refugee|irc\\b|international|giz|usaid|fcdo|sida|african union|statafric|igad|ecowas|comesa|sesric|escwa|eca\\b|eclac|escap|unece|jdc|joint data|oecd|gates"
ACAD_RX <- "universit|univ\\.|college|academ|school of|research institute|institute of development|isdc|ifpri"
split_partners <- function(x) str_split(str_to_lower(coalesce(x, "")), "\\s*(,|;|\\n|/|\\band\\b|&)\\s*")
ptype <- lapply(split_partners(grp$PRO18), function(v) { v <- v[nchar(v) > 2]
  c(A = any(!str_detect(v, IGO_RX) & !str_detect(v, ACAD_RX)), B = any(str_detect(v, IGO_RX)), C = any(str_detect(v, ACAD_RX))) })
grp$PRO18.A <- ifelse(sapply(ptype, `[[`, "A"), 1, NA); grp$PRO18.B <- ifelse(sapply(ptype, `[[`, "B"), 1, NA); grp$PRO18.C <- ifelse(sapply(ptype, `[[`, "C"), 1, NA)
grp$PRO18_type_derived <- 1

grp <- grp %>% mutate(
  year = survey_year, ryear = survey_year, pindex1 = parent_index, pindex2 = as.numeric(sprintf("%d%04d", survey_year, parent_index)),
  PRO03B = case_when(PRO03B_lab == "Global" ~ 1, PRO03B_lab == "Regional" ~ 2, PRO03B_lab == "Country" ~ 3, PRO03B_lab == "Don't know" ~ 8, TRUE ~ NA_real_),
  PRO03D = case_when(str_detect(PRO03D_lab, "^National") ~ 1, str_detect(PRO03D_lab, "^International") ~ 2, TRUE ~ NA_real_),
  PRO04_year = yr(PRO04), PRO05_year = yr(PRO05),
  PRO06 = case_when(phase_lab == "Design/planning" ~ 1, phase_lab == "Implementation" ~ 2, phase_lab == "Completed" ~ 3,
                    phase_lab == "Ongoing or recurring activity" ~ 4, phase_lab == "Other" ~ 6, phase_lab == "Don't know" ~ 8, TRUE ~ NA_real_),
  phase = str_to_upper(phase_lab),
  PRO08 = unname(src_code[PRO08_lab]), PRO08_label = PRO08,
  PRO08C = case_when(str_detect(PRO08C_lab, "^Only") ~ 1, str_detect(PRO08C_lab, "^The national") ~ 2, PRO08C_lab == "Don't know" ~ 8, TRUE ~ NA_real_),
  PRO14B = case_when(is.na(PRO14B_lab) ~ NA_real_, PRO14B_lab == "Don't know" ~ 8, str_detect(PRO14B_lab, "^No\\b|Not used") ~ 2, TRUE ~ 1),   # 1 yes, 2 no, 8 don't know (as 2021-2024)
  PRO07 = str_replace_all(str_to_upper(PRO07), "\\bSTATELESS\\b", "STATELESSNESS"),   # 2026 recode: 2024-2025 wrote STATELESSNESS
  PRO10 = rec26(PRO10), recommendations = rec26(recommendations)
) %>% mutate(
  # 2026 align: 2025 step 39 copies PRO02A to PRO03 for the survey year
  PRO03 = PRO02A,
  # 2026 align: 2025 step 51 UPD25 = coalesce(UPD02, PRO06); 2026 updates of earlier examples are in repeat_prev_projects, not on 2026 examples, so UPD25 = PRO06
  UPD25 = PRO06)
# all sources = main source + the additional ones (2025 PRO08B covered both)
for (k in names(src_letter)) {
  main_is <- !is.na(grp$PRO08_lab) & str_to_lower(grp$PRO08_lab) == src_letter[[k]]
  grp[[paste0("PRO08B.", k)]] <- ifelse(main_is | coalesce(grp[[paste0("PRO08B.", k)]], 0) == 1, 1, ifelse(is.na(grp$PRO08_lab), NA, 0))
}

# recommendations used (2025 step 45, same rule)
grp <- grp %>% mutate(g_recuse = case_when(
  PRO09 == 1 & PRO10.A == 1 & coalesce(PRO10.B, 0) != 1 & coalesce(PRO10.C, 0) != 1 ~ "IRRS",
  PRO09 == 1 & coalesce(PRO10.A, 0) != 1 & PRO10.B == 1 & coalesce(PRO10.C, 0) != 1 ~ "IRIS",
  PRO09 == 1 & coalesce(PRO10.A, 0) != 1 & coalesce(PRO10.B, 0) != 1 & PRO10.C == 1 ~ "IROSS",
  PRO09 == 1 & rowSums(cbind(PRO10.A, PRO10.B, PRO10.C), na.rm = TRUE) > 1 ~ "Mixed",
  TRUE ~ "Undetermined"))

# lead, organisation and country from the respondent (2025 steps 22, 33, 34)
grp <- grp %>% left_join(main %>% select(index, gLOC01 = LOC01, morganization, mcountry_main = mcountry), by = c("parent_index" = "index")) %>%
  mutate(g_conled = case_when(gLOC01 == 1 ~ 1, gLOC01 == 2 & PRO03D == 1 ~ 1, gLOC01 == 2 ~ 2, gLOC01 == 3 ~ 3, TRUE ~ NA_real_),
         mcountry = coalesce(na_if(PRO03C, "NA"), na_if(mcountry_main, "NA"))) %>% select(-mcountry_main)

# organisation crosswalk (2025 step 16b)
if ("inst_code_errata" %in% excel_sheets(clean_wb)) {
  cw <- read_excel(clean_wb, sheet = "inst_code_errata") %>% filter(!is.na(old_name), !is.na(canonical_name)) %>% distinct(old_name, .keep_all = TRUE)
  grp  <- grp  %>% left_join(cw %>% transmute(morganization = str_to_upper(old_name), canon = canonical_name), by = "morganization") %>% mutate(morganization = coalesce(canon, morganization)) %>% select(-canon)
  main <- main %>% left_join(cw %>% transmute(morganization = str_to_upper(old_name), canon = canonical_name), by = "morganization") %>% mutate(morganization = coalesce(canon, morganization)) %>% select(-canon)
}

# country names and regions (2025 steps 36-37)
rename_cty <- c("United Kingdom of Great Britain and Northern Ireland" = "United Kingdom", "Côte d’Ivoire" = "Côte d'Ivoire", "Palestinian Territories" = "State of Palestine",
                "Turkey" = "Turkiye", "Türkiye" = "Turkiye", "Rep. of Chad" = "Chad", "Moldova" = "Republic of Moldova", "Congo - Kinshasa" = "Democratic Republic of the Congo",
                "Congo - Brazzaville" = "Republic of the Congo", "Netherlands" = "Netherlands (Kingdom of the)", "Cape Verde" = "Cabo Verde",
                "Kosovo*" = "Kosovo")   # fix request 30 Nov: one spelling; the UN footnote for Kosovo belongs in table notes, not in the key
fix_cty <- function(x) ifelse(x %in% names(rename_cty), unname(rename_cty[x]), x)
grp$mcountry <- fix_cty(grp$mcountry); main$mcountry <- fix_cty(main$mcountry); grp$PRO03C <- fix_cty(grp$PRO03C)
regions <- read_excel(clean_wb, sheet = "country_name") %>% distinct(mcountry, .keep_all = TRUE)
# countries new in 2026 (not in the 2025 country_name sheet); add them to that sheet next year
regions <- bind_rows(regions, tibble(
  mcountry      = c("Solomon Islands", "Dominican Republic", "Cabo Verde", "United Republic of Tanzania", "Monaco", "Kosovo"),
  egriss_region = c("Oceania", "North America", "Africa", "Africa", "Europe", "Europe"),
  unhcr_region  = c("Asia and the Pacific", "Americas", "West and Central Africa", "Eastern and Southern Africa", "Europe", "Europe"))) %>%
  mutate(egriss_region = str_replace_all(egriss_region, "\u00a0", " ")) %>% distinct(mcountry, .keep_all = TRUE)
grp <- grp %>% left_join(regions %>% select(any_of(c("mcountry", "egriss_region", "unhcr_region"))), by = "mcountry") %>%
  mutate(egriss_region = ifelse(is.na(egriss_region), "Other", egriss_region))
unmapped <- grp %>% filter(!is.na(mcountry), egriss_region == "Other") %>% distinct(mcountry)
if (nrow(unmapped)) message("Countries without a region (add to country_name): ", paste(unmapped$mcountry, collapse = "; "))

# ---------- review decisions: duplicates, repeats, below GAIN threshold ----------
ex_dec <- dec %>% filter(!is.na(gindex), gindex != "", kind != "dup_submission") %>% mutate(gindex = as.numeric(gindex))
flag_of <- function(kinds) ex_dec %>% filter(kind %in% kinds, final == "exclude") %>% pull(gindex) %>% as.numeric()
grp <- grp %>% mutate(
  g_dup       = as.numeric(index %in% flag_of(c("dup_example", "dup_all"))),
  g_repeat    = as.numeric(index %in% flag_of("repeat")),
  g_threshold = as.numeric(index %in% flag_of("threshold")),
  g_threshold_reason = ex_dec$reason_label[match(paste("threshold", index), paste(ex_dec$kind, ex_dec$gindex))],
  g_check     = as.numeric(index %in% as.numeric(ex_dec$gindex[ex_dec$final == "keep" & ex_dec$claude_proposal == "Check"])))
# request 30 Nov: merge of duplicate forms (decision "merge" on the review board): fill the kept form's empty fields from the other form,
# move the other form's examples to the kept form, then drop the other form, so nothing is lost
fill_from <- function(keep_row, drop_row) { for (v in names(keep_row)) if (v %in% names(drop_row) && is.na(keep_row[[v]][1]) && !is.na(drop_row[[v]][1])) keep_row[[v]] <- drop_row[[v]]; keep_row }
# Filip, 30 Nov: duplicates are about EXAMPLES only. Respondent forms are never deduplicated or merged (that would change respondent-level
# results such as the visibility of EGRISS publications), so decisions on "dup_submission" cards are ignored here.
fm <- dec[0, ]
for (j in seq_len(nrow(fm))) {
  k <- as.numeric(fm$keep_index[j]); dr <- as.numeric(fm$drop_index[j]); ik <- which(main$index == k); id <- which(main$index == dr)
  if (!length(ik) || !length(id)) { message("Form merge skipped (not found): ", k, " <- ", dr); next }
  main[ik, ] <- fill_from(main[ik, ], main[id, ])
  moved <- grp$parent_index == dr; grp$parent_index[moved] <- k; grp$pindex1[moved] <- k; grp$pindex2[moved] <- as.numeric(sprintf("%d%04d", survey_year, k))
  main <- main[-id, ]; message("Form merge: kept form ", k, ", filled from form ", dr, "; ", sum(moved), " example(s) moved")
}
drop_forms <- numeric(0)   # no form is dropped as a duplicate (see above); examples are deduplicated through dup_example / dup_all / repeat
consent_no <- main$index[main$INT02 %in% "No"]
grp <- grp %>% mutate(g_dup = ifelse(parent_index %in% drop_forms, 1, g_dup),
                      g_exclude = as.numeric(g_dup == 1 | g_repeat == 1 | g_threshold == 1 | parent_index %in% consent_no))
write.xlsx(grp, file.path(out_dir, "audit_2026_examples.xlsx"), overwrite = TRUE)
message(sprintf("2026 examples: %d in export, %d excluded (dup %d, repeat %d, below threshold %d), %d kept; %d kept but flagged Check",
                nrow(grp), sum(grp$g_exclude), sum(grp$g_dup), sum(grp$g_repeat), sum(grp$g_threshold), sum(grp$g_exclude == 0), sum(grp$g_check)))
main_keep <- main %>% filter(!index %in% c(drop_forms, consent_no))
grp_keep  <- grp %>% filter(g_exclude == 0) %>% select(-ends_with("_lab"))

# ---------- append to the 2021-2025 history ----------
hist_g <- read.xlsx(file.path(hist_dir, "analysis_ready_group_roster.xlsx")) %>%
  select(-matches("^X1[0-9]{2}$"))   # 2026 align: drop 8 unnamed columns (blank headers in the 2025 file, stray numbers from an old merge)
hist_m <- read.xlsx(file.path(hist_dir, "analysis_ready_main_roster.xlsx"))
align <- function(new, old) {  # keep the history's columns in its order, add new ones at the end; types follow the history
  for (nm in intersect(names(new), names(old))) if (is.numeric(old[[nm]]) && !is.numeric(new[[nm]])) new[[nm]] <- num(new[[nm]]) else if (!is.numeric(old[[nm]])) new[[nm]] <- as.character(new[[nm]])
  bind_rows(old, new)[, union(names(old), names(new))]
}
for (v in c("g_exclude", "g_dup", "g_repeat", "g_threshold", "g_check")) if (!v %in% names(hist_g)) hist_g[[v]] <- 0
# duplicates inside 2021-2025 found by the all-years scan and excluded on the review board
hist_drop <- dec %>% filter(kind == "dup_all", final == "exclude", !is.na(hist_year), hist_year != "") %>% transmute(year = as.numeric(hist_year), index = as.numeric(hist_index))
if (nrow(hist_drop)) {
  n0 <- nrow(hist_g); hist_g <- hist_g %>% anti_join(hist_drop, by = c("year", "index"))
  message("Dropped ", n0 - nrow(hist_g), " duplicate example(s) from GAIN 2021-2025: ", paste(hist_drop$year, hist_drop$index, sep = "#", collapse = ", "))
}
group_all <- align(grp_keep, hist_g %>% filter(year != survey_year)) %>%
  mutate(across(any_of(c("egriss_region", "unhcr_region", "region")), ~ str_replace_all(.x, "\u00a0", " ")))   # history used non-breaking spaces ("North\u00a0America")
main_all  <- align(main_keep %>% select(-ends_with("_lab")), hist_m %>% filter(year != survey_year))
hist_fix <- function(d) { for (v in intersect(c("mcountry", "PRO03C", "LOC03"), names(d))) d[[v]] <- fix_cty(d[[v]]); if ("recommendations" %in% names(d)) d$recommendations[d$recommendations %in% "undefined"] <- NA; d }
# fix requests 30 Nov (Filip), applied to every year:
fix_text <- function(x) {   # repair encoding damage: "<U+00E9>" escapes and UTF-8 read as Latin-1 ("Ã©")
  x <- str_replace_all(x, "<U\\+([0-9A-Fa-f]{4})>", function(m) vapply(m, function(z) intToUtf8(strtoi(str_sub(z, 4, 7), 16L)), ""))
  cp1252 <- c("\u00e2\u20ac\u0153" = "\u201c", "\u00e2\u20ac\u009d" = "\u201d", "\u00e2\u20ac\u2122" = "\u2019", "\u00e2\u20ac\u02dc" = "\u2018",
              "\u00e2\u20ac\u201d" = "\u2014", "\u00e2\u20ac\u201c" = "\u2013", "\u00e2\u20ac\u00a2" = "\u2022", "\u00e2\u20ac\u2019" = "\u2012",
              "\u00e2\u20ac\u00a6" = "\u2026", "\u00e2\u20ac\u017d" = "", "\u00c2\u00a0" = " ", "\u00c2 " = " ")   # UTF-8 read as Windows-1252
  for (k in names(cp1252)) x <- str_replace_all(x, fixed(k), cp1252[[k]])
  bad <- !is.na(x) & str_detect(x, "\u00c3|\u00c2|\u00e2\u20ac")
  if (any(bad)) { y <- iconv(x[bad], "UTF-8", "latin1"); Encoding(y) <- "UTF-8"; ok <- !is.na(y) & validUTF8(y); x[bad][ok] <- y[ok] }
  x <- str_replace_all(x, "[\u2019\u2018]", "'")   # request 30 Nov: no curly apostrophes anywhere
  str_replace_all(x, "\u00a0", " ")
}
req_fix <- function(d) {
  # request 30 Nov (type check): Kobo date/time fields came through as Excel day numbers in 2026; earlier years store text, so write 2026 the same way
  for (v in intersect(c("start", "end", "_submission_time", "submission__submission_time", "_submission__submission_time", "today"), names(d))) {
    n <- suppressWarnings(as.numeric(as.character(d[[v]]))); isn <- !is.na(n) & n > 30000 & n < 80000
    if (any(isn)) { x <- as.character(d[[v]]); x[isn] <- format(as.POSIXct(round(n[isn] * 86400), origin = "1899-12-30", tz = "UTC"), if (v == "today") "%Y-%m-%d" else "%Y-%m-%d %H:%M:%S"); d[[v]] <- x }
  }
  for (v in names(d)) if (is.character(d[[v]])) d[[v]] <- fix_text(d[[v]])
  for (v in intersect(c("recommendations", "PRO10", "_recommendation", "ACT04", "ACT06"), names(d))) d[[v]] <- rec26(d[[v]])   # fix requests 30 Nov: one "don't know" whatever the language (ACT04/ACT06 added)   # "don't know" in one code, whatever the language
  if (all(c("PRO08_label", "PRO08") %in% names(d))) {   # main source label: the coded English source where the label was a translation (INVESTIGATION, Scanning, OTHERS)
    ok <- c("SURVEY", "ADMINISTRATIVE DATA", "CENSUS", "DATA INTEGRATION", "NON-TRADITIONAL", "STRATEGY", "GUIDANCE/TOOLKIT", "WORKSHOP/TRAINING", "OTHER")
    d$PRO08_label <- ifelse(!is.na(d$PRO08_label) & !d$PRO08_label %in% ok & d$PRO08 %in% ok, d$PRO08, d$PRO08_label)
    d$PRO08_label[d$PRO08_label %in% "OTHERS"] <- "OTHER"
  }
  # quality check 30 Nov: spellings that differ only because the 2021-2025 data had typos or underscores (2026 follows the form)
  for (v in intersect(c("PRO22"), names(d))) if (is.character(d[[v]])) d[[v]] <- str_replace_all(str_replace_all(d[[v]], "METHODOOLOGICAL", "METHODOLOGICAL"), "OPPORTUNITITES", "OPPORTUNITIES")
  if ("LOC02" %in% names(d)) d$LOC02 <- str_replace_all(d$LOC02, "_", " ")
  if ("PRO13" %in% names(d)) d$PRO13[str_to_upper(str_squish(d$PRO13)) %in% c("NA", "N/A", "NA.", "--", "-", "NO", "NONE", "N.A.")] <- NA   # placeholders are not descriptions
  for (v in intersect(c("PRO02A", "PRO03"), names(d))) { plus <- !is.na(d[[v]]) & str_detect(d[[v]], "\\+") & !str_detect(str_trim(d[[v]]), " "); d[[v]][plus] <- str_replace_all(d[[v]][plus], "\\+", " ") }   # titles that came through URL-encoded ("General+Population+...")
  if (all(c("project", "PRO03") %in% names(d))) d$project <- coalesce(d$project, d$PRO03)   # project = the example's title (as 2021-2023), filled the same way for later years
  d
}   # one spelling per country across 2021-2026
group_all <- req_fix(hist_fix(group_all)); main_all <- req_fix(hist_fix(main_all))
# request 30 Nov: merge of duplicate examples (same example twice, in 2026 or across 2021-2026): keep one, fill its empty fields from the other, drop the other
em <- if ("keep_index" %in% names(dec)) dec %>% filter(final == "merge", kind != "dup_submission", keep_index != "", drop_index != "") else dec[0, ]
for (j in seq_len(nrow(em))) {
  ik <- which(group_all$year == as.numeric(em$keep_year[j]) & group_all$index == as.numeric(em$keep_index[j]))
  id <- which(group_all$year == as.numeric(em$drop_year[j]) & group_all$index == as.numeric(em$drop_index[j]))
  if (!length(ik) || !length(id)) { message("Example merge skipped (not found): ", em$id[j]); next }
  group_all[ik[1], ] <- fill_from(group_all[ik[1], ], group_all[id[1], ])
  group_all <- group_all[-id[1], ]; message("Example merge: kept GAIN ", em$keep_year[j], " #", em$keep_index[j], ", filled from GAIN ", em$drop_year[j], " #", em$drop_index[j])
}
# 2026 descriptions in English and all five survey languages (translations prepared outside R; English is the default reading)
tr_f <- file.path(y26, "06 Data Cleaning", "01 Input", "GAIN_2026_PRO13_translations.csv")
if (file.exists(tr_f)) {
  tr <- readr::read_csv(tr_f, show_col_types = FALSE, col_types = readr::cols(.default = "c")) %>% mutate(pindex2 = as.numeric(pindex2), index = as.numeric(index))
  group_all <- group_all %>% left_join(tr %>% select(pindex2, index, any_of(c("PRO13_lang", "PRO13_en", "PRO13_fr", "PRO13_es", "PRO13_ru", "PRO13_ar"))), by = c("pindex2", "index"))
  message("PRO13 translations joined for ", sum(!is.na(group_all$PRO13_en)), " examples")
}
# Alignment review (2 Dec 2026, Filip: apply now): examples where the respondent agreed, after the Secretariat's proposal
# (emails "GAIN 2026: Proposed update to one of your answers"), that the Recommendations were used. The answer as given is kept
# in PRO09_reported, PRO10.A/B/C_reported and g_recuse_reported; PRO09, PRO10.* and g_recuse hold the use after review,
# which is what the tables read. Delete a row of the input file to undo it.
align_f <- file.path(y26, "06 Data Cleaning", "01 Input", "GAIN_2026_alignment_changes.csv")
group_all <- group_all %>% mutate(PRO09_reported = PRO09, PRO10.A_reported = PRO10.A, PRO10.B_reported = PRO10.B, PRO10.C_reported = PRO10.C,
                                  g_recuse_reported = g_recuse, review_reason = NA_character_, review_source = NA_character_)
if (file.exists(align_f)) {
  al <- readr::read_csv(align_f, show_col_types = FALSE, col_types = readr::cols(.default = "c")) %>% mutate(pindex2 = as.numeric(pindex2), index = as.numeric(index))
  for (k in seq_len(nrow(al))) {
    i <- which(group_all$ryear == survey_year & group_all$pindex2 == al$pindex2[k] & group_all$index == al$index[k])
    if (length(i) != 1) { message("Alignment change not applied (example not found): ", al$organisation[k], " / ", al$example[k]); next }
    group_all$PRO09[i] <- 1
    for (x in c("A", "B", "C")) group_all[[paste0("PRO10.", x)]][i] <- as.numeric(al[[paste0("PRO10.", x)]][k])
    if ("PRO10.Z" %in% names(group_all)) group_all$PRO10.Z[i] <- 0
    group_all$PRO10[i] <- paste(c("IRRS", "IRIS", "IROSS")[c(al$PRO10.A[k], al$PRO10.B[k], al$PRO10.C[k]) == "1"], collapse = " ")
    if ("recommendations" %in% names(group_all)) group_all$recommendations[i] <- group_all$PRO10[i]
    group_all$review_reason[i] <- al$review_reason[k]; group_all$review_source[i] <- al$review_source[k]
  }
  group_all <- group_all %>% mutate(g_recuse = ifelse(!is.na(review_source), case_when(
    PRO10.A == 1 & PRO10.B != 1 & PRO10.C != 1 ~ "IRRS", PRO10.A != 1 & PRO10.B == 1 & PRO10.C != 1 ~ "IRIS",
    PRO10.A != 1 & PRO10.B != 1 & PRO10.C == 1 ~ "IROSS", TRUE ~ "Mixed"), g_recuse))
  message("Alignment review: ", sum(!is.na(group_all$review_source)), " example(s) recorded as using the Recommendations after the respondent agreed")
}
write.xlsx(group_all, file.path(out_dir, "analysis_ready_group_roster.xlsx"), overwrite = TRUE)
write.xlsx(main_all,  file.path(out_dir, "analysis_ready_main_roster.xlsx"),  overwrite = TRUE)
readr::write_excel_csv(group_all, file.path(out_dir, "analysis_ready_group_roster.csv"), na = "")   # UTF-8 with BOM: accents, Arabic, Cyrillic open cleanly in Excel
readr::write_excel_csv(main_all,  file.path(out_dir, "analysis_ready_main_roster.csv"),  na = "")
message("Examples by year: ", paste(names(table(group_all$year)), table(group_all$year), sep = "=", collapse = ", "))

# ---------- future examples (group_roster2): 2026 answers about 2027, in the 2025 file's layout ----------
h2 <- read.xlsx(file.path(hist_dir, "analysis_ready_group_roster2.xlsx"), check.names = FALSE, sep.names = " ")   # keep the 2025 column names exactly
fpr_src <- c(Survey = 11, `Administrative data` = 12, Census = 13, `Data integration` = 14, `Non-traditional` = 15, Strategy = 16, `Guidance/toolkit` = 17, `Workshop/training` = 18, Other = 96)
g2 <- g2_raw
r2 <- tibble(`_FPR02` = g2[["_FPR02"]],
             FPR05 = unname(fpr_src[pick(g2, "through x\\? please select one\\.$")]),
             FPR06 = pick(g2, "^please provide a short description of the x"),
             FPR07_lab = pick(g2, "quarter of x will the x start"),
             `_index` = g2[["_index"]], `_parent_index` = g2[["_parent_index"]], `_submission__submission_time` = g2[["_submission__submission_time"]]) %>%
  mutate(pindex1 = num(`_parent_index`), year = survey_year, pindex2 = as.numeric(sprintf("%d%04d", survey_year, pindex1)),
         FPR07 = FPR07_lab, q_next = num(str_extract(FPR07_lab, "(?<=Q|Quarter )[1-4]|^[1-4]"))) %>%
  left_join(main %>% select(pindex1 = index, LOC01, morganization, mcountry), by = "pindex1") %>%
  left_join(regions %>% select(any_of(c("mcountry", "egriss_region", "unhcr_region"))), by = "mcountry") %>% mutate(egriss_region = ifelse(is.na(egriss_region), "Other", egriss_region))
pop_cols <- c(A = "refugees", B = "idps", C = "stateless", X = "other", H = "host communities")
for (k in names(pop_cols)) r2[[paste0("FPR04.", k)]] <- num(pick(g2, paste0("focus on in x\\?/", pop_cols[[k]], "$")))
for (k in names(src_letter)) r2[[paste0("FPR05.", k)]] <- num(pick(g2, paste0("please select all that apply\\./", str_replace_all(src_letter[[k]], "/", "\\\\/"), "$")))
r2 <- r2 %>% filter(!pindex1 %in% c(drop_forms, consent_no))   # after the option columns are filled, so lengths match
# 2026 align: write future examples in the 2025 file's layout (its 47 columns, same order: Kobo question texts, Kobo metadata, then pindex1..egriss_region),
# filled from the 2026 group_roster2 sheet and coded as 2025 wrote them; the 2026 working columns the tables use (FPR04.*, FPR05.*, FPR07, q_next) follow after.
n25 <- names(h2); l25 <- strip(n25); lab2 <- attr(g2, "lab")
is_opt  <- function(x) str_detect(x, "\\?/|apply\\./")   # an option column: "...?/refugees" or "...select all that apply./survey"
opt_key <- function(x) str_replace(str_to_lower(str_remove(x, "^.*(\\?|apply\\.)/")), "statelessness", "stateless")
kobo_dt <- function(x) { n <- suppressWarnings(as.numeric(x)); ifelse(!is.na(n), format(as.POSIXct(round(n * 86400), origin = "1899-12-30", tz = "UTC"), "%Y-%m-%d %H:%M:%S"), x) }
up_list <- function(x) str_replace_all(str_to_upper(str_squish(x)), "\\bSTATELESS\\b", "STATELESSNESS")
g2col <- function(pat) { i <- which(str_detect(lab2, pat) & !is_opt(lab2)); if (length(i)) g2[[i[1]]] else rep(NA_character_, nrow(g2)) }
g2opt <- function(stem, key) { i <- which(str_detect(lab2, stem) & is_opt(lab2) & opt_key(lab2) == key); if (length(i)) num(g2[[i[1]]]) else rep(NA_real_, nrow(g2)) }
out25 <- lapply(seq_along(n25), function(i) {
  n <- n25[i]; l <- l25[i]
  if (n %in% names(g2) && str_detect(n, "^_")) return(if (n == "_submission__submission_time") kobo_dt(g2[[n]]) else g2[[n]])   # _FPR02, _index, _parent_*, _submission__*
  if (str_detect(l, "^fpr04\\. which populations") && !is_opt(l)) return(up_list(g2col("which populations will the x focus on in x\\?$")))
  if (str_detect(l, "^fpr04\\. which populations")) return(g2opt("which populations will the x focus on in x\\?/", opt_key(l)))
  if (str_detect(l, "^fpr04a\\.")) return(g2col("^can you specify the other population types"))
  if (n == "FPR05") return(unname(fpr_src[g2col("main data source or tool used to improve future data collection")]))
  if (str_detect(l, "^fpr05a_other\\.")) return(g2col("^can you specify the other data sources or tools that you plan to use"))
  if (str_detect(l, "^fpr05a\\.")) return(str_to_upper(g2col("use any other data sources or tools to improve future data collection")))
  if (str_detect(l, "^fpr05b\\.") && !is_opt(l)) return(str_to_upper(str_squish(g2col("^what other data sources or tools will be used to improve future data collection"))))
  if (str_detect(l, "^fpr05b\\.")) return(g2opt("^what other data sources or tools will be used to improve future data collection", opt_key(l)))
  if (str_detect(l, "^fpr05b_other\\.")) return(g2col("^can you specify the other data sources or tools\\?$"))
  if (str_detect(l, "^fpr06\\.")) return(g2col("^please provide a short description of the x"))
  if (str_detect(l, "^fpr07\\.")) return(g2col("^can you identify what quarter of x will the x start"))
  rep(NA, nrow(g2))   # e.g. the 2025 display note column, _submission__notes/_tags (not in the 2026 export)
})
names(out25) <- n25
r2out <- as_tibble(out25, .name_repair = "minimal")
r2out[["_index"]] <- g2[["_index"]]
keep_rows <- !num(g2[["_parent_index"]]) %in% c(drop_forms, consent_no)
r2out <- r2out[keep_rows, ]
for (k in c("pindex1", "year", "pindex2", "LOC01", "morganization", "mcountry", "egriss_region")) if (k %in% n25) r2out[[k]] <- r2[[k]]
if ("region" %in% n25) r2out[["region"]] <- NA   # empty in the 2025 file as well
if ("unhcr_region" %in% n25) r2out[["unhcr_region"]] <- r2[["unhcr_region"]]
if ("bAll" %in% n25) r2out[["bAll"]] <- ifelse(is.na(r2[["mcountry"]]), NA, 1)   # 2025: 1 when the country matched
qn <- n25[str_detect(n25, "^q20[0-9]{2}$")]; if (length(qn)) r2out[[qn]] <- r2[["q_next"]]   # 2025 "q2025" = quarter number of the start
extra <- r2 %>% select(-any_of(c(n25, "_FPR02", "_index", "_parent_index", "_submission__submission_time")),
                      -any_of(c(paste0("FPR04.", c("A", "B", "C", "X")), paste0("FPR05.", c(LETTERS[1:8], "X")), "FPR07")))   # Table 6.2 builds these from the 2025-layout columns
r2out <- bind_cols(r2out, extra)
stopifnot(identical(names(r2out)[seq_along(n25)], n25))
write.xlsx(r2out, file.path(out_dir, "analysis_ready_group_roster2.xlsx"), overwrite = TRUE)
message("Future examples (planned for ", survey_year + 1, "): ", nrow(r2), " (2025 file had ", nrow(h2), " for ", survey_year, ")")

# ---------- request 30 Nov: updates on examples reported in earlier rounds (repeat_prev_projects), 2026 only ----------
U <- upd_raw
use_opts <- c(A = "national or sub-national strategy, plan or policy", B = "law or regulation", C = "decisions on budget or funding", D = "reporting to international bodies.*",
              E = "humanitarian or development response plan or programme", X = "other official purpose", Y = "not used for any official purpose.*", Z = "don't know")
upd <- tibble(`_index` = U[["_index"]], `_parent_index` = num(U[["_parent_index"]]), proj_code = U[["_proj_code"]], project = U[["_project"]], pull_phase = U[["pull_phase"]],
  UPD01A = yn(pick(U, "^has there been any progress on x when it was in x\\?$")),
  UPD02_lab = pick(U, "^what is the current status of the x\\?$"),
  UPD02A = pick(U, "^please elaborate on the other phase of implementation"),
  UPD03 = yn(pick(U, "^were there any changes in the year when x is intended to finish\\?$")),
  UPD03A = yr(pick(U, "^what is the new estimated year for finishing x\\?$")),
  UPD04 = str_to_upper(str_squish(pick(U, "been used, or are they planned to be used, for any of the following\\?$"))),
  UPD04_other = pick(U, "^please specify the other official purpose")) %>%
  mutate(UPD02 = case_when(UPD02_lab == "Design/planning" ~ 1, UPD02_lab == "Implementation" ~ 2, UPD02_lab == "Completed" ~ 3,
                           str_detect(UPD02_lab, "^Ongoing") ~ 4, UPD02_lab == "Other" ~ 6, UPD02_lab == "Don't know" ~ 8, TRUE ~ NA_real_),
         year = survey_year, ref_year = num(str_extract(proj_code, "20[0-9]{2}")))   # ref_year: round the example was first reported in (from its code)
for (k in names(use_opts)) upd[[paste0("UPD04.", k)]] <- dummy_best(U, "for any of the following\\?", use_opts[[k]])
if (!is.null(use_code)) { m <- use_code %>% filter(source == "update"); ui <- num(upd[["_index"]])
  upd$UPD04_other_cat <- m$use_category[match(ui, m$index)]
  upd$UPD04_other_en  <- coalesce(na_if(m$text_en_if_not_english_or_note[match(ui, m$index)], ""), upd$UPD04_other) }
upd <- upd %>% left_join(main %>% select(`_parent_index` = index, LOC01, morganization, mcountry), by = "_parent_index") %>%
  mutate(g_conled = case_when(LOC01 == 1 ~ 1, LOC01 == 2 ~ 2, LOC01 == 3 ~ 3, TRUE ~ NA_real_)) %>%   # no PRO03D for updates: lead follows the respondent
  left_join(regions %>% select(any_of(c("mcountry", "egriss_region"))), by = "mcountry") %>% mutate(egriss_region = ifelse(is.na(egriss_region), "Other", egriss_region)) %>%
  filter(!`_parent_index` %in% c(drop_forms, consent_no)) %>% select(-UPD02_lab)
write.xlsx(upd, file.path(out_dir, "analysis_ready_updates_2026.xlsx"), overwrite = TRUE)
message("Updates on earlier examples: ", nrow(upd))

# ---------- components used (repeat PRO11/PRO12), 2025 + 2026 ----------
hr <- read.xlsx(file.path(hist_dir, "analysis_ready_repeat_PRO11_PRO12.xlsx"), check.names = FALSE)
R <- rep_raw
p11 <- c(A = "in a population census", B = "running a stand-alone survey of refugees", C = "running a stand-alone survey of idps", D = "running a stand-alone survey of stateless",
         E = "using government administrative data", F = "sources of operational data", G = "non-traditional data sources", H = "national statistical systems", X = "other \\(specify\\)", Z = "don't know")
p12 <- c(A = "statistical framework", B = "recommendations on data sources", C = "coordination", D = "data sharing", E = "analysis", F = "indicator selection",
         G = "data integration", H = "dissemination", I = "institutional or sectoral strategy", X = "other \\(specify\\)", Z = "don't know")
rr <- tibble(`_recommendation` = rec26(R[["_recommendation"]]), `_index` = R[["_index"]], `_parent_index` = num(R[["_parent_index"]]), `_submission__submission_time` = R[["_submission__submission_time"]])
for (k in c("_submission__id", "_submission__uuid", "_submission__validation_status", "_submission__status", "_submission__submitted_by", "_submission___version__")) rr[[k]] <- R[[k]]   # 2026 align: Kobo metadata as in 2025
for (k in names(p11)) rr[[paste0("PRO11", k)]] <- num(pick(R, paste0("did you use the x recommendations\\?/.*", p11[[k]])))
for (k in names(p12)) rr[[paste0("PRO12", k)]] <- num(pick(R, paste0("design or implementation of x\\?/", p12[[k]])))
# 2026 align: list, other-text, relevance (A, B, C, AB, ... kept as Kobo writes them) and parent-table columns the 2025 file carries
rr <- bind_cols(rr, tibble(
  `_parent_table_name` = R[["_parent_table_name"]],
  !!!setNames(lapply(c("A", "B", "C", "AB", "AC", "ABC", "BC"), function(k) R[[k]]), c("A", "B", "C", "AB", "AC", "ABC", "BC")),
  PRO11   = lst(pick(R, "^for what purpose in x did you use the x recommendations\\?$")),
  PRO11_A = pick(R, "^for what other purpose in x did you use the x recommendations"),
  PRO12   = lst(pick(R, "^which elements of the x recommendations have been/are being used within the design or implementation of x\\?$")) %>%
              str_replace_all(fixed("STATISTICAL FRAMEWORK / POPULATION GROUP"), "STATISTICAL FRAMEWORK/ POPULATION GROUP") %>%
              str_replace_all(fixed("DISSEMINATION"), "DISSEMENATION"),   # 2025 option labels, spelling as written in 2025
  PRO12_A = pick(R, "^please describe how you applied the x recommendations in your")))
rr <- rr %>% mutate(year = survey_year) %>%
  left_join(grp %>% select(`_parent_index` = index, ex_parent = parent_index, g_conled, gLOC01, morganization, mcountry, egriss_region, g_exclude, recommendations,
                           gPRO04 = PRO04, gPRO05 = PRO05), by = "_parent_index") %>%   # 2026 align: parent example's start/end (2025 step 42)
  filter(coalesce(g_exclude, 0) == 0) %>% select(-g_exclude, -ex_parent) %>%
  mutate(region = egriss_region)   # 2026 align: 2025 region = parent example's egriss_region
rep_all <- req_fix(align(rr, hr %>% filter(year != survey_year))) %>%
  mutate(across(any_of(c("egriss_region", "region")), ~ str_replace_all(.x, "\u00a0", " ")))   # 2026 align: one spelling of regions, as in the group roster
write.xlsx(rep_all, file.path(out_dir, "analysis_ready_repeat_PRO11_PRO12.xlsx"), overwrite = TRUE)

# ---------- GRF pledges on statistical inclusion (tables 5.1 / 5.2) ----------
# DATA CLEANING ISSUE fixed 1 Dec 2026 (Filip): until today this step copied the 2025 files (Stat_Inclusion_Pledges_Upd.xlsx,
# GRF06_roster_clean.xlsx), so 5.1 showed 2025 figures as 2026 and the 2026 answers on pledge status (Kobo sheet
# repeat_pledges, GRF04) were never read. Now rebuilt as in 2025 step 52, with this round's answers:
#   - GRF database extract: the newest *PledgeData*.xlsx in 2026/10 Data/03 GRF Files External and Internal, else the 2025 one
#     (20260107_PledgeData.xlsx, follow-ups up to Dec 2025: ask for a fresh extract before the tables are final);
#   - per pledge, the newer information wins: the GAIN 2026 status answer (latest form) over a GRF follow-up submitted
#     earlier; "Don't know" in GAIN keeps the GRF stage. (2025 preferred GRF always; its extract was newer than the survey.)
#   - source_pledge: 1 GRF database, 2 GAIN survey data, NA none (as in 2025).
# GRF06_roster_clean.xlsx (links examples to pledges, table 5.2) is written by AR.5.2 from the latest Kobo export.
grf_dirs <- c(file.path(y26, "10 Data", "03 GRF Files External and Internal"), file.path(y25, "10 Data", "03 GRF Files External and Internal"))
grf_file <- unlist(lapply(grf_dirs, function(d) sort(list.files(d, pattern = "PledgeData.*\\.xlsx$", full.names = TRUE), decreasing = TRUE)))[1]
message("GRF pledge extract: ", grf_file)
grf_all <- read_excel(grf_file) %>% mutate(pledge_id = as.character(`Pledge ID`))
stat_pl <- grf_all %>% filter(grepl("Development – Inclusion of Forcibly Displaced", `Multistakeholder pledge`)) %>% distinct(pledge_id, .keep_all = TRUE)
grf_fu  <- grf_all %>% filter(!is.na(`Implementation Stage_FU`)) %>% mutate(fu_date = suppressWarnings(as.Date(substr(as.character(`Follow-up Submitted`), 1, 10), format = "%Y-%m-%d"))) %>%
  arrange(pledge_id, fu_date) %>% group_by(pledge_id) %>% slice_tail(n = 1) %>% ungroup() %>%
  select(pledge_id, stage_grf = `Implementation Stage_FU`, fu_date)
rp_raw <- read_sheet("repeat_pledges")
rp26 <- tibble(pledge_name = rp_raw[["pledge_name"]], `_parent_index` = num(rp_raw[["_parent_index"]]), `_index` = num(rp_raw[["_index"]]),
               `_submission__submission_time` = rp_raw[["_submission__submission_time"]],
               GRF04 = pick(rp_raw, "current status of the pledge implementation"),
               GRF04_other = pick(rp_raw, "elaborate on other phase of implementation"),
               GRF05 = pick(rp_raw, "comments or additional insights on the p")) %>%
  mutate(pledge_id = str_replace(pledge_name, "^GRF_", "GRF-"), year = survey_year,
         grf4_pledge = case_when(GRF04 == "Completed" ~ "Fulfilled", GRF04 == "Design/planning" ~ "Planning stage",
                                 GRF04 %in% c("Implementation", "Ongoing or recurring activity") ~ "In progress", TRUE ~ NA_character_)) %>%
  left_join(main %>% select(any_of(c("index", "mcountry", "morganization", "LOC01"))), by = c("_parent_index" = "index"))
write.xlsx(rp26, file.path(out_dir, "repeat_pledges_cleaned.xlsx"), overwrite = TRUE)
gain_pl <- rp26 %>% filter(!is.na(grf4_pledge)) %>% mutate(gain_date = { x <- `_submission__submission_time`; n <- suppressWarnings(as.numeric(x))   # read as text: Excel day numbers or "YYYY-MM-DD hh:mm:ss"
           as.Date(ifelse(!is.na(n), as.character(as.Date(n, origin = "1899-12-30")), substr(x, 1, 10))) }) %>%
  arrange(pledge_id, gain_date) %>% group_by(pledge_id) %>% slice_tail(n = 1) %>% ungroup() %>% select(pledge_id, grf4_pledge, gain_date)
stat_pl <- stat_pl %>% select(-any_of(c("stage_final", "source_pledge"))) %>%
  left_join(grf_fu, by = "pledge_id") %>% left_join(gain_pl, by = "pledge_id") %>%
  mutate(use_gain = !is.na(grf4_pledge) & (is.na(stage_grf) | is.na(fu_date) | gain_date >= fu_date),
         use_gain = coalesce(use_gain, !is.na(grf4_pledge) & is.na(stage_grf)),   # no usable date: keep GRF unless GAIN is the only source
         stage_final = if_else(use_gain, grf4_pledge, stage_grf),
         source_pledge = case_when(use_gain ~ 2L, !is.na(stage_grf) ~ 1L, TRUE ~ NA_integer_)) %>%
  select(-stage_grf, -fu_date, -grf4_pledge, -gain_date, -use_gain) %>%
  mutate(bAll = 1) %>% left_join(regions %>% select(mcountry, egriss_region), by = c("Country - Submitting Entity" = "mcountry"))
message("GRF pledges on statistical inclusion: ", nrow(stat_pl), "; stage from GRF ", sum(stat_pl$source_pledge == 1, na.rm = TRUE),
        ", from GAIN 2026 ", sum(stat_pl$source_pledge == 2, na.rm = TRUE), ", none ", sum(is.na(stat_pl$source_pledge)),
        "; GAIN 2026 pledge answers ", nrow(rp26), " (", sum(!rp26$pledge_id %in% stat_pl$pledge_id), " on pledges not in the statistical-inclusion list)")
write.xlsx(stat_pl, file.path(out_dir, "Stat_Inclusion_Pledges_Upd.xlsx"), overwrite = TRUE)
message("Done. Files in: ", out_dir)
