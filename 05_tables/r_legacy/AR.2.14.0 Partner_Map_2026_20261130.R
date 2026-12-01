# ============================================================================================================
# AR.2.14.0: Shared partner-name harmonisation for Tables 2.14.b (financial support) and 2.14.c (technical support)
# New in GAIN 2026 (30 Nov 2026). Not a table: sourced by AR.0.1 before AR.2.14.b and AR.2.14.c, so both tables
# count partners with the same mapping. Partner names (PRO18_p1..p8) are free text in several languages and are
# harmonised with the visible mapping below (case-insensitive regular expressions). A cell that names several
# known partners counts for each of them; a cell that matches none of them counts under "Other partners".
# ============================================================================================================

library(stringr)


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
    "\\bGIZ\\b",
  # Added 30 Nov 2026 for Table 2.14.c (technical support): frequent partners among the unmatched names.
  # WHO is matched only as an acronym in brackets or on its own, so the English word "who" is not counted.
  "Expert Group on Refugee, IDP and Statelessness Statistics (EGRISS)" =
    "egriss|expert group on refugee",
  "Joint IDP Profiling Service (JIPS)" =
    "\\bJIPS\\b|joint idp profiling",
  "World Health Organization (WHO)" =
    "world health organi[sz]ation|organizaci.n mundial de la salud|\\(WHO\\)|^\\s*WHO\\s*$",
  "African Union Commission (AUC)" =
    "african union|\\bAUC\\b|statafric",
  "Vital Strategies" =
    "vital strateg",
  "United Nations Country Team (UNCT)" =
    "\\bUNCT\\b|un country team|united nations country team",
  "Statistics Norway" =
    "statistics norway|\\bSSB\\b",
  "Office for the Coordination of Humanitarian Affairs (OCHA)" =
    "\\bOCHA\\b|coordination of humanitarian affairs",
  "Food and Agriculture Organization (FAO)" =
    "\\bFAO\\b|food and agriculture organi[sz]ation",
  "Economic and Social Commission for Western Asia (ESCWA)" =
    "\\bESCWA\\b|commission for western asia"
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

short14 <- function(x) ifelse(grepl("\\(([A-Z]+)\\)$", x), sub(".*\\(([A-Z]+)\\)$", "\\1", x), x)
num_words14 <- c("one", "two", "three", "four", "five", "six", "seven", "eight", "nine")
in_words14 <- function(n) ifelse(n >= 1 & n <= 9, num_words14[pmax(n, 1)], as.character(n))
and_list14 <- function(x) if (length(x) <= 1) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])
