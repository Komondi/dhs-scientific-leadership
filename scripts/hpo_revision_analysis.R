###############################################################################
# Health Policy Open revision (HPOPEN-D-26-00369)
# "Mapping inequality in scientific leadership: a temporal analysis of
#  Demographic and Health Survey-based research"
#
# Runs on the corrected corpus written by prisma_rebuild.R
# (DHS_Final_Data_rebuild.csv), the same corpus as the companion network paper,
# and produces every number, table and figure in the revised manuscript.
#
#   H1  Paper-level table: first-author, corresponding-author and all-author
#       countries; DHS data countries named in the title or abstract;
#       first-author institution
#   H2  Reference table of the DHS Program countries (survey years from the
#       DHS Program API), income group and academic language group
#   H3  Descriptives: data-country and first-author-country counts by period,
#       new entrants, first-author table by country and period, maps
#   H4  Data-country productivity panel and ZINB models (Tables 1 to 3)
#   H5  Leadership panel (single-country studies) and Bayesian hierarchical
#       logistic models (Tables 4 to 7), including country characteristics
#   H6  Distance to lead (linear mixed model) and spatial checks (appendix)
#   H7  Spatial autocorrelation (global Moran's I, local Moran hotspots)
#   H8  Concentration (Gini, Herfindahl, top-five share) by period
#   H9  Sensitivity analyses (corresponding author, all attributions,
#       fractional weights, English-language records only)
#   H10 Institutions of locally led papers in the hotspot countries
#   H11 Topics by author geography (reads topics.csv from hpo_topics.py)
#
# Run order (from the repository root): Rscript scripts/prisma_rebuild.R, then
#   python3 scripts/hpo_topics.py prisma_rebuild_outputs/DHS_Final_Data_rebuild.csv outputs
#   then Rscript scripts/hpo_revision_analysis.R
# Packages: dplyr tidyr stringr purrr readr ggplot2 scales readxl countrycode
#           glmmTMB lme4 rstanarm loo sf rnaturalearthdata spdep spatialreg
###############################################################################

suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(stringr); library(purrr)
  library(readr); library(ggplot2); library(scales); library(countrycode); library(sf)
})

# ---- PATHS (relative to the repository root; run the script from there) -----
corpus   <- file.path("prisma_rebuild_outputs", "DHS_Final_Data_rebuild.csv")  # from prisma_rebuild.R
# DHS survey list (DHS Program API, DHS + AIS + MIS) and topic assignments
survey_file <- file.path("data", "dhs_surveys.csv")
topic_file  <- file.path("outputs", "topics.csv")                              # from hpo_topics.py
# -----------------------------------------------------------------------------

CONFIG <- list(
  data_file      = corpus,
  income_file    = file.path("data", "Country_class.xlsx"),
  income_history = NULL,
  period_breaks  = c(1984, 1995, 2005, 2015, 2025),
  period_labels  = c("1984-1994", "1995-2004", "2005-2014", "2015-2024"),
  min_papers_map = 10,      # countries with fewer single-country papers are greyed on the LLS map
  stan_chains    = 4,
  stan_iter      = 2000,
  seed           = 2026,
  reuse_parsed   = FALSE,
  out_dir        = "outputs"
)

for (f in c(CONFIG$data_file, CONFIG$income_file, survey_file)) {
  if (!file.exists(f)) stop("Input file not found: ", f, "\nCheck the paths at the top of this script.")
}
for (pkg in c("dplyr", "tidyr", "stringr", "purrr", "readr", "ggplot2", "scales", "readxl",
              "countrycode", "glmmTMB", "lme4", "rstanarm", "loo", "sf", "rnaturalearthdata",
              "spdep", "spatialreg", "patchwork")) {
  if (!requireNamespace(pkg, quietly = TRUE))
    stop("Package '", pkg, "' is not installed. Run install.packages(\"", pkg, "\") first.")
}

dir.create(file.path(CONFIG$out_dir, "tables"),  showWarnings = FALSE, recursive = TRUE)
dir.create(file.path(CONFIG$out_dir, "figures"), showWarnings = FALSE, recursive = TRUE)
set.seed(CONFIG$seed)
tab_out <- function(x, name) write_csv(x, file.path(CONFIG$out_dir, "tables", paste0(name, ".csv")))
fig_out <- function(p, name, w = 180, h = 120) {
  for (ext in c("png", "pdf"))
    ggsave(file.path(CONFIG$out_dir, "figures", paste0(name, ".", ext)), p,
           width = w, height = h, units = "mm", dpi = 300, bg = "white")
}
NUM <- list()          # every number quoted in the manuscript is stored here
put <- function(key, value) NUM[[key]] <<- value

###############################################################################
# S1. Helpers
###############################################################################

# Small helpers that avoid inline if/else expressions (some R front ends
# report "unexpected 'else'" for them)
iif <- function(cond, yes, no) {
  if (isTRUE(as.logical(cond))) {
    return(yes)
  }
  no
}
first_seg_iso <- function(x) {
  if (length(x) == 0) {
    return(NA_character_)
  }
  aff_to_iso3(x[1])
}

# Spellings that countrycode does not resolve reliably (WoS and Scopus forms)
custom_iso <- c(
  "ENGLAND" = "GBR", "SCOTLAND" = "GBR", "WALES" = "GBR", "NORTH IRELAND" = "GBR",
  "NORTHERN IRELAND" = "GBR", "UK" = "GBR", "U K" = "GBR", "UNITED KINGDOM" = "GBR",
  "USA" = "USA", "U S A" = "USA", "UNITED STATES" = "USA", "PEOPLES R CHINA" = "CHN",
  "U ARAB EMIRATES" = "ARE", "BOSNIA & HERCEG" = "BIH", "TURKIYE" = "TUR",
  "COTE IVOIRE" = "CIV", "COTE D'IVOIRE" = "CIV", "IVORY COAST" = "CIV",
  "DEM REP CONGO" = "COD", "REP CONGO" = "COG", "PAPUA N GUINEA" = "PNG",
  "TRINID & TOBAGO" = "TTO", "ST KITTS & NEVI" = "KNA", "KOSOVO" = "XKX",
  "ESWATINI" = "SWZ", "SWAZILAND" = "SWZ", "GUINEA BISSAU" = "GNB",
  "CAPE VERDE" = "CPV", "CABO VERDE" = "CPV", "SOUTH KOREA" = "KOR"
)
us_states <- c(state.abb, "DC")

norm_token <- function(x) {
  x |> iconv(to = "ASCII//TRANSLIT", sub = "") |> str_to_upper() |>
    str_replace_all("[\\.]", "") |> str_squish()
}

# Memoised name -> ISO3 (countrycode is slow on long vectors)
.iso_cache <- new.env()
name_to_iso3 <- function(x) {
  x <- norm_token(x)
  u <- setdiff(unique(na.omit(x[x != ""])), ls(.iso_cache, all.names = TRUE))
  if (length(u)) {
    v <- suppressWarnings(countrycode(u, "country.name", "iso3c", custom_match = custom_iso))
    v[is.na(v) & u %in% us_states] <- "USA"
    for (i in seq_along(u)) assign(u[i], v[i], envir = .iso_cache)
  }
  vapply(x, function(k) iif(is.na(k) || k == "", NA_character_, get(k, envir = .iso_cache)),
         character(1), USE.NAMES = FALSE)
}

# Country of one affiliation string: the last comma token, with postcodes and
# a leading US state code removed. Falls back to scanning tokens from the right.
aff_to_iso3 <- function(aff) {
  aff  <- str_remove_all(aff, "\\[[^\\]]*\\]")
  last <- str_trim(str_extract(aff, "[^,]+$")) |>
    str_remove_all("\\b[0-9][0-9A-Z-]{2,}\\b") |>
    str_replace("^[A-Z]{2}\\s+(USA)$", "\\1") |> str_squish()
  iso <- name_to_iso3(last)
  for (i in which(is.na(iso) & !is.na(aff))) {
    for (t in rev(str_trim(str_split(aff[i], ",")[[1]]))[-1]) {
      t <- str_remove_all(t, "\\b[0-9][0-9A-Z-]{2,}\\b") |> str_squish()
      v <- name_to_iso3(t); if (!is.na(v)) { iso[i] <- v; break }
    }
  }
  iso
}

split_semis <- function(x) {
  if (is.na(x) || x == "") return(character(0))
  s <- str_trim(str_split(x, ";")[[1]]); s[s != ""]
}

# All affiliation segments of a paper (Scopus: "Author, affiliation, Country;")
aff_segments <- function(x) split_semis(str_remove_all(x, "\\[[^\\]]*\\]"))

# Corresponding address. Scopus: "Name; Address; email: x". WoS: "Name
# (corresponding author), Address." PubMed: "Name, Affiliation, Country".
# Segments without a comma are names and are skipped so that surnames such
# as Jordan or Chad are never read as countries.
corr_country <- function(x) {
  if (is.na(x) || x == "") return(NA_character_)
  x <- str_remove(x, regex("e-?mail\\s*:.*$", ignore_case = TRUE))
  seg <- split_semis(x)
  if (length(seg) > 1) seg <- seg[str_detect(seg, ",")]
  for (s in seg) { v <- aff_to_iso3(str_remove(s, "\\.\\s*$")); if (!is.na(v)) return(v) }
  NA_character_
}

# Countries whose DHS data a paper analysed, read from title + abstract.
# Word boundaries, more specific names first, and matched text is removed
# before shorter names are tried (so Niger is not found inside Nigeria, and
# Guinea not inside Papua New Guinea). Common demonyms are included.
dhs_dict <- tribble(
  ~iso, ~pattern,
  "AFG","afghanistan|afghan", "ALB","albania|albanian", "AGO","angola|angolan",
  "ARM","armenia|armenian", "AZE","azerbaijan", "BGD","bangladesh|bangladeshi",
  "BEN","benin|beninese", "BOL","bolivia|bolivian", "BWA","botswana",
  "BRA","brazil|brazilian", "BFA","burkina faso|burkinabe", "BDI","burundi|burundian",
  "KHM","cambodia|cambodian", "CMR","cameroon|cameroonian",
  "CAF","central african republic", "TCD","chad|chadian", "COL","colombia|colombian",
  "COM","comoros", "COD","democratic republic of (the )?congo|dr congo|drc|congo[- ]kinshasa",
  "COG","republic of (the )?congo|congo[- ]brazzaville|congo",
  "CIV","cote d.?ivoire|ivory coast|ivorian", "DOM","dominican republic",
  "ECU","ecuador", "EGY","egypt|egyptian", "SLV","el salvador",
  "GNQ","equatorial guinea", "ERI","eritrea|eritrean", "SWZ","eswatini|swaziland",
  "ETH","ethiopia|ethiopian", "GAB","gabon|gabonese", "GMB","gambia|gambian",
  "GHA","ghana|ghanaian", "GTM","guatemala|guatemalan", "GNB","guinea[- ]bissau",
  "PNG","papua new guinea", "GIN","guinea", "GUY","guyana", "HTI","haiti|haitian",
  "HND","honduras", "IND","india", "IDN","indonesia|indonesian", "JOR","jordan|jordanian",
  "KAZ","kazakhstan", "KEN","kenya|kenyan", "KGZ","kyrgyz republic|kyrgyzstan",
  "LSO","lesotho", "LBR","liberia|liberian", "MDG","madagascar|malagasy",
  "MWI","malawi|malawian", "MDV","maldives", "MLI","mali|malian",
  "MRT","mauritania|mauritanian", "MEX","mexico|mexican", "MDA","moldova",
  "MAR","morocco|moroccan", "MOZ","mozambique|mozambican", "MMR","myanmar|burma",
  "NAM","namibia|namibian", "NPL","nepal|nepali|nepalese", "NIC","nicaragua",
  "NGA","nigeria|nigerian", "NER","niger|nigerien", "PAK","pakistan|pakistani",
  "PRY","paraguay", "PER","peru|peruvian", "PHL","philippines|filipino",
  "RWA","rwanda|rwandan", "STP","sao tome", "SEN","senegal|senegalese",
  "SLE","sierra leone|sierra leonean", "ZAF","south africa|south african",
  "SSD","south sudan", "SDN","sudan|sudanese", "LKA","sri lanka", "TJK","tajikistan",
  "TZA","tanzania|tanzanian", "THA","thailand", "TLS","timor-leste|east timor",
  "TGO","togo|togolese", "TTO","trinidad", "TUN","tunisia", "TUR","turkey|turkiye",
  "TKM","turkmenistan", "UGA","uganda|ugandan", "UKR","ukraine", "UZB","uzbekistan",
  "VNM","vietnam|viet nam|vietnamese", "YEM","yemen|yemeni",
  "ZMB","zambia|zambian", "ZWE","zimbabwe|zimbabwean"
) |>
  mutate(rx = paste0("\\b(", pattern, ")\\b"), len = nchar(pattern)) |>
  arrange(desc(iso %in% c("PNG", "GNQ", "GNB", "SSD", "COD", "CAF", "ZAF", "NGA")), desc(len))

dhs_countries_in <- function(text) {
  if (is.na(text) || text == "") return(character(0))
  t <- str_to_lower(iconv(text, to = "ASCII//TRANSLIT", sub = ""))
  hits <- character(0)
  for (i in seq_len(nrow(dhs_dict))) {
    if (str_detect(t, dhs_dict$rx[i])) {
      hits <- c(hits, dhs_dict$iso[i]); t <- str_replace_all(t, dhs_dict$rx[i], " ")
    }
  }
  unique(hits)
}

# Income classification
inc_raw <- readxl::read_excel(CONFIG$income_file)
income_tbl <- if (!is.null(CONFIG$income_history)) {
  read_csv(CONFIG$income_history, show_col_types = FALSE)
} else {
  tibble(iso3 = inc_raw$iso3c, year = 2024L, income = inc_raw$Classification)
}
income_tbl <- income_tbl |> mutate(iso3 = str_to_upper(iso3), income = str_to_upper(income)) |>
  filter(!is.na(income))
if (!"TWN" %in% income_tbl$iso3)   # Taiwan is not in the World Bank list
  income_tbl <- bind_rows(income_tbl, tibble(iso3 = "TWN", year = 2024L, income = "H"))

income_at <- function(iso, year) {
  key <- tibble(iso3 = iso, year = as.integer(year))
  u <- distinct(filter(key, !is.na(iso3)))
  if (nrow(u) == 0) return(rep(NA_character_, length(iso)))
  u$income <- map2_chr(u$iso3, u$year, function(i, y) {
    s <- income_tbl[income_tbl$iso3 == i, ]
    iif(nrow(s) == 0, NA_character_, s$income[which.min(abs(s$year - y))])
  })
  left_join(key, u, by = c("iso3", "year"))$income
}

continent_of <- function(iso) suppressWarnings(
  countrycode(iso, "iso3c", "continent", custom_match = c(XKX = "Europe", TWN = "Asia")))
iso_name <- function(iso) suppressWarnings(
  countrycode(iso, "iso3c", "country.name",
              custom_match = c(XKX = "Kosovo", TUR = "T\u00fcrkiye", CIV = "C\u00f4te d'Ivoire")))

assign_period <- function(py, include_2025 = FALSE) {
  brks <- CONFIG$period_breaks; lab <- CONFIG$period_labels
  if (include_2025) { brks[length(brks)] <- 2026; lab[length(lab)] <- "2015-2025" }
  cut(py, breaks = brks, labels = lab, right = FALSE)
}

wilson <- function(x, n, conf = 0.95) {
  z <- qnorm(1 - (1 - conf) / 2); p <- x / n; den <- 1 + z^2 / n
  ctr <- (p + z^2 / (2 * n)) / den
  hw  <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
  tibble(prop = p, lo = ctr - hw, hi = ctr + hw)
}
# Two DHS countries are missing from Country_class.xlsx; World Bank FY2025
# groups are added here (Afghanistan low income, Albania upper-middle income).
income_tbl <- bind_rows(income_tbl, tibble(iso3 = c("AFG", "ALB"), year = 2024L, income = c("L", "UM")) |>
                          filter(!iso3 %in% income_tbl$iso3))


###############################################################################
# H1. Paper-level table
###############################################################################

# Read every column as text. Some raw exports are Windows-1252 rather than
# UTF-8; lines that are not valid UTF-8 are converted before parsing so that
# readr never has to re-encode the file (which can crash R).
read_csv_utf8 <- function(path) {
  lines <- readLines(path, warn = FALSE, encoding = "UTF-8")
  bad <- !validUTF8(lines)
  if (any(bad)) {
    message(sum(bad), " lines in ", basename(path), " were not valid UTF-8; converted from Windows-1252")
    lines[bad] <- iconv(lines[bad], from = "windows-1252", to = "UTF-8", sub = " ")
    lines[is.na(lines)] <- ""
  }
  lines <- sub("^﻿", "", lines)
  readr::read_csv(I(paste(lines, collapse = "\n")),
                  col_types = readr::cols(.default = readr::col_character()),
                  locale = readr::locale(encoding = "UTF-8"),
                  show_col_types = FALSE, progress = FALSE) |> as.data.frame()
}
raw <- read_csv_utf8(CONFIG$data_file)
raw$row_id <- seq_len(nrow(raw)) - 1L          # 0-based row number, the key used by hpo_topics.py
raw <- raw |> mutate(PubYear = suppressWarnings(as.integer(PubYear))) |>
  filter(!is.na(PubYear), PubYear >= 1984, PubYear <= 2025)

# Institution of an affiliation string: the comma segment that names the
# organisation, preferring a university, then other named institutions
# (institute, college, ministry, council, ...), then research centres.
inst_tiers <- list(
  regex("univ|universit", ignore_case = TRUE),
  regex("institut|college|school of|ministry|minist|council|agency|foundation|organi[sz]ation|academy|bureau|hospital|icf|unicef|world bank", ignore_case = TRUE),
  regex("centre|center|research|office", ignore_case = TRUE))
institution_of <- function(aff) {
  if (is.na(aff) || aff == "") return(NA_character_)
  seg <- str_trim(str_split(aff, ",")[[1]])
  seg <- seg[!str_detect(seg, regex("^(department|dept|division|faculty|unit|section|program|programme|laboratory|lab)\\b", ignore_case = TRUE))]
  for (rx in inst_tiers) {
    hit <- seg[str_detect(seg, rx)]
    if (length(hit) > 0) return(str_squish(hit[1]))
  }
  iif(length(seg) > 0, str_squish(seg[1]), NA_character_)
}
# Scopus-style "Author, affiliation" segments start with the author name;
# drop a leading "Surname I." token before reading the institution.
strip_author <- function(seg) str_remove(seg, "^[^,]+?\\s[A-Z]\\.(\\s?[A-Z]\\.)*,\\s*")

parsed_file <- file.path(CONFIG$out_dir, "papers_parsed.rds")
if (isTRUE(CONFIG$reuse_parsed) && file.exists(parsed_file)) {
  papers <- readRDS(parsed_file)
} else {
  segs <- map(raw$AuthorsAffiliations, aff_segments)
  seg_iso <- aff_to_iso3(unlist(segs))
  au_iso <- split(seg_iso, factor(rep(seq_along(segs), lengths(segs)), levels = seq_along(segs)))
  au_iso <- map(unname(au_iso), ~ unique(na.omit(.x)))
  papers <- tibble(
    row_id   = raw$row_id,
    id       = ifelse(is.na(raw$DOI) | raw$DOI == "", paste0("row", raw$row_id), raw$DOI),
    PY       = raw$PubYear,
    source   = raw$Source,
    language = coalesce(raw$Language, "Not recorded"),
    au_iso   = au_iso,
    fa_iso   = map_chr(segs, first_seg_iso),
    fa_inst  = map_chr(segs, ~ iif(length(.x) > 0, institution_of(strip_author(.x[1])), NA_character_)),
    ca_iso   = map_chr(raw$CorrespondenceAddress, corr_country),
    dhs_iso  = map2(raw$ArticleTitle, raw$Abstract, ~ dhs_countries_in(paste(.x, .y)))
  ) |>
    mutate(au_iso = pmap(list(au_iso, fa_iso, ca_iso), \(a, f, cc) unique(na.omit(c(a, f, cc)))),
           n_ctry = lengths(au_iso),
           period = assign_period(PY),
           fa_inc = income_at(fa_iso, PY),
           idx    = row_number())
  saveRDS(papers, parsed_file)
}
main <- filter(papers, !is.na(period))                   # 1984 to 2024
put("n_all", nrow(papers)); put("n_main", nrow(main)); put("n_2025", sum(papers$PY == 2025))
put("pct_english", mean(str_detect(main$language, "English")) * 100)
put("n_non_english", sum(!str_detect(main$language, "English") & main$language != "Not recorded"))
put("n_lang_missing", sum(main$language == "Not recorded"))

###############################################################################
# H2. DHS Program countries
###############################################################################

surveys <- read_csv(survey_file, show_col_types = FALSE) |>
  mutate(iso = countrycode(CountryName, "country.name", "iso3c"))
if (any(is.na(surveys$iso))) stop("Unmatched DHS country names: ", paste(unique(surveys$CountryName[is.na(surveys$iso)]), collapse = ", "))
dhs_ctry <- surveys |> group_by(iso) |>
  summarise(first_survey = min(SurveyYear), n_surveys = n(), .groups = "drop")

# Academic language group: former colonial language or main language of higher
# education and scientific publishing (see Supplementary Table S1).
lang_group <- c(
  BWA="English", SWZ="English", GMB="English", GHA="English", GUY="English", IND="English",
  KEN="English", LSO="English", LBR="English", MWI="English", NAM="English", NGA="English",
  PAK="English", PNG="English", SLE="English", ZAF="English", TZA="English", TTO="English",
  UGA="English", ZMB="English", ZWE="English", BGD="English", LKA="English", NPL="English",
  MDV="English", PHL="English", ETH="English", ERI="English", RWA="English",
  BEN="French", BFA="French", BDI="French", CMR="French", CAF="French", TCD="French",
  COM="French", COG="French", COD="French", CIV="French", GAB="French", GIN="French",
  HTI="French", MDG="French", MLI="French", MRT="French", MAR="French", NER="French",
  SEN="French", TGO="French", TUN="French",
  AGO="Portuguese", MOZ="Portuguese", STP="Portuguese", BRA="Portuguese", TLS="Portuguese",
  BOL="Spanish", COL="Spanish", DOM="Spanish", ECU="Spanish", SLV="Spanish", GTM="Spanish",
  HND="Spanish", MEX="Spanish", NIC="Spanish", PRY="Spanish", PER="Spanish")
dhs_ctry <- dhs_ctry |>
  mutate(name      = iso_name(iso),
         continent = continent_of(iso),
         subregion = countrycode(iso, "iso3c", "un.regionsub.name"),
         region6   = case_when(continent != "Africa" ~ "Outside Africa",
                               subregion %in% c("Eastern Africa", "Middle Africa", "Northern Africa",
                                                "Southern Africa", "Western Africa") ~ subregion),
         income    = income_at(iso, 2024),
         language  = coalesce(lang_group[iso], "Other"))
tab_out(dhs_ctry, "S1_dhs_countries")
put("n_dhs_countries", nrow(dhs_ctry)); put("n_dhs_surveys", nrow(surveys))
put("n_dhs_africa", sum(dhs_ctry$continent == "Africa"))

###############################################################################
# H3. Descriptives
###############################################################################

# Paper x data-country attributions, restricted to DHS Program countries
attr_all <- main |> select(idx, id, PY, period, fa_iso, ca_iso, au_iso, fa_inc, fa_inst, language, dhs_iso) |>
  mutate(n_data = map_int(dhs_iso, ~ sum(.x %in% dhs_ctry$iso))) |>
  unnest_longer(dhs_iso, values_to = "data_iso") |>
  filter(data_iso %in% dhs_ctry$iso) |>
  mutate(local_fa  = !is.na(fa_iso) & fa_iso == data_iso,
         local_ca  = !is.na(ca_iso) & ca_iso == data_iso,
         local_any = map2_lgl(au_iso, data_iso, ~ .y %in% .x),
         single    = n_data == 1)
n_data_paper <- main |> transmute(idx, n_data = map_int(dhs_iso, ~ sum(.x %in% dhs_ctry$iso)))
put("n_with_data_country", sum(n_data_paper$n_data > 0))
put("pct_with_data_country", mean(n_data_paper$n_data > 0) * 100)
put("n_single", sum(n_data_paper$n_data == 1)); put("n_multi", sum(n_data_paper$n_data > 1))
put("pct_multi", mean(n_data_paper$n_data[n_data_paper$n_data > 0] > 1) * 100)
put("n_attr", nrow(attr_all))
put("n_dhs_used", n_distinct(attr_all$data_iso))
put("dhs_unused", paste(sort(iso_name(setdiff(dhs_ctry$iso, attr_all$data_iso))), collapse = ", "))

# Data countries and first-author countries used per period, new entrants
per_ctry <- bind_rows(
  attr_all |> distinct(period, iso = data_iso) |> mutate(role = "data"),
  main |> filter(!is.na(fa_iso)) |> distinct(period, iso = fa_iso) |> mutate(role = "first_author"))
first_seen <- per_ctry |> group_by(role, iso) |> summarise(first = min(as.integer(period)), .groups = "drop")
tab_out(per_ctry |> count(role, period, name = "n_countries") |>
          left_join(first_seen |> count(role, first, name = "n_new") |>
                      mutate(period = factor(CONFIG$period_labels[first], levels = CONFIG$period_labels)) |>
                      select(-first), by = c("role", "period")),
        "S2_countries_per_period")

fa_tab <- main |> filter(!is.na(fa_iso)) |> count(fa_iso, period) |>
  pivot_wider(names_from = period, values_from = n, values_fill = 0) |>
  mutate(total = rowSums(across(any_of(CONFIG$period_labels))), name = iso_name(fa_iso),
         income = income_at(fa_iso, 2024), continent = continent_of(fa_iso)) |>
  arrange(desc(total))
tab_out(fa_tab, "S3_first_author_papers_by_country_period")
fa_rank <- main |> filter(!is.na(fa_iso)) |> count(period, fa_iso) |>
  group_by(period) |> arrange(desc(n), .by_group = TRUE) |> mutate(rank = row_number(), share = n / sum(n)) |> ungroup()
tab_out(fa_rank |> filter(rank <= 10) |> mutate(name = iso_name(fa_iso)), "S3b_first_author_top10_by_period")
for (p in CONFIG$period_labels) put(paste0("fa_top5_", p), paste(iso_name(filter(fa_rank, period == p, rank <= 5)$fa_iso), collapse = ", "))

# First-author papers by income group and continent of the first author
fa_year <- main |> filter(!is.na(fa_iso)) |>
  mutate(group = if_else(fa_inc == "H", "High-income countries", "Low- and middle-income countries"),
         continent = continent_of(fa_iso)) |>
  filter(!is.na(group))
tab_out(fa_year |> count(PY, group), "S4_first_author_by_income_year")
tab_out(fa_year |> count(PY, continent), "S4_first_author_by_continent_year")
lmic_share <- fa_year |> count(period, group) |> group_by(period) |> mutate(share = n / sum(n)) |> ungroup()
tab_out(lmic_share, "S4_first_author_income_share_by_period")
for (p in CONFIG$period_labels) put(paste0("fa_lmic_", p),
  100 * filter(lmic_share, period == p, group == "Low- and middle-income countries")$share)
put("fa_lmic_all", 100 * mean(fa_year$group == "Low- and middle-income countries"))
put("n_fa_known", nrow(fa_year))
put("pct_fa_known", 100 * mean(!is.na(main$fa_iso)))
yr_cross <- fa_year |> count(PY, group) |> pivot_wider(names_from = group, values_from = n, values_fill = 0) |>
  filter(`Low- and middle-income countries` > `High-income countries`) |> pull(PY)
put("lmic_overtake_year", min(yr_cross[yr_cross >= 2000]))

g_inc <- ggplot(fa_year |> count(PY, group), aes(PY, n, colour = group)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.2) +
  scale_colour_manual(values = c("#B2182B", "#2166AC"), name = NULL) +
  labs(x = "Publication year", y = "Papers (first author's country)", title = "a. Income group") +
  guides(colour = guide_legend(nrow = 2)) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
g_cont <- ggplot(fa_year |> count(PY, continent), aes(PY, n, colour = continent)) +
  geom_line(linewidth = 0.9) + geom_point(size = 1.2) +
  scale_colour_manual(values = c(Africa = "#E69F00", Americas = "#009E73", Asia = "#0072B2",
                                 Europe = "#CC79A7", Oceania = "#56B4E9"), name = NULL) +
  labs(x = "Publication year", y = "Papers (first author's country)", title = "b. Continent") +
  guides(colour = guide_legend(nrow = 2)) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
fig_out(patchwork::wrap_plots(g_inc, g_cont, ncol = 2), "Fig_first_author_trends", w = 190, h = 95)

# Maps ------------------------------------------------------------------------
world <- rnaturalearthdata::countries50 |> sf::st_as_sf() |>
  mutate(iso = ifelse(iso_a3_eh == "-99", adm0_a3, iso_a3_eh)) |>
  filter(continent != "Antarctica")
cent <- suppressWarnings(sf::st_centroid(sf::st_make_valid(world), of_largest_polygon = TRUE))
centroids <- tibble(iso = world$iso, lon = sf::st_coordinates(cent)[, 1], lat = sf::st_coordinates(cent)[, 2]) |>
  distinct(iso, .keep_all = TRUE)

# All maps show the whole world (Antarctica removed) in the Robinson projection,
# so that no country is cut off at the frame.
map_coord <- coord_sf(crs = "+proj=robin", expand = FALSE, clip = "off")
data_counts <- attr_all |> count(data_iso, name = "papers")
map_data <- world |> left_join(data_counts, by = c("iso" = "data_iso")) |>
  mutate(status = case_when(!is.na(papers) ~ "used",
                            iso %in% dhs_ctry$iso ~ "DHS country, no paper",
                            TRUE ~ "No DHS survey"))
m1 <- ggplot(map_data) +
  geom_sf(aes(fill = ifelse(status == "used", papers, NA)), colour = "white", linewidth = 0.1) +
  geom_sf(data = filter(map_data, status == "DHS country, no paper"), fill = "#FDB863", colour = "white", linewidth = 0.1) +
  scale_fill_viridis_c(trans = "log10", na.value = "grey85", option = "mako", direction = -1,
                       name = "Papers using\nthe country's\nDHS data") +
  map_coord +
  theme_void(base_size = 9) + theme(legend.position = "right", plot.margin = margin(3, 3, 3, 3, "mm"))
fig_out(m1, "Fig_map_data_countries", w = 190, h = 88)
put("n_dhs_no_paper", sum(map_data$status == "DHS country, no paper"))

fa_counts <- main |> filter(!is.na(fa_iso)) |> count(fa_iso, name = "papers")
m2 <- ggplot(world |> left_join(fa_counts, by = c("iso" = "fa_iso"))) +
  geom_sf(aes(fill = papers), colour = "white", linewidth = 0.1) +
  scale_fill_viridis_c(trans = "log10", na.value = "grey85", option = "rocket", direction = -1,
                       name = "Papers with\na first author\nin the country") +
  map_coord + theme_void(base_size = 9) + theme(plot.margin = margin(3, 3, 3, 3, "mm"))
fig_out(m2, "Fig_map_first_authors", w = 190, h = 88)
au_counts <- main |> select(au_iso) |> unnest_longer(au_iso) |> count(au_iso, name = "papers")
m3 <- ggplot(world |> left_join(au_counts, by = c("iso" = "au_iso"))) +
  geom_sf(aes(fill = papers), colour = "white", linewidth = 0.1) +
  scale_fill_viridis_c(trans = "log10", na.value = "grey85", option = "rocket", direction = -1,
                       name = "Papers with at\nleast one author\nin the country") +
  map_coord + theme_void(base_size = 9) + theme(plot.margin = margin(3, 3, 3, 3, "mm"))
fig_out(m3, "Fig_map_all_authors", w = 190, h = 88)

###############################################################################
# H4. Data-country productivity panel and ZINB models
###############################################################################
# Unit: DHS Program country i in year t, from the year of its first DHS, AIS or
# MIS survey (or 1984 if later) to 2024. Country-years before the first survey
# are not in the panel: no paper can analyse data that do not yet exist.
# Outcome: number of papers published in year t that analyse DHS data from
# country i (a study using data from k countries counts once for each).

prod_panel <- dhs_ctry |>
  mutate(start = pmax(1984L, as.integer(first_survey))) |>
  rowwise() |> mutate(PY = list(seq(start, 2024L))) |> ungroup() |>
  unnest(PY) |>
  left_join(attr_all |> count(data_iso, PY, name = "papers"), by = c("iso" = "data_iso", "PY")) |>
  mutate(papers = coalesce(papers, 0L), year_idx = PY - 1984L,
         continent = factor(continent, levels = c("Africa", "Americas", "Asia", "Europe", "Oceania")),
         region6 = factor(region6, levels = c("Eastern Africa", "Middle Africa", "Northern Africa",
                                              "Southern Africa", "Western Africa", "Outside Africa")))
n_before <- attr_all |> left_join(dhs_ctry |> select(iso, first_survey), by = c("data_iso" = "iso")) |>
  filter(PY < first_survey) |> nrow()
put("n_attr_before_survey", n_before)
put("prod_n_cy", nrow(prod_panel)); put("prod_n_ctry", n_distinct(prod_panel$iso))
put("prod_pct_zero", 100 * mean(prod_panel$papers == 0))
put("prod_balanced_cy", n_distinct(prod_panel$iso) * length(1984:2024))
put("prod_n_cy_africa", sum(prod_panel$continent == "Africa"))
put("prod_n_ctry_africa", n_distinct(prod_panel$iso[prod_panel$continent == "Africa"]))
tab_out(prod_panel |> left_join(dhs_ctry |> select(iso, income_tab = income), by = "iso") |>
          transmute(iso, name, continent, subregion, region6, income = coalesce(income, income_tab), language,
                    first_survey, n_surveys, PY, year_idx, papers), "S6_productivity_panel")

fit_zinb <- function(formula, data) glmmTMB::glmmTMB(formula, ziformula = ~ year_idx,
                                                     family = glmmTMB::nbinom1, data = data)
tidy_zinb <- function(m, model) {
  ci <- confint(m, method = "wald")
  ci <- ci[!grepl("^cond.Std.Dev|^sd__|Std.Dev", rownames(ci)), , drop = FALSE]
  cf <- summary(m)$coefficients
  out <- bind_rows(
    tibble(part = "count", term = rownames(cf$cond), est = cf$cond[, 1], p = cf$cond[, 4]),
    tibble(part = "zi", term = rownames(cf$zi), est = cf$zi[, 1], p = cf$zi[, 4]))
  lo <- ci[, 1]; hi <- ci[, 2]
  key <- ifelse(grepl("^zi\\.", rownames(ci)), "zi", "count")
  trm <- sub("^(cond|zi)\\.", "", rownames(ci))
  out |> left_join(tibble(part = key, term = trm, lo = lo, hi = hi), by = c("part", "term")) |>
    mutate(model = model, ratio = exp(est), ratio_lo = exp(lo), ratio_hi = exp(hi),
           dispersion = glmmTMB::sigma(m), n_obs = nobs(m),
           n_groups = as.integer(summary(m)$ngrps$cond[1]), aic = AIC(m),
           sd_country = sqrt(as.numeric(glmmTMB::VarCorr(m)$cond[[1]])))
}
z1 <- fit_zinb(papers ~ continent + year_idx + (1 | iso), prod_panel)
z2 <- fit_zinb(papers ~ region6 + year_idx + (1 | iso), prod_panel)
z3 <- fit_zinb(papers ~ region6 + year_idx + (1 | iso),
               filter(prod_panel, continent == "Africa") |> droplevels())
zinb_tab <- bind_rows(tidy_zinb(z1, "Z1 continent"), tidy_zinb(z2, "Z2 African sub-regions vs outside Africa"),
                      tidy_zinb(z3, "Z3 African sub-regions only"))
tab_out(zinb_tab, "T1_T3_zinb")

# Plain-language check: observed papers per country-year by continent
tab_out(prod_panel |> group_by(continent) |>
          summarise(countries = n_distinct(iso), country_years = n(), mean_per_cy = mean(papers),
                    share_zero = mean(papers == 0), papers = sum(papers), .groups = "drop"),
        "S5_productivity_by_continent")

###############################################################################
# H5. Leadership panel and Bayesian hierarchical logistic models
###############################################################################
# Primary analysis: single-country studies (papers analysing DHS data from one
# country), so that every paper has exactly one possible local leader.
# Unit: data country i, year t, with at least one such paper.
# Outcome: number of these papers whose first author is affiliated in country i.

single <- filter(attr_all, single)
lead_cy <- single |> filter(!is.na(fa_iso)) |>
  group_by(iso = data_iso, PY) |>
  summarise(n = n(), local = sum(local_fa), local_ca = sum(local_ca[!is.na(ca_iso)]),
            n_ca = sum(!is.na(ca_iso)), .groups = "drop") |>
  left_join(dhs_ctry, by = "iso") |>
  left_join(surveys |> group_by(iso) |> summarise(sy = list(SurveyYear)), by = "iso") |>
  mutate(cum_surveys = map2_int(sy, PY, ~ sum(.x <= .y)),
         log_cum_surveys = log(pmax(cum_surveys, 1)),
         yearc = (PY - 2010) / 10,                # per decade, centred at 2010
         continent = factor(continent, levels = c("Africa", "Americas", "Asia", "Europe", "Oceania")),
         region6 = factor(region6, levels = c("Eastern Africa", "Middle Africa", "Northern Africa",
                                              "Southern Africa", "Western Africa", "Outside Africa")),
         income = factor(income, levels = c("L", "LM", "UM", "H")),
         language = factor(language, levels = c("English", "French", "Portuguese", "Spanish", "Other")),
         francophone = language == "French") |>
  select(-sy)
put("lead_n_cy", nrow(lead_cy)); put("lead_n_ctry", n_distinct(lead_cy$iso))
put("lead_n_papers", sum(lead_cy$n)); put("lead_n_local", sum(lead_cy$local))
put("lead_pct_local", 100 * sum(lead_cy$local) / sum(lead_cy$n))
put("lead_n_cy_africa", sum(lead_cy$continent == "Africa"))
put("lead_n_ctry_africa", n_distinct(lead_cy$iso[lead_cy$continent == "Africa"]))
put("lead_income_levels", paste(names(table(droplevels(lead_cy$income))), collapse = ","))
tab_out(lead_cy |> select(-francophone), "S7_leadership_panel")

# Local first-author share by period
lls_period <- single |> filter(!is.na(fa_iso)) |> group_by(period) |>
  summarise(n = n(), local_fa = sum(local_fa), local_any = sum(local_any), .groups = "drop") |>
  mutate(pct_fa = 100 * local_fa / n, pct_any = 100 * local_any / n)
tab_out(lls_period, "S8_local_leadership_by_period")
for (i in seq_len(nrow(lls_period))) put(paste0("lls_", lls_period$period[i]), lls_period$pct_fa[i])

stan_fit <- function(formula, data) {
  rstanarm::stan_glmer(formula, data = data, family = binomial(),
                       prior = rstanarm::normal(0, 2.5), prior_intercept = rstanarm::normal(0, 5),
                       chains = CONFIG$stan_chains, iter = CONFIG$stan_iter, seed = CONFIG$seed,
                       cores = min(4, parallel::detectCores()), refresh = 0, adapt_delta = 0.95)
}
tidy_stan <- function(m, model) {
  fx <- names(rstanarm::fixef(m))
  d <- as.matrix(m, pars = fx)
  ll <- rstanarm::log_lik(m)
  w <- suppressWarnings(loo::waic(ll)); l <- suppressWarnings(loo::loo(ll))
  tibble(model = model, term = fx,
         est = colMeans(d), sd = apply(d, 2, sd),
         lo = apply(d, 2, quantile, 0.025), hi = apply(d, 2, quantile, 0.975),
         p_gt0 = colMeans(d > 0)) |>
    mutate(or = exp(est), or_lo = exp(lo), or_hi = exp(hi),
           waic = w$estimates["waic", "Estimate"], looic = l$estimates["looic", "Estimate"],
           n_obs = nobs(m), n_ctry = n_distinct(m$data$iso),
           max_rhat = max(summary(m)[, "Rhat"], na.rm = TRUE),
           min_neff = min(summary(m)[, "n_eff"], na.rm = TRUE))
}
f_rand <- "+ yearc + (1 + yearc | iso)"
b1 <- stan_fit(as.formula(paste("cbind(local, n - local) ~ continent", f_rand)), lead_cy)
b2 <- stan_fit(as.formula(paste("cbind(local, n - local) ~ region6", f_rand)), lead_cy)
afr <- filter(lead_cy, continent == "Africa") |> droplevels()
b3 <- stan_fit(as.formula(paste("cbind(local, n - local) ~ region6", f_rand)), afr)
b3f <- stan_fit(as.formula(paste("cbind(local, n - local) ~ region6 + francophone", f_rand)), afr)
lead_det <- filter(lead_cy, income != "H") |> droplevels()
b4 <- stan_fit(as.formula(paste("cbind(local, n - local) ~ income + language + log_cum_surveys", f_rand)), lead_det)
bayes_tab <- bind_rows(tidy_stan(b1, "B1 continent"), tidy_stan(b2, "B2 African sub-regions vs outside Africa"),
                       tidy_stan(b3, "B3 African sub-regions only"),
                       tidy_stan(b3f, "B3F African sub-regions plus French academic language"),
                       tidy_stan(b4, "B4 country characteristics"))
tab_out(bayes_tab, "T4_T7_bayesian_leadership")
re_sd <- map_dfr(list(B1 = b1, B2 = b2, B3 = b3, B3F = b3f, B4 = b4), function(m) {
  v <- rstanarm::VarCorr(m)$iso
  tibble(sd_intercept = sqrt(v[1, 1]), sd_slope = sqrt(v[2, 2]), corr = attr(v, "correlation")[1, 2])
}, .id = "model")
tab_out(re_sd, "S9_bayesian_random_effects")

# Predicted local first-author probability by continent in 2010 and 2024 (B1)
nd <- expand_grid(continent = levels(lead_cy$continent), PY = c(2000, 2010, 2024)) |>
  mutate(yearc = (PY - 2010) / 10, iso = "NEW", n = 1L, local = 0L)
pp <- rstanarm::posterior_epred(b1, newdata = nd, re.form = NA)
pred_b1 <- nd |> mutate(p = colMeans(pp), lo = apply(pp, 2, quantile, 0.025), hi = apply(pp, 2, quantile, 0.975))
tab_out(pred_b1, "S10_predicted_local_leadership_B1")
saveRDS(list(b1 = b1, b2 = b2, b3 = b3, b3f = b3f, b4 = b4), file.path(CONFIG$out_dir, "bayes_models.rds"))

# Sensitivity: alternative academic-language classification (Rwanda as French,
# Egypt and Jordan as English), refitting models B4 and B3F
lead_alt <- lead_cy |>
  mutate(language = case_when(iso %in% c("EGY", "JOR") ~ "English", iso == "RWA" ~ "French",
                              TRUE ~ as.character(language)),
         language = factor(language, levels = levels(factor(lead_cy$language))),
         francophone = language == "French")
b4_alt <- stan_fit(as.formula(paste("cbind(local, n - local) ~ income + language + log_cum_surveys", f_rand)),
                   filter(lead_alt, income != "H") |> droplevels())
b3f_alt <- stan_fit(as.formula(paste("cbind(local, n - local) ~ region6 + francophone", f_rand)),
                    filter(lead_alt, continent == "Africa") |> droplevels())
tab_out(bind_rows(tidy_stan(b4_alt, "B4 alternative language classification"),
                  tidy_stan(b3f_alt, "B3F alternative language classification")), "S19_language_sensitivity")

###############################################################################
# H6. Distance to lead
###############################################################################
# For each single-country study: great-circle distance (km) between the
# centroid of the data country and the centroid of the first author's country
# (0 when the first author is local). Country-year mean, log(1 + km).

haversine <- function(lat1, lon1, lat2, lon2, R = 6371) {
  r <- pi / 180; dlat <- (lat2 - lat1) * r; dlon <- (lon2 - lon1) * r
  a <- sin(dlat / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin(dlon / 2)^2
  2 * R * asin(pmin(1, sqrt(a)))
}
dist_pp <- single |> filter(!is.na(fa_iso)) |>
  left_join(centroids, by = c("data_iso" = "iso")) |>
  left_join(centroids |> rename(lon_a = lon, lat_a = lat), by = c("fa_iso" = "iso")) |>
  mutate(km = if_else(local_fa, 0, haversine(lat, lon, lat_a, lon_a))) |>
  filter(!is.na(km))
put("dist_n_missing_centroid", sum(!(single$fa_iso %in% centroids$iso) & !is.na(single$fa_iso)))
dist_cy <- dist_pp |> group_by(iso = data_iso, PY) |> summarise(km = mean(km), n = n(), .groups = "drop") |>
  left_join(dhs_ctry |> select(iso, continent, region6), by = "iso") |>
  mutate(continent = factor(continent, levels = c("Africa", "Americas", "Asia", "Europe", "Oceania")),
         year_s = as.numeric(scale(PY)), lkm = log1p(km))
put("dist_sd_year", sd(dist_cy$PY)); put("dist_n_cy", nrow(dist_cy)); put("dist_n_ctry", n_distinct(dist_cy$iso))
lmm <- lme4::lmer(lkm ~ continent + year_s + (1 | iso), data = dist_cy, REML = TRUE)
ci <- suppressMessages(confint(lmm, method = "Wald"))
fx <- lme4::fixef(lmm)
lmm_tab <- tibble(term = names(fx), est = fx, lo = ci[names(fx), 1], hi = ci[names(fx), 2]) |>
  mutate(mult = exp(est), mult_lo = exp(lo), mult_hi = exp(hi))
tab_out(lmm_tab, "T8_distance_lmm")
# Observed mean distance by period (km), all single-country papers
dist_period <- dist_pp |> group_by(period) |>
  summarise(mean_km = mean(km), median_km = median(km), pct_zero = 100 * mean(km == 0), n = n(), .groups = "drop")
tab_out(dist_period, "S11_distance_by_period")
dist_year <- dist_pp |> group_by(PY) |>
  summarise(mean_km = mean(km), q1 = quantile(km, 0.25), q3 = quantile(km, 0.75), n = n(), .groups = "drop")
gd <- ggplot(filter(dist_year, n >= 5), aes(PY, mean_km)) +
  geom_ribbon(aes(ymin = q1, ymax = q3), fill = "grey80") + geom_line(linewidth = 0.8) +
  geom_smooth(method = "lm", se = FALSE, linetype = 2, colour = "#B2182B", formula = y ~ x) +
  labs(x = "Publication year", y = "Distance from data country to first author (km)") +
  theme_minimal(base_size = 10)
fig_out(gd, "FigA_distance_trend", w = 160, h = 95)

# Spatial checks on country-level mean residuals (appendix)
res_ctry <- dist_cy |> mutate(res = residuals(lmm)) |> group_by(iso) |>
  summarise(res = mean(res), lkm = mean(lkm), year_s = mean(year_s), continent = first(continent), .groups = "drop")
w_poly <- world |> select(iso) |> filter(iso %in% res_ctry$iso) |> distinct(iso, .keep_all = TRUE)
res_sf <- w_poly |> left_join(res_ctry, by = "iso") |> filter(!is.na(res))
nb_q <- spdep::poly2nb(sf::st_make_valid(res_sf), queen = TRUE)
lw_q <- spdep::nb2listw(nb_q, style = "W", zero.policy = TRUE)
mi_res <- spdep::moran.test(res_sf$res, lw_q, zero.policy = TRUE)
gc_res <- spdep::geary.test(res_sf$res, lw_q, zero.policy = TRUE)
sem <- spatialreg::errorsarlm(lkm ~ continent + year_s, data = res_sf, listw = lw_q, zero.policy = TRUE)
slm <- spatialreg::lagsarlm(lkm ~ continent + year_s, data = res_sf, listw = lw_q, zero.policy = TRUE)
ols <- lm(lkm ~ continent + year_s, data = res_sf)
spat_tab <- tibble(
  test = c("Moran I (LMM residuals)", "Geary C (LMM residuals)", "SEM lambda", "SLM rho"),
  stat = c(mi_res$estimate[1], gc_res$estimate[1], sem$lambda, slm$rho),
  p = c(mi_res$p.value, gc_res$p.value, summary(sem)$LR1$p.value, summary(slm)$LR1$p.value),
  aic = c(NA, NA, AIC(sem), AIC(slm)), aic_ols = AIC(ols), n_ctry = nrow(res_sf),
  n_no_neighbour = sum(spdep::card(nb_q) == 0))
tab_out(spat_tab, "S12_spatial_checks_distance")
coef_sp <- bind_rows(
  tibble(model = "SEM", term = names(coef(sem)), est = coef(sem), se = sqrt(diag(vcov(sem)))[names(coef(sem))]),
  tibble(model = "SLM", term = names(coef(slm)), est = coef(slm), se = sqrt(diag(vcov(slm)))[names(coef(slm))])) |>
  filter(term != "lambda", term != "rho") |>
  mutate(mult = exp(est), lo = exp(est - 1.96 * se), hi = exp(est + 1.96 * se), p = 2 * pnorm(-abs(est / se)))
tab_out(coef_sp, "S13_spatial_models_distance")
mres <- ggplot(world |> left_join(res_ctry, by = "iso")) +
  geom_sf(aes(fill = res), colour = "white", linewidth = 0.1) +
  scale_fill_gradient2(low = "#2166AC", mid = "grey95", high = "#B2182B", na.value = "grey85",
                       name = "Mean residual\nlog(1 + km)") +
  map_coord + theme_void(base_size = 9) + theme(plot.margin = margin(3, 3, 3, 3, "mm"))
fig_out(mres, "FigA_residual_map", w = 180, h = 84)

###############################################################################
# H7. Spatial autocorrelation of local leadership share
###############################################################################
lls_ctry_period <- single |> filter(!is.na(fa_iso)) |>
  group_by(iso = data_iso, period) |> summarise(n = n(), lls = mean(local_fa), .groups = "drop")
lls_ctry_all <- single |> filter(!is.na(fa_iso)) |>
  group_by(iso = data_iso) |> summarise(n = n(), local = sum(local_fa), lls = mean(local_fa),
                                        local_ca = mean(local_ca[!is.na(ca_iso)]),
                                        local_any = mean(local_any), .groups = "drop") |>
  left_join(dhs_ctry |> select(iso, name, continent, subregion, language, income), by = "iso")
tab_out(lls_ctry_all |> arrange(desc(n)), "S14_local_leadership_by_country")
moran_period <- function(df, k = 3, nsim = 999) {
  df <- df |> inner_join(centroids, by = "iso")
  if (nrow(df) < 8) return(tibble(n_ctry = nrow(df), I = NA, p = NA))
  nb <- spdep::knn2nb(spdep::knearneigh(cbind(df$lon, df$lat), k = k, longlat = TRUE))
  lw <- spdep::nb2listw(nb, style = "W")
  mt <- spdep::moran.mc(df$lls, lw, nsim = nsim)
  tibble(n_ctry = nrow(df), I = mt$statistic, p = mt$p.value)
}
set.seed(CONFIG$seed)
moran_tab <- lls_ctry_period |> filter(n >= 5) |> group_by(period) |> group_modify(~ moran_period(.x)) |> ungroup()
moran_tab <- bind_rows(moran_tab, moran_period(filter(lls_ctry_all, n >= 5)) |> mutate(period = "1984-2024"))
tab_out(moran_tab, "T9_moran_lls")

# Local Moran (LISA) on 1984 to 2024 country shares: named hot and cold spots
lisa_df <- filter(lls_ctry_all, n >= CONFIG$min_papers_map) |> inner_join(centroids, by = "iso")
nb_k <- spdep::knn2nb(spdep::knearneigh(cbind(lisa_df$lon, lisa_df$lat), k = 3, longlat = TRUE))
lw_k <- spdep::nb2listw(nb_k, style = "W")
set.seed(CONFIG$seed)
lm_loc <- spdep::localmoran_perm(lisa_df$lls, lw_k, nsim = 999)
z <- as.numeric(scale(lisa_df$lls)); lag_z <- spdep::lag.listw(lw_k, z)
lisa_df <- lisa_df |> mutate(Ii = lm_loc[, "Ii"], p = lm_loc[, "Pr(z != E(Ii)) Sim"],
                             quad = case_when(p > 0.05 ~ "Not significant",
                                              z > 0 & lag_z > 0 ~ "High-high (hot spot)",
                                              z < 0 & lag_z < 0 ~ "Low-low (cold spot)",
                                              z > 0 ~ "High-low", TRUE ~ "Low-high"))
tab_out(lisa_df |> select(iso, name, continent, n, lls, Ii, p, quad), "T10_lisa_clusters")
put("hotspots", paste(sort(lisa_df$name[lisa_df$quad == "High-high (hot spot)"]), collapse = ", "))
put("coldspots", paste(sort(lisa_df$name[lisa_df$quad == "Low-low (cold spot)"]), collapse = ", "))
put("lisa_n_ctry", nrow(lisa_df))

ml <- ggplot(world |> left_join(lls_ctry_all |> filter(n >= CONFIG$min_papers_map), by = "iso")) +
  geom_sf(aes(fill = lls), colour = "white", linewidth = 0.1) +
  geom_sf(data = world |> inner_join(filter(lisa_df, quad == "High-high (hot spot)") |> select(iso), by = "iso"),
          fill = NA, colour = "black", linewidth = 0.5) +
  scale_fill_viridis_c(option = "plasma", limits = c(0, 1), na.value = "grey85",
                       name = "Share of single-country\nstudies with a local\nfirst author") +
  map_coord + theme_void(base_size = 9) + theme(plot.margin = margin(3, 3, 3, 3, "mm"))
fig_out(ml, "Fig_map_local_leadership", w = 190, h = 88)

g_lls <- lls_period |> select(period, `First author` = pct_fa, `Any author` = pct_any) |>
  pivot_longer(-period) |>
  ggplot(aes(period, value, colour = name, group = name)) + geom_line(linewidth = 0.9) + geom_point(size = 2) +
  scale_colour_manual(values = c("#7570B3", "#1B9E77"), name = "Author based in the data country") +
  labs(x = NULL, y = "Single-country studies (%)") + ylim(0, 100) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom")
fig_out(g_lls, "Fig_local_leadership_by_period", w = 140, h = 95)

###############################################################################
# H8. Concentration by period
###############################################################################
gini <- function(x) { x <- sort(x); n <- length(x); if (n < 2 || sum(x) == 0) return(NA_real_)
  sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x)) }
hhi  <- function(x) { s <- x / sum(x); sum(s^2) }
top5 <- function(x) sum(sort(x, decreasing = TRUE)[1:min(5, length(x))]) / sum(x)
fa_ever <- unique(na.omit(main$fa_iso))
conc <- map_dfr(CONFIG$period_labels, function(p) {
  end_year <- as.integer(substr(p, 6, 9))
  dhs_p <- dhs_ctry$iso[dhs_ctry$first_survey <= end_year]
  fa_x <- main |> filter(period == p, !is.na(fa_iso)) |> count(fa_iso)
  fa_full <- tibble(iso = fa_ever) |> left_join(fa_x, by = c("iso" = "fa_iso")) |> mutate(n = coalesce(n, 0L))
  du <- attr_all |> filter(period == p) |> count(data_iso)
  du_full <- tibble(iso = dhs_p) |> left_join(du, by = c("iso" = "data_iso")) |> mutate(n = coalesce(n, 0L))
  ll <- single |> filter(period == p, local_fa) |> count(data_iso)
  ll_full <- tibble(iso = dhs_p) |> left_join(ll, by = c("iso" = "data_iso")) |> mutate(n = coalesce(n, 0L))
  bind_rows(
    tibble(measure = "First-author output (all countries)", n_ctry = nrow(fa_full), active = sum(fa_full$n > 0),
           gini = gini(fa_full$n), gini_active = gini(fa_full$n[fa_full$n > 0]), hhi = hhi(fa_full$n), top5 = top5(fa_full$n)),
    tibble(measure = "Use of DHS data (DHS countries)", n_ctry = nrow(du_full), active = sum(du_full$n > 0),
           gini = gini(du_full$n), gini_active = gini(du_full$n[du_full$n > 0]), hhi = hhi(du_full$n), top5 = top5(du_full$n)),
    tibble(measure = "Locally led studies (DHS countries)", n_ctry = nrow(ll_full), active = sum(ll_full$n > 0),
           gini = gini(ll_full$n), gini_active = gini(ll_full$n[ll_full$n > 0]), hhi = hhi(ll_full$n), top5 = top5(ll_full$n))
  ) |> mutate(period = p)
})
tab_out(conc, "T11_concentration")
ll_top <- single |> filter(local_fa) |> count(period, data_iso) |> group_by(period) |>
  arrange(desc(n), .by_group = TRUE) |> slice_head(n = 5) |> mutate(name = iso_name(data_iso)) |> ungroup()
tab_out(ll_top, "S15_top_locally_led_countries_by_period")
for (p in CONFIG$period_labels) put(paste0("ll_top5_", p), paste(filter(ll_top, period == p)$name, collapse = ", "))

###############################################################################
# H9. Sensitivity analyses
###############################################################################
cy_metrics <- function(df, w = NULL) {
  df |> filter(!is.na(fa_iso)) |> group_by(data_iso, PY) |>
    summarise(lls_fa = weighted.mean(local_fa, w = wt), lls_ca = weighted.mean(local_ca, w = wt),
              count = sum(wt), .groups = "drop")
}
sens_all <- attr_all |> mutate(wt = 1)
sens_frac <- attr_all |> mutate(wt = 1 / n_data)
m_unw <- cy_metrics(sens_all); m_frac <- cy_metrics(sens_frac)
m_single <- cy_metrics(single |> mutate(wt = 1))
ctry_fa_ca <- single |> filter(!is.na(fa_iso), !is.na(ca_iso)) |> group_by(data_iso) |>
  summarise(fa = mean(local_fa), ca = mean(local_ca), n = n(), .groups = "drop") |> filter(n >= 10)
comp_sm <- inner_join(m_single, m_unw, by = c("data_iso", "PY"), suffix = c("_s", "_a"))
eng <- single |> filter(str_detect(language, "English"))
sens <- tibble(
  check = c("First vs corresponding author, country level (r)",
            "Single-country vs all attributions, country-year LLS (r)",
            "Unweighted vs fractional, country-year counts (r)",
            "Unweighted vs fractional, country-year LLS (r)",
            "Local first author, single-country studies (%)",
            "Local first author, all attributions (%)",
            "Local first author, multi-country studies, any of the data countries (%)",
            "Local first author, English-language records only (%)",
            "Local corresponding author, single-country studies (%)"),
  value = c(cor(ctry_fa_ca$fa, ctry_fa_ca$ca),
            cor(comp_sm$lls_fa_s, comp_sm$lls_fa_a),
            cor(m_unw$count, m_frac$count),
            cor(m_unw$lls_fa, m_frac$lls_fa),
            100 * mean(single$local_fa[!is.na(single$fa_iso)]),
            100 * mean(attr_all$local_fa[!is.na(attr_all$fa_iso)]),
            100 * (attr_all |> filter(!single, !is.na(fa_iso)) |> group_by(idx) |> summarise(l = any(local_fa)) |> pull(l) |> mean()),
            100 * mean(eng$local_fa[!is.na(eng$fa_iso)]),
            100 * mean(single$local_ca[!is.na(single$ca_iso)])))
tab_out(sens, "T12_sensitivity")
put("r_fa_ca", sens$value[1]); put("n_ctry_fa_ca", nrow(ctry_fa_ca))
# English-only refit of the continent model (B1)
lead_eng <- eng |> filter(!is.na(fa_iso)) |> group_by(iso = data_iso, PY) |>
  summarise(n = n(), local = sum(local_fa), .groups = "drop") |>
  left_join(lead_cy |> distinct(iso, continent), by = "iso") |> mutate(yearc = (PY - 2010) / 10)
b1e <- stan_fit(as.formula(paste("cbind(local, n - local) ~ continent", f_rand)), lead_eng)
tab_out(tidy_stan(b1e, "B1 English-language records only"), "S16_bayes_english_only")
# Corresponding-author version of B1
lead_ca <- single |> filter(!is.na(ca_iso)) |> group_by(iso = data_iso, PY) |>
  summarise(n = n(), local = sum(local_ca), .groups = "drop") |>
  left_join(lead_cy |> distinct(iso, continent), by = "iso") |> mutate(yearc = (PY - 2010) / 10)
b1c <- stan_fit(as.formula(paste("cbind(local, n - local) ~ continent", f_rand)), lead_ca)
tab_out(tidy_stan(b1c, "B1 corresponding author"), "S17_bayes_corresponding_author")

###############################################################################
# H10. Institutions of locally led papers
###############################################################################
norm_inst <- function(x) x |> str_replace_all("\\s+", " ") |> str_remove("^The ") |> str_to_title()
inst_tab <- single |> filter(local_fa, !is.na(fa_inst)) |> mutate(inst = norm_inst(fa_inst)) |>
  count(data_iso, inst, sort = TRUE) |> group_by(data_iso) |> slice_head(n = 3) |> ungroup() |>
  mutate(name = iso_name(data_iso))
top_ll_ctry <- single |> filter(local_fa) |> count(data_iso, sort = TRUE) |> slice_head(n = 10)
tab_out(inst_tab |> filter(data_iso %in% top_ll_ctry$data_iso) |>
          left_join(top_ll_ctry |> rename(country_local_papers = n), by = "data_iso"),
        "T13_top_institutions_locally_led")
inst_hic <- main |> filter(fa_inc == "H", !is.na(fa_inst)) |> mutate(inst = norm_inst(fa_inst)) |>
  count(fa_iso, inst, sort = TRUE) |> slice_head(n = 10) |> mutate(name = iso_name(fa_iso))
tab_out(inst_hic, "S18_top_institutions_hic_first_authors")

###############################################################################
# H11. Topics by author geography
###############################################################################
topic_labels <- c(
  "1" = "Fertility, family planning and empowerment",
  "2" = "Child nutrition, feeding and growth",
  "3" = "Spatial and multilevel analyses of anaemia and immunisation",
  "4" = "HIV and sexual health",
  "5" = "Inequalities, urban and rural differences and trends",
  "6" = "Intimate partner violence and chronic disease risk",
  "7" = "Child and neonatal mortality",
  "8" = "Maternal health care use")
if (file.exists(topic_file)) {
  tp <- read_csv(topic_file, show_col_types = FALSE)
  chk <- main |> select(row_id) |> left_join(tp |> select(row_id), by = "row_id")
  tdf <- main |> inner_join(tp |> select(row_id, dominant), by = "row_id") |>
    mutate(topic = factor(topic_labels[as.character(dominant)], levels = topic_labels),
           fa_group = case_when(fa_inc == "H" ~ "HIC first author", fa_inc %in% c("L", "LM", "UM") ~ "LMIC first author"))
  put("topic_n_docs", nrow(tdf))
  share_by <- function(df, var) df |> filter(!is.na({{ var }})) |> count({{ var }}, topic) |>
    group_by({{ var }}) |> mutate(share = 100 * n / sum(n)) |> ungroup()
  t_inc <- share_by(tdf, fa_group)
  t_per <- share_by(tdf, period)
  # Local vs non-local first author among single-country studies
  tl <- single |> filter(!is.na(fa_iso)) |> distinct(idx, data_iso, local_fa, fa_inc) |>
    inner_join(tdf |> select(idx, topic), by = "idx") |>
    left_join(dhs_ctry |> select(iso, continent), by = c("data_iso" = "iso")) |>
    mutate(lead = if_else(local_fa, "Local first author", "Non-local first author"))
  t_loc <- share_by(tl, lead)
  t_cont <- share_by(tl, continent)
  tab_out(bind_rows(t_inc |> rename(group = fa_group) |> mutate(by = "First-author income group"),
                    t_loc |> rename(group = lead) |> mutate(by = "Leadership (single-country studies)"),
                    t_cont |> rename(group = continent) |> mutate(by = "Continent of data country"),
                    t_per |> rename(group = period) |> mutate(by = "Period")),
            "T14_topic_shares")
  cs_inc <- suppressWarnings(chisq.test(table(tdf$fa_group, tdf$topic)))
  cs_loc <- suppressWarnings(chisq.test(table(tl$lead, tl$topic)))
  cramer <- function(cs) sqrt(cs$statistic / (sum(cs$observed) * (min(dim(cs$observed)) - 1)))
  put("topic_chisq_inc_p", cs_inc$p.value); put("topic_cramer_inc", cramer(cs_inc))
  put("topic_chisq_loc_p", cs_loc$p.value); put("topic_cramer_loc", cramer(cs_loc))
  # Period-adjusted odds ratio of each topic for an LMIC (vs HIC) first author
  or_tab <- map_dfr(levels(tdf$topic), function(k) {
    d <- filter(tdf, !is.na(fa_group)) |> mutate(y = topic == k, lmic = fa_group == "LMIC first author")
    m <- glm(y ~ lmic + period, family = binomial, data = d)
    b <- coef(summary(m))["lmicTRUE", ]
    tibble(topic = k, or = exp(b[1]), lo = exp(b[1] - 1.96 * b[2]), hi = exp(b[1] + 1.96 * b[2]), p = b[4],
           share_hic = 100 * mean(d$y[!d$lmic]), share_lmic = 100 * mean(d$y[d$lmic]))
  })
  tab_out(or_tab, "T15_topic_or_lmic_first_author")
  gt <- t_inc |> ggplot(aes(share, topic, fill = fa_group)) +
    geom_col(position = position_dodge(width = 0.75), width = 0.7) +
    scale_fill_manual(values = c("#B2182B", "#2166AC"), name = NULL) +
    scale_y_discrete(limits = rev(levels(tdf$topic))) +
    labs(x = "Share of papers with this dominant topic (%)", y = NULL) +
    theme_minimal(base_size = 10) + theme(legend.position = "bottom")
  fig_out(gt, "Fig_topics_by_first_author_income", w = 170, h = 100)
  gp <- t_per |> ggplot(aes(period, share, fill = topic)) + geom_col(width = 0.7) +
    scale_fill_brewer(palette = "Set2", name = NULL) +
    labs(x = NULL, y = "Share of papers (%)") + theme_minimal(base_size = 10) +
    theme(legend.position = "right")
  fig_out(gp, "FigA_topics_by_period", w = 180, h = 100)
} else {
  message("topics.csv not found: run hpo_topics.py first to add the topic analysis.")
}

###############################################################################
# Numbers for the manuscript
###############################################################################
fmt_num <- function(x) {
  if (is.character(x)) return(x)
  if (length(x) != 1 || is.na(x)) return(as.character(x))
  if (abs(x - round(x)) < 1e-9 && abs(x) >= 1) return(format(round(x), big.mark = ",", scientific = FALSE))
  formatC(x, digits = 3, format = "fg", flag = "#")
}
writeLines(sprintf("%s\t%s", names(NUM), vapply(NUM, fmt_num, "")),
           file.path(CONFIG$out_dir, "numbers.tsv"))
message("Done. Outputs in ", CONFIG$out_dir)
