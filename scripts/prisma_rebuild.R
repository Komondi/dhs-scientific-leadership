###############################################################################
# PRISMA rebuild: deduplication and screening of the database exports
#
#   Rscript scripts/prisma_rebuild.R   (run from the repository root)
#
# What it does
#   1. Reads the raw database exports exactly as 00_data_processing.R does
#      (same files, same column harmonisation), but WITHOUT the per-database
#      distinct() calls, so within-database duplicates are counted.
#   2. Fixes the merge bug (CINAHL and Wiley were replaced by WoS copies).
#   3. Deduplicates by DOI, or by normalised title + year when the DOI is
#      missing (instead of collapsing all missing-DOI records into one).
#   4. Fills missing abstracts from Evans_DHS_abstract_na_copy.xlsx, applies the
#      screening rules one by one, and counts what each rule removes.
#
# Outputs (in out_dir)
#   prisma_stage_log.csv        every number needed for the PRISMA diagram
#   DHS_Final_Data_rebuild.csv  the included records (can be used as
#                               CONFIG$data_file in dhs_revision_analysis.R)
#   included_by_source.csv      which database each included record came from
#
# Your original files are not modified or overwritten.
###############################################################################

# ---- PATHS (relative to the repository root) --------------------------------
# The raw database exports are licensed and not included in the repository.
# Put them in a folder and point DHS_RAW_DIR to it, or use raw_exports/.
data_dir <- Sys.getenv("DHS_RAW_DIR", "raw_exports")   # folder with the raw exports
out_dir  <- "prisma_rebuild_outputs"                    # created if missing
# -----------------------------------------------------------------------------

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
for (pkg in c("dplyr", "tidyverse", "readxl", "stringr", "purrr", "readr", "igraph")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}
suppressPackageStartupMessages({
  library(tidyverse); library(readxl)
})

#-------------------------------------------------------------------------------------------------------------------------#


# ---- Input files ------------------------------------------------------------
# read.csv() that also strips a byte-order mark from the first column name
# (the PubMed and Scopus exports start with one; without this, PMID and
# Authors are read as "X.U.FEFF.PMID" or "X...PMID" and the script fails)
# Text that is not valid UTF-8 (some exports, e.g. scopus_3.csv, are
# Windows-1252) is converted to UTF-8, so the output file has one encoding.
fix_utf8 <- function(x) {
  if (!is.character(x)) return(x)
  bad <- !is.na(x) & !validUTF8(x)
  if (any(bad)) x[bad] <- iconv(x[bad], from = "windows-1252", to = "UTF-8", sub = " ")
  x
}
read_csv_bom <- function(path, ...) {
  d <- read.csv(path, ...)
  names(d)[1] <- sub("^(X\\.U\\.FEFF\\.|X\\.\\.\\.|\u00ef\\.\\.)", "", names(d)[1])
  d[] <- lapply(d, fix_utf8)
  d
}
# First file in `options` that exists in data_dir, or NA
pick_file <- function(options) {
  hit <- options[file.exists(file.path(data_dir, options))]
  if (length(hit) == 0) NA_character_ else hit[1]
}
wiley_file <- pick_file(c("Wiley_data.xlsx", "Wiley_data_1.xlsx"))
dims_file  <- pick_file(c("Dimensions-Publication-2025-07-10_12-18-11.xlsx", "Dimensions_data.xlsx"))
abs_name   <- pick_file(c("Evans_DHS_abstract_na_copy.xlsx", "Evans_DHS_abstract_na.xlsx"))
fallback_notes <- c(
  if (identical(wiley_file, "Wiley_data_1.xlsx"))
    "Wiley: raw export not found, using Wiley_data_1.xlsx (already deduplicated; take within-database duplicates for Wiley from the original PRISMA, 42).",
  if (identical(dims_file, "Dimensions_data.xlsx"))
    "Dimensions: raw export not found, using Dimensions_data.xlsx (already deduplicated; the original PRISMA reports 0 duplicates).",
  if (identical(abs_name, "Evans_DHS_abstract_na.xlsx"))
    "Abstracts: Evans_DHS_abstract_na_copy.xlsx not found, using Evans_DHS_abstract_na.xlsx.")
for (m in fallback_notes) message("NOTE: ", m)

required <- c("PubMed_Search_1.csv", "PubMed_Search_2.csv", "PubMed_Search_3.csv",
              "PubMed_Search_4.csv", "Scopus_1.csv", "scopus_2.csv", "scopus_3.csv",
              "CINAHL.csv")
missing_req <- required[!file.exists(file.path(data_dir, required))]
if (is.na(wiley_file)) missing_req <- c(missing_req, "Wiley_data.xlsx")
if (is.na(dims_file))  missing_req <- c(missing_req, "Dimensions-Publication-2025-07-10_12-18-11.xlsx")
if (length(missing_req) > 0) {
  stop("These input files are not in data_dir (", data_dir, "):\n  ",
       paste(missing_req, collapse = "\n  "),
       "\nCopy the original database exports there (see the README notes at the top of this script).")
}

PubMed_Search_1 <- read_csv_bom(file.path(data_dir, "PubMed_Search_1.csv"), header = TRUE)

PubMed_Search_2 <- read_csv_bom(file.path(data_dir, "PubMed_Search_2.csv"), header = TRUE)

PubMed_Search_3 <- read_csv_bom(file.path(data_dir, "PubMed_Search_3.csv"), header = TRUE)

PubMed_Search_4 <- read_csv_bom(file.path(data_dir, "PubMed_Search_4.csv"), header = TRUE)


#------------------------------Merge all four datasets into one-----------------------------------------------------------#

PubMed_data <- bind_rows(PubMed_Search_1, PubMed_Search_2, PubMed_Search_3, PubMed_Search_4)


#------------------------------Remove duplicate rows based on PubMed ID or title------------------------------------------#

# [PRISMA rebuild] disabled, deduplication is counted below: PubMed_data <- PubMed_data %>% distinct(PMID, .keep_all = TRUE)  


# [PRISMA rebuild] disabled, deduplication is counted below: PubMed_data <- PubMed_data %>% distinct(Title, .keep_all = TRUE)  #  title


#---------------------------------------------Save as excel---------------------------------------------------------------#

#write_xlsx(PubMed_data, path = file.path(data_dir, "PubMed_data.xlsx"))

#-------------------------------------------------------------------------------------------------------------------------#
#----------------------------------------------Load the webSci datasets---------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------------------#

#-------------------------------Function to read and fix variables  to character------------------------------------------#

read_and_fix <- function(path) {
  df <- readxl::read_excel(path)
  
  # List of known inconsistent columns
  cols_to_fix <- c("Volume", "Issue", "Supplement", "Part Number")
  
  # Convert all to character if present
  for (col in cols_to_fix) {
    if (col %in% names(df)) {
      df[[col]] <- as.character(df[[col]])
    }
  }
  
  return(df)
}

#----------------------------------------------------List all file paths--------------------------------------------------#

# The 17 Web of Science exports listed in the original 00_data_processing.R.
# Any savedrecs*.xls file in data_dir is read; missing or renamed files are
# reported so the identified count can be checked against the PRISMA figure.
expected_wos <- c("savedrecs.xls", "savedrecs1&3 (1).xls", "savedrecs (1&2).xls",
                  "savedrecs 1&3(2).xls", "savedrecs 2&3(3).xls", "savedrecs2&3 (4).xls",
                  "savedrecs2&3 (5).xls", "savedrecs (1).xls", "savedrecs (2).xls",
                  "savedrecs (3).xls", "savedrecs (4).xls", "savedrecs (5).xls",
                  "savedrecs (6).xls", "savedrecs (7).xls", "savedrecs (8).xls",
                  "savedrecs (9).xls", "savedrecs (10).xls")
found_wos <- list.files(data_dir, pattern = "^savedrecs.*\\.xlsx?$", ignore.case = TRUE)
missing_wos <- setdiff(expected_wos, found_wos)
extra_wos   <- setdiff(found_wos, expected_wos)
if (length(missing_wos) > 0) {
  message("NOTE: these Web of Science files from the original script are not in data_dir:\n  ",
          paste(missing_wos, collapse = "\n  "))
}
if (length(extra_wos) > 0) {
  message("NOTE: these extra Web of Science files were found and will be read:\n  ",
          paste(extra_wos, collapse = "\n  "))
}
if (length(found_wos) == 0) stop("No savedrecs*.xls files found in ", data_dir)
file_paths <- file.path(data_dir, found_wos)
wos_files_log <- tibble(file = c(expected_wos, extra_wos),
                        status = ifelse(c(expected_wos, extra_wos) %in% found_wos, "read", "missing"))

#------------------------------Merge all four datasets into one-----------------------------------------------------------#

WebSci_data <- file_paths %>% map_df(read_and_fix)


#------------------------------Remove duplicate rows based on PubMed ID or title------------------------------------------#

# [PRISMA rebuild] disabled, deduplication is counted below: WebSci_data <- WebSci_data %>% distinct(DOI, .keep_all = TRUE)  

#---------------------------------------------Save as excel---------------------------------------------------------------#


#write_xlsx(WebSci_data, file.path(data_dir, "WebSci_data.xlsx"))



#-------------------------------------------------------------------------------------------------------------------------#
#----------------------------------------------Load the scopus datasets---------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------------------#



# Fix function to harmonize data types
fix_scopus_cols <- function(df) {
  cols_to_fix <- c("Conference.code", "PubMed.ID")  # Add more if needed
  for (col in cols_to_fix) {
    if (col %in% names(df)) {
      df[[col]] <- as.character(df[[col]])
    }
  }
  return(df)
}



Scopus_1 <- read_csv_bom(file.path(data_dir, "Scopus_1.csv"), header = TRUE)

scopus_2 <- read_csv_bom(file.path(data_dir, "scopus_2.csv"), header = TRUE)

scopus_3 <- read_csv_bom(file.path(data_dir, "scopus_3.csv"), header = TRUE)

column_names <- colnames(scopus_2)

scopus_3 <- scopus_3 %>% dplyr::select(all_of(column_names))

Scopus_1 <- fix_scopus_cols(Scopus_1)
scopus_2 <- fix_scopus_cols(scopus_2)
scopus_3 <- fix_scopus_cols(scopus_3)

#------------------------------Merge all four datasets into one-----------------------------------------------------------#

Scopus_data <- bind_rows(Scopus_1, scopus_2, scopus_3)

#------------------------------Remove duplicate rows based on PubMed ID or title------------------------------------------#

# [PRISMA rebuild] disabled, deduplication is counted below: Scopus_data <- Scopus_data %>% distinct(DOI, .keep_all = TRUE)  


#---------------------------------------------Save as excel---------------------------------------------------------------#


#write.csv(Scopus_data, file.path(data_dir, "Scopus_data.csv"))



#-------------------------------------------------------------------------------------------------------------------------#
#----------------------------------------------Load the CINAHL.csv datasets---------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------------------#

CINAHL_data <- read_csv_bom(file.path(data_dir, "CINAHL.csv"), header = TRUE)


#------------------------------Remove duplicate rows based on PubMed ID or title------------------------------------------#

# [PRISMA rebuild] disabled, deduplication is counted below: CINAHL_data <- CINAHL_data %>% distinct(DOI, .keep_all = TRUE)  



#---------------------------------------------Save as excel---------------------------------------------------------------#


#write.csv(CINAHL_data, file.path(data_dir, "CINAHL_data.csv"))


#-------------------------------------------------------------------------------------------------------------------------#
#----------------------------------------------Load the Wiley datasets---------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------------------#


Wiley_data <- read_excel(file.path(data_dir, wiley_file))

#------------------------------Remove duplicate rows based on PubMed ID or title------------------------------------------#

# [PRISMA rebuild] disabled, deduplication is counted below: Wiley_data <- Wiley_data %>% distinct(DOI, .keep_all = TRUE)  

#write_xlsx(Wiley_data, file.path(data_dir, "Wiley_data_1.xlsx"))



#-------------------------------------------------------------------------------------------------------------------------#
#----------------------------------------------Load the Dimension datasets------------------------------------------------#
#-------------------------------------------------------------------------------------------------------------------------#

Dimensions <- read_excel(file.path(data_dir, dims_file))


#------------------------------Remove duplicate rows based on PubMed ID or title------------------------------------------#

# [PRISMA rebuild] no dedup here; counted below
Dimensions_data <- Dimensions  

#write_xlsx(Dimensions_data, file.path(data_dir, "Dimensions_data.xlsx"))

#------------------------------------------------------------------------------------------------------------------------#
#----------------------------------------------Standardizing variables---------------------------------------------------#
#------------------------------------------------------------------------------------------------------------------------#
#-----------------------------------------------------scopus-------------------------------------------------------------#

Scopus_data_selected <- Scopus_data |> dplyr::select(Authors, Author.full.names, Author.s..ID, Title, Year, Source.title, Volume,
                                              Issue, Cited.by, DOI, Link, Affiliations, Authors.with.affiliations, Abstract,
                                              Author.Keywords, Index.Keywords, Funding.Details, Funding.Texts, References,
                                              Correspondence.Address, Publisher, Conference.name, Conference.date,
                                              Conference.location, PubMed.ID, Language.of.Original.Document,
                                              Abbreviated.Source.Title, Document.Type, Publication.Stage, Open.Access,
                                              Source, Editors) |> rename(
                                                AllAuthors = Authors, AuthorWithID = Author.full.names,
                                                AuthorsID = Author.s..ID, ArticleTitle = Title, PubYear = Year,
                                                Journal = Source.title,
                                                Timescited = Cited.by, Url = Link,
                                                AuthorsAffiliations = Authors.with.affiliations,
                                                AuthorKeywords = Author.Keywords, FundingOrganization = Funding.Details,
                                                FundingText = Funding.Texts,
                                                CorrespondenceAddress = Correspondence.Address,
                                                ConferenceName = Conference.name, ConferenceDate = Conference.date,
                                                ConferenceLocation = Conference.location, PMID = PubMed.ID,
                                                Language = Language.of.Original.Document,
                                                AbbreviatedSource = Abbreviated.Source.Title,
                                                DocumentType = Document.Type, PublicationStage = Publication.Stage,
                                                OpenAccess = Open.Access, Editor = Editors
                                              )


#---------------------------------------------------Web of science-------------------------------------------------------#

WoS_data_selected <- WebSci_data |> mutate(ConferenceLocation = NA_character_, AbbreviatedSource = NA_character_,
    PublicationStage = NA_character_, Source = "WoS", PublicationStage = NA_character_,
    AbbreviatedSource = NA_character_) |> dplyr::select(AllAuthors = `Author Full Names`, AuthorWithID = `Authors`,
    AuthorsID = ORCIDs, ArticleTitle = `Article Title`, PubYear = `Publication Year`, Journal = `Source Title`,
    Volume= Volume, Issue = `Special Issue`, Timescited = `Times Cited, WoS Core`, DOI, Url = `DOI Link`,
    Affiliations = Affiliations, AuthorsAffiliations = Addresses, Abstract = Abstract,
    AuthorKeywords = `Author Keywords`, Index.Keywords = `Research Areas`, FundingOrganization = `Funding Orgs`,
    FundingText = `Funding Text`, References = `Cited References`, CorrespondenceAddress = `Reprint Addresses`,
    Publisher = Publisher, ConferenceName = `Conference Title`, ConferenceDate = `Conference Date`,
    ConferenceLocation, PMID = `Pubmed Id`, Language = Language, AbbreviatedSource, DocumentType = `Document Type`,
    PublicationStage, OpenAccess = `Open Access Designations`, Editor = `Book Editors`, Source
  )

#-----------------------------------------------Dimension----------------------------------------------------------------#


Dimensions_data_selected <- Dimensions_data |> mutate(AuthorsID = NA_character_, FundingText = NA_character_,
    References = NA_character_, CorrespondenceAddress = NA_character_, Publisher = NA_character_,
    ConferenceName = NA_character_, ConferenceDate = NA_character_, ConferenceLocation = NA_character_,
    Language = NA_character_, AbbreviatedSource = NA_character_, DocumentType = NA_character_,
    PublicationStage = NA_character_, DocumentType = NA_character_,
    Source = "Dimensions"  
  ) |> dplyr::select(AllAuthors = Authors, AuthorWithID = `Corresponding Authors`, AuthorsID, ArticleTitle = Title,
    PubYear = PubYear, Journal = `Source title`, Volume = Volume, Issue = Issue, Timescited = `Times cited`,
    DOI = DOI, Url = `Dimensions URL`, Affiliations = `Authors Affiliations`, 
    AuthorsAffiliations = `Authors (Raw Affiliation)`, Abstract = Abstract, AuthorKeywords = `MeSH terms`,
    Index.Keywords = `Fields of Research (ANZSRC 2020)`, FundingOrganization = Funding, FundingText,
    References, CorrespondenceAddress, Publisher, ConferenceName, ConferenceDate, ConferenceLocation,
    PMID = PMID, Language, AbbreviatedSource, DocumentType, PublicationStage, OpenAccess = `Open Access`,
    Source, Editor = `Book editors`
  )



#----------------------------------------------------Pubmed--------------------------------------------------------------#


PubMed_data_selected <- PubMed_data |> mutate(AuthorsID = NA_character_, Volume = NA_character_, Issue = NA_character_,
    Timescited = NA_character_, Url = NA_character_, Affiliations = NA_character_, AuthorsAffiliations = NA_character_,
    Abstract = NA_character_, AuthorKeywords = NA_character_, Index.Keywords = NA_character_,
    FundingOrganization = NA_character_, FundingText = NA_character_, References = NA_character_,
    CorrespondenceAddress = NA_character_, Publisher = NA_character_, ConferenceName = NA_character_,
    ConferenceDate = NA_character_, ConferenceLocation = NA_character_, Language = NA_character_,
    AbbreviatedSource = NA_character_, DocumentType = NA_character_, PublicationStage = NA_character_,
    OpenAccess = NA_character_, Editor = NA_character_, Source = "PubMed"  
  ) |> dplyr::select(AllAuthors = Authors, AuthorWithID = First.Author, AuthorsID, ArticleTitle = Title, 
              PubYear = `Publication.Year`, Journal = `Journal.Book`, Volume, Issue, Timescited, DOI, Url,
              Affiliations, AuthorsAffiliations, Abstract, AuthorKeywords, Index.Keywords, FundingOrganization,
              FundingText, References, CorrespondenceAddress, Publisher, ConferenceName, ConferenceDate,
              ConferenceLocation, PMID = PMID, Language, AbbreviatedSource, DocumentType, PublicationStage,
              OpenAccess, Source,Editor
  )









# Define SCOPUS column structure
scopus_vars <- c(
  "AllAuthors", "AuthorWithID", "AuthorsID", "ArticleTitle", "PubYear", "Journal",
  "Volume", "Issue", "Timescited", "DOI", "Url", "Affiliations", "AuthorsAffiliations",
  "Abstract", "AuthorKeywords", "Index.Keywords", "FundingOrganization", "FundingText",
  "References", "CorrespondenceAddress", "Publisher", "ConferenceName", "ConferenceDate",
  "ConferenceLocation", "PMID", "Language", "AbbreviatedSource", "DocumentType",
  "PublicationStage", "OpenAccess", "Source", "Editor"
)

#----------------------------------------------------Wiley----------------------------------------------------------------#


Wiley_data_selected <- Wiley_data |> dplyr::select(Author, Title, `Publication Year`, `Publication Title`, Volume, Issue,
    DOI, Url, `Abstract Note`, Date, Place, Language, `Journal Abbreviation`,`Publication type`, Rights, Editor, 
    References, `Conference Name`, Publisher) |> mutate(Author.s..ID = NA_character_,Author.full.names = NA_character_,
    Cited.by = NA_integer_, Affiliations = NA_character_, Authors.with.affiliations = NA_character_,
    Author.Keywords = NA_character_, Index.Keywords = NA_character_, Funding.Details = NA_character_,
    Funding.Texts = NA_character_, Correspondence.Address = NA_character_, Conference.date = Date,
    Conference.location = Place, PubMed.ID = NA_character_, Abbreviated.Source.Title = `Journal Abbreviation`,
    Document.Type = `Publication type`, Publication.Stage = NA_character_, Open.Access = Rights,
    Source = "Wiley") |> 
  rename(AllAuthors = Author, AuthorWithID = Author.full.names, AuthorsID = Author.s..ID, ArticleTitle = Title,
    PubYear = `Publication Year`, Journal = `Publication Title`, Timescited = Cited.by, Abstract = `Abstract Note`,
    AuthorsAffiliations = Authors.with.affiliations, AuthorKeywords = Author.Keywords,
    FundingOrganization = Funding.Details, FundingText = Funding.Texts, CorrespondenceAddress = Correspondence.Address,
    ConferenceName = `Conference Name`, ConferenceDate = Conference.date, ConferenceLocation = Conference.location,
    PMID = PubMed.ID, AbbreviatedSource = Abbreviated.Source.Title, DocumentType = Document.Type,
    PublicationStage = Publication.Stage, OpenAccess = Open.Access
  ) |> relocate(AuthorWithID, .after = AllAuthors) |> relocate(AuthorsID, .after = AuthorWithID
  ) |> relocate(Timescited, .after = Issue) |> relocate(Affiliations, AuthorsAffiliations, .after = Url
  ) |> relocate(AuthorKeywords, Index.Keywords, .after = Abstract
  ) |> relocate(FundingOrganization, FundingText, .after = Index.Keywords
  ) |> relocate(CorrespondenceAddress, .after = FundingText
  ) |> relocate(ConferenceDate, ConferenceLocation, .after = ConferenceName
  ) |> relocate(PMID, .after = ConferenceLocation) |> relocate(AbbreviatedSource, .after = PMID
  ) |> relocate(DocumentType, PublicationStage, .after = AbbreviatedSource
  ) |> relocate(OpenAccess, Source, .after = PublicationStage
  ) |> dplyr::select(all_of(scopus_vars))


#-----------------------------------------------CINAHL-------------------------------------------------------------------#

CINAHL_data_selected <- CINAHL_data |> dplyr::select(Author, Title, Publication.Year, Publication.Title, Volume, Issue,
    DOI, Url, Abstract.Note, References, Publisher, Conference.Name, Place,Language, Journal.Abbreviation, Type, 
    Rights, Editor) |> mutate(Author.full.names = NA_character_, Author.s..ID = NA_character_,
    Cited.by = NA_integer_, Affiliations = NA_character_, Authors.with.affiliations = NA_character_,
    Author.Keywords = NA_character_, Index.Keywords = NA_character_, Funding.Details = NA_character_,
    Funding.Texts = NA_character_, Correspondence.Address = NA_character_, Conference.date = NA_character_,
    Conference.location = Place, PubMed.ID = NA_character_, Abbreviated.Source.Title = Journal.Abbreviation,
    Document.Type = Type, Publication.Stage = NA_character_, Open.Access = Rights, Source = "CINAHL"
  ) |> rename(AllAuthors = Author, AuthorWithID = Author.full.names, AuthorsID = Author.s..ID,
    ArticleTitle = Title, PubYear = Publication.Year, Journal = Publication.Title,Timescited = Cited.by,
    Abstract = Abstract.Note, AuthorsAffiliations = Authors.with.affiliations, AuthorKeywords = Author.Keywords,
    FundingOrganization = Funding.Details, FundingText = Funding.Texts,CorrespondenceAddress = Correspondence.Address,
    ConferenceName = Conference.Name, ConferenceDate = Conference.date, ConferenceLocation = Conference.location,
    PMID = PubMed.ID, AbbreviatedSource = Abbreviated.Source.Title, DocumentType = Document.Type,
    PublicationStage = Publication.Stage, OpenAccess = Open.Access
  ) |> relocate(AuthorWithID, .after = AllAuthors) |> relocate(AuthorsID, .after = AuthorWithID
  ) |> relocate(Timescited, .after = Issue) |> relocate(Affiliations, AuthorsAffiliations, .after = Url
  ) |> relocate(AuthorKeywords, Index.Keywords, .after = Abstract
  ) |> relocate(FundingOrganization, FundingText, .after = Index.Keywords
  ) |> relocate(CorrespondenceAddress, .after = FundingText
  ) |> relocate(ConferenceDate, ConferenceLocation, .after = ConferenceName
  ) |> relocate(PMID, .after = ConferenceLocation
  ) |> relocate(AbbreviatedSource, .after = PMID
  ) |> relocate(DocumentType, PublicationStage, .after = AbbreviatedSource
  ) |> relocate(OpenAccess, Source, .after = PublicationStage) |> dplyr::select(all_of(scopus_vars))



#------------------------------------------Merging all the datasets to get one--------------------------------------------#
standardize_types <- function(df) {
  df |> mutate(
    PMID = as.character(PMID),
    Volume = as.character(Volume),
    Issue = as.character(Issue),
    Timescited = as.numeric(Timescited),
    PubYear = as.character(PubYear),
    Url = as.character(Url)
  )
}

###############################################################################
# PRISMA counts
###############################################################################

norm_doi <- function(x) {
  x <- str_to_lower(str_trim(x))
  x <- str_remove(x, "^https?://(dx\\.)?doi\\.org/")
  ifelse(is.na(x) | x == "" | x == "na", NA_character_, x)
}
norm_title <- function(x) {
  # stringi transliteration gives the same result on Mac, Windows and Linux
  x |> stringi::stri_trans_general("Latin-ASCII") |> str_to_lower() |>
    str_remove_all("[^a-z0-9 ]") |> str_squish()
}
# Dedup key: DOI when present, otherwise normalised title + year
dedup_key <- function(df) {
  df |> mutate(.doi = norm_doi(DOI), .ttl = norm_title(ArticleTitle),
               .key = ifelse(!is.na(.doi), paste0("doi:", .doi), paste0("ttl:", .ttl, "|", PubYear)))
}

log_stage <- function(log, stage, n, note = "") bind_rows(log, tibble(stage, n, note))
prisma_log <- tibble(stage = character(), n = integer(), note = character())

# --- the six sources, with the CINAHL / Wiley bug fixed --------------------------
sources <- list(
  Scopus     = standardize_types(Scopus_data_selected),
  PubMed     = standardize_types(PubMed_data_selected),
  WoS        = standardize_types(WoS_data_selected),
  CINAHL     = standardize_types(CINAHL_data_selected),   # was WoS_data_selected
  Wiley      = standardize_types(Wiley_data_selected),    # was WoS_data_selected
  Dimensions = standardize_types(Dimensions_data_selected)
)
# NB: the *_selected objects for CINAHL and Wiley must be built from the RAW
# exports (before any distinct(DOI) call) so that within-database duplicates
# are counted here, not earlier. Remove the distinct(DOI) / distinct(Title)
# lines from the per-database sections of 00_data_processing.R.

for (nm in names(sources)) {
  d <- dedup_key(sources[[nm]])
  prisma_log <- log_stage(prisma_log, paste0("identified_", nm), nrow(d))
  d_u <- distinct(d, .key, .keep_all = TRUE)
  prisma_log <- log_stage(prisma_log, paste0("within_db_duplicates_", nm), nrow(d) - nrow(d_u))
  sources[[nm]] <- d_u |> mutate(across(everything(), as.character), Source = nm)
}
merged <- bind_rows(sources)
prisma_log <- log_stage(prisma_log, "merged_for_screening", nrow(merged))

# Second pass: the same paper can carry different DOIs in different databases
# (for example 10.1363/3509109 in Scopus and 10.1363/ifpp.35.091.09 in
# PubMed), or a DOI in one database and none in another. Records are therefore
# also linked when their normalised title (6 or more words, to avoid generic
# titles such as "Editorial") and publication year are identical. Linked
# records form one group, and the group is the deduplication key.
merged <- merged |>
  mutate(.ty = paste0(.ttl, "|", PubYear),
         .long = str_count(coalesce(.ttl, ""), "\\S+") >= 6)
links <- merged |> filter(.long) |> distinct(.key, .ty)
g <- igraph::graph_from_data_frame(
  data.frame(from = paste0("k:", links$.key), to = paste0("t:", links$.ty)), directed = FALSE)
comp <- igraph::components(g)$membership
key_group <- tibble(.key = sub("^k:", "", names(comp)), .grp = comp) |>
  filter(str_starts(names(comp), "k:"))
n_keys_before <- n_distinct(merged$.key)
merged <- merged |>
  left_join(key_group, by = ".key") |>
  mutate(.key = ifelse(is.na(.grp), .key, paste0("grp:", .grp))) |>
  select(-.grp)
message("Title + year linking merged ", n_keys_before - n_distinct(merged$.key),
        " additional duplicate keys")

# --- across databases: keep one record per key, Scopus first ---------------------
priority <- c("Scopus", "WoS", "Dimensions", "PubMed", "Wiley", "CINAHL")
# The kept copy is the one with author affiliations (needed for the country
# analyses), then the one with an abstract, then by database priority. If the
# kept copy has no abstract, the abstract of another copy is used.
unique_recs <- merged |>
  mutate(.p = match(Source, priority),
         .has_abs = !is.na(Abstract) & Abstract != "",
         .has_aff = !is.na(AuthorsAffiliations) & AuthorsAffiliations != "") |>
  arrange(.key, desc(.has_aff), desc(.has_abs), .p) |>
  group_by(.key) |>
  mutate(found_in = paste(sort(unique(Source)), collapse = ";"),
         .abs_any = first(Abstract[.has_abs]),
         Abstract = ifelse(.has_abs, Abstract, .abs_any)) |>
  slice(1) |> ungroup() |> select(-.abs_any)
prisma_log <- log_stage(prisma_log, "across_db_duplicates", nrow(merged) - nrow(unique_recs))
prisma_log <- log_stage(prisma_log, "unique_records_screened", nrow(unique_recs))

# --- screening, each rule counted separately and in order ------------------------
rx_sr  <- regex("systematic review|meta[- ]analysis", ignore_case = TRUE)
rx_dhs <- regex("Demographic and Health Survey|\\bDHS\\b", ignore_case = TRUE)
step <- function(df, keep, label) {
  out <- df[keep %in% TRUE, , drop = FALSE]
  prisma_log <<- log_stage(prisma_log, paste0("excluded_", label), nrow(df) - nrow(out))
  out
}
# (a) fill missing abstracts from the hand-retrieved file before screening
abs_file <- file.path(data_dir, abs_name)
if (!is.na(abs_name)) {
  extra <- read_excel(abs_file) |> mutate(across(everything(), as.character))
  # match hand-retrieved abstracts by DOI first, then by title + year
  extra <- dedup_key(extra) |> filter(!is.na(Abstract), Abstract != "") |>
    mutate(.ty = paste0(.ttl, "|", PubYear))
  by_doi <- extra |> filter(!is.na(.doi)) |> distinct(.doi, .keep_all = TRUE) |>
    select(.doi, fill_doi = Abstract)
  by_ty  <- extra |> filter(.ttl != "") |> distinct(.ty, .keep_all = TRUE) |>
    select(.ty, fill_ty = Abstract)
  n_missing_before <- sum(is.na(unique_recs$Abstract) | unique_recs$Abstract == "")
  unique_recs <- unique_recs |>
    left_join(by_doi, by = ".doi") |> left_join(by_ty, by = ".ty") |>
    mutate(Abstract = ifelse(is.na(Abstract) | Abstract == "", coalesce(fill_doi, fill_ty), Abstract)) |>
    select(-fill_doi, -fill_ty)
  n_missing_after <- sum(is.na(unique_recs$Abstract) | unique_recs$Abstract == "")
  prisma_log <- log_stage(prisma_log, "abstracts_filled_by_hand", n_missing_before - n_missing_after)
} else {
  message("Hand-retrieved abstract file not found in data_dir; no abstracts filled.")
}
s1 <- step(unique_recs, !(str_detect(unique_recs$ArticleTitle, rx_sr) |
                            str_detect(coalesce(unique_recs$Abstract, ""), rx_sr)), "systematic_reviews")
s2 <- step(s1, !is.na(s1$Abstract) & s1$Abstract != "", "no_abstract")
s3 <- step(s2, str_detect(paste(s2$ArticleTitle, s2$Abstract), rx_dhs), "dhs_not_mentioned")
s4 <- step(s3, !str_detect(str_to_lower(s3$Abstract), "department of homeland security"), "homeland_security")
s5 <- step(s4, !str_to_lower(coalesce(s4$DocumentType, "")) %in%
             c("retracted", "erratum", "editorial", "book", "book chapter", "other", "note", "letter"),
           "doc_type_errata_editorials_books")
s6 <- step(s5, s5$DOI != "10.1186/s12916-025-04062-6" | is.na(s5$DOI), "manual_no_dhs_use")
prisma_log <- log_stage(prisma_log, "included", nrow(s6))

write_csv(prisma_log, file.path(out_dir, "prisma_stage_log.csv"))
write_csv(wos_files_log, file.path(out_dir, "wos_files_read.csv"))
writeLines(as.character(c(fallback_notes, if (length(missing_wos)) paste("WoS files missing:", paste(missing_wos, collapse = "; ")))),
           file.path(out_dir, "input_notes.txt"))
s6 <- mutate(s6, across(where(is.character), fix_utf8))
write_csv(select(s6, -starts_with(".")), file.path(out_dir, "DHS_Final_Data_rebuild.csv"))
write_csv(count(s6, Source, name = "n"), file.path(out_dir, "included_by_source.csv"))
message("Wrote prisma_stage_log.csv, DHS_Final_Data_rebuild.csv and included_by_source.csv to ", normalizePath(out_dir))
print(prisma_log, n = Inf)
# Note: "\\bDHS\\b" (word boundary) replaces the original "DHS", which also
# matched strings such as "ADHS". Report whichever rule is finally used.
# Book chapters and notes are listed explicitly because the original filter
# ("book") did not remove "Book chapter" records (75 remain in the current file).

###############################################################################
# PRISMA 2020 flow diagram (Figure 1), drawn from the stage log
###############################################################################
L <- setNames(prisma_log$n, prisma_log$stage)
dbs <- c(Scopus = "Scopus", PubMed = "PubMed", WoS = "Web of Science", CINAHL = "CINAHL",
         Wiley = "Wiley", Dimensions = "Dimensions")
fmt <- function(n) format(n, big.mark = ",", scientific = FALSE, trim = TRUE)
n_ident  <- sum(L[paste0("identified_", names(dbs))])
n_within <- sum(L[paste0("within_db_duplicates_", names(dbs))])
excl <- c(excluded_systematic_reviews = "Systematic reviews or meta-analyses",
          excluded_no_abstract = "No abstract available",
          excluded_dhs_not_mentioned = "DHS not named in title or abstract",
          excluded_homeland_security = "DHS = Department of Homeland Security",
          excluded_doc_type_errata_editorials_books = "Errata, editorials, books, notes",
          excluded_manual_no_dhs_use = "Named but did not use DHS data")
n_excl <- sum(L[names(excl)])
yr <- suppressWarnings(as.integer(s6$PubYear))
stopifnot(n_ident - n_within == L[["merged_for_screening"]],
          L[["merged_for_screening"]] - L[["across_db_duplicates"]] == L[["unique_records_screened"]],
          L[["unique_records_screened"]] - n_excl == L[["included"]])

txt_ident <- paste0("Records identified from databases\n(n = ", fmt(n_ident), ")\n",
                    paste0("   ", dbs, " (n = ", fmt(L[paste0("identified_", names(dbs))]), ")", collapse = "\n"))
txt_removed <- paste0("Records removed before screening\nDuplicates within databases (n = ", fmt(n_within), ")\n",
                      paste0("   ", dbs, " (n = ", fmt(L[paste0("within_db_duplicates_", names(dbs))]), ")", collapse = "\n"),
                      "\nDuplicates across databases (n = ", fmt(L[["across_db_duplicates"]]), ")")
txt_screen <- paste0("Records screened\n(n = ", fmt(L[["unique_records_screened"]]), ")\n",
                     "Missing abstracts retrieved by hand\nbefore screening (n = ", fmt(L[["abstracts_filled_by_hand"]]), ")")
txt_excl <- paste0("Records excluded (n = ", fmt(n_excl), ")\n",
                   paste0("   ", excl, " (n = ", fmt(L[names(excl)]), ")", collapse = "\n"))
txt_incl <- paste0("Records included in the analysis\n(n = ", fmt(L[["included"]]), ")\n",
                   "   Published 1984 to 2024 (n = ", fmt(sum(yr <= 2024, na.rm = TRUE)), ")\n",
                   "   Published 2025, sensitivity only (n = ", fmt(sum(yr == 2025, na.rm = TRUE)), ")")

# Layout in millimetres on a 250 mm wide page (x runs 0 to 100, so 1 x unit = 2.5 mm)
lh <- 4.7   # height of one text line, mm
nl <- function(x) length(strsplit(x, "\n")[[1]])
h  <- function(x) nl(x) * lh + 6
top1 <- 0
h1 <- max(h(txt_ident), h(txt_removed))
top2 <- top1 - h1 - 14
h2 <- max(h(txt_screen), h(txt_excl))
top3 <- top2 - h2 - 14
h3 <- h(txt_incl)
boxes <- tibble(
  x0 = c(7, 55, 7, 55, 7), x1 = c(47, 98, 47, 98, 47),
  y1 = c(top1, top1, top2, top2, top3),
  y0 = c(top1 - h1, top1 - h1, top2 - h(txt_screen), top2 - h(txt_excl), top3 - h3),
  label = c(txt_ident, txt_removed, txt_screen, txt_excl, txt_incl))
arrows <- tibble(x    = c(47, 27, 47, 27),
                 y    = c(top1 - h1 / 2, top1 - h1, top2 - h(txt_screen) / 2, top2 - h(txt_screen)),
                 xend = c(55, 27, 55, 27),
                 yend = c(top1 - h1 / 2, top2, top2 - h(txt_screen) / 2, top3))
bands <- tibble(y1 = c(top1 + 2, top2 + 2, top3 + 2), y0 = c(top1 - h1 - 2, top2 - h2 - 2, top3 - h3 - 2),
                lab = c("Identification", "Screening", "Included"))
ymin_plot <- top3 - h3 - 5
p_prisma <- ggplot() +
  geom_rect(data = bands, aes(xmin = 0.5, xmax = 4.5, ymin = y0, ymax = y1), fill = "#DCE6F1") +
  geom_text(data = bands, aes(x = 2.5, y = (y0 + y1) / 2, label = lab), angle = 90,
            fontface = "bold", colour = "#1F4E79", size = 4) +
  geom_rect(data = boxes, aes(xmin = x0, xmax = x1, ymin = y0, ymax = y1),
            fill = "white", colour = "#1F4E79", linewidth = 0.6) +
  geom_text(data = boxes, aes(x = x0 + 1.5, y = y1 - 3, label = label),
            hjust = 0, vjust = 1, size = 3.4, lineheight = 1.05) +
  geom_segment(data = arrows, aes(x = x, y = y, xend = xend, yend = yend),
               arrow = arrow(length = unit(2.5, "mm"), type = "closed"), colour = "#1F4E79") +
  coord_cartesian(xlim = c(0, 100), ylim = c(ymin_plot, 4), expand = FALSE) + theme_void() +
  theme(plot.margin = margin(0, 0, 0, 0))
fig_h <- 4 - ymin_plot   # mm, so one y unit is one millimetre
ggsave(file.path(out_dir, "PRISMA_flow.pdf"), p_prisma, width = 250, height = fig_h, units = "mm")
ggsave(file.path(out_dir, "PRISMA_flow.png"), p_prisma, width = 250, height = fig_h, units = "mm", dpi = 300, bg = "white")
message("Wrote PRISMA_flow.pdf and PRISMA_flow.png")
