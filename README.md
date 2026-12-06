# Scientific leadership in DHS-based research

Code, reference data and outputs for:

> Omondi E, Kariuki SM, Ouedraogo S, Odhiambo R, Najjemba L, Osuka D, Wekesa E, Kitsao-Wekulo P, Iddi S, Kiragga A, Kyobutungi C. Mapping inequality in scientific leadership: a temporal analysis of Demographic and Health Survey-based research. *Health Policy Open* (under review).

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.24907041.svg)](https://doi.org/10.5281/zenodo.24907041)

To cite this code and its outputs, use the archived release: https://doi.org/10.5281/zenodo.24907041

The study analyses 10,620 peer-reviewed papers published from 1984 to 2024 that used data from the Demographic and Health Surveys (DHS) Program. It asks whose data are used, who leads the analysis and whether leadership affects what is studied.

## Contents

```
scripts/
  prisma_rebuild.R          deduplication and screening of the database exports; PRISMA counts
  hpo_topics.py             eight-topic LDA model of titles and abstracts
  hpo_revision_analysis.R   all models, tables, figures and the numbers quoted in the paper
data/
  dhs_surveys.csv           DHS, AIS and MIS surveys listed by the DHS Program API (377 surveys, 87 countries)
  Country_class.xlsx        World Bank income classification used in the analysis
prisma_rebuild_outputs/
  prisma_stage_log.csv      every count in the PRISMA flow diagram
  included_by_source.csv    included records by source database
outputs/
  tables/                   CSV tables behind the manuscript and supplementary tables
  figures/                  figures (PDF and PNG)
  numbers.tsv               every number quoted in the manuscript
  topics.csv                topic proportions for each paper
  topic_terms.csv           highest-weight terms of each topic
```

Main files behind the manuscript:

| Manuscript | File in `outputs/` |
|---|---|
| Tables 1 to 3 (zero-inflated negative binomial models) | `tables/T1_T3_zinb.csv` |
| Tables 4 to 7 (Bayesian models of local leadership) | `tables/T4_T7_bayesian_leadership.csv` |
| Table 8 (concentration of leadership) | `tables/T11_concentration.csv`, `tables/S15_top_locally_led_countries_by_period.csv` |
| Table 9 (distance to lead) | `tables/T8_distance_lmm.csv`, `tables/S11_distance_by_period.csv` |
| Table 10 (topics and leadership) | `tables/T14_topic_shares.csv`, `tables/T15_topic_or_lmic_first_author.csv` |
| Spatial clustering | `tables/T9_moran_lls.csv`, `tables/T10_lisa_clusters.csv` |
| Productivity panel (2,557 country-years) | `tables/S6_productivity_panel.csv` |
| Leadership panel (999 country-years) | `tables/S7_leadership_panel.csv` |

## How to reproduce

Run everything from the repository root.

1. Place the raw database exports (PubMed, Scopus, Web of Science, CINAHL, Wiley Online Library and Dimensions) in `raw_exports/`, or set the environment variable `DHS_RAW_DIR` to their folder. Then run `Rscript scripts/prisma_rebuild.R`. This writes the corrected corpus to `prisma_rebuild_outputs/DHS_Final_Data_rebuild.csv` and the PRISMA counts.
2. `python3 scripts/hpo_topics.py prisma_rebuild_outputs/DHS_Final_Data_rebuild.csv outputs` (needs pandas and scikit-learn).
3. `Rscript scripts/hpo_revision_analysis.R` (about 15 minutes). This writes all tables, figures and `outputs/numbers.tsv`.

R packages: dplyr, tidyr, stringr, purrr, readr, ggplot2, scales, readxl, countrycode, glmmTMB, lme4, rstanarm, loo, sf, rnaturalearthdata, spdep, spatialreg, patchwork. Run `prisma_rebuild.R` in a UTF-8 locale so that the counts match the paper.

## Data availability

The bibliographic records come from licensed databases and are not redistributed here; they are available from the authors on request, subject to the providers' terms. For this reason the raw exports and the corrected corpus file are excluded by `.gitignore`. The outputs in this repository are aggregated, apart from `topics.csv`, which gives the year, the start of the title and the topic proportions of each paper. DHS datasets are available to registered users from the DHS Program (https://dhsprogram.com), and the survey list was obtained from the DHS Program API (https://api.dhsprogram.com).

## Related publications

- Omondi E, Kariuki SM, Ouedraogo S, et al. Trends in demographic and health survey publications based on a bibliometric analysis. *Global Health Action* 2026;19(1):2680363. https://doi.org/10.1080/16549716.2026.2680363
- Omondi E, Wekesa E, Kariuki SM, et al. Citation and policy influence of research using demographic and health survey data: a bibliometric analysis. *Health Research Policy and Systems* 2026;24(1):61. https://doi.org/10.1186/s12961-026-01487-0

## Contact

Evans Omondi, African Population and Health Research Center: eomondi@aphrc.org
