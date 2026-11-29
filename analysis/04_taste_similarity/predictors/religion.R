#' Religious similarity between countries.
#'
#' Source: PSW2024 weighted religious distance (reldist_weighted), latest year
#' per country pair. Duplicate observations in the latest year are averaged.
#'
#' Inputs:
#' - `data/demographic/religion/religious_distance_PSW2024.dta`
#' - `data/public/meta/region.csv`
#'
#' Outputs:
#' - Religious similarity matrix in
#'   `data/public/meta/country_pairs/` (shared)
#' - Diagnostics in `results/04_taste_similarity/other_factor_diagnostics.csv`

source('analysis/util/setup.R')
suppressPackageStartupMessages(library(haven))

########################################################
# SETUP
########################################################
RELIGION_PATH <- 'data/demographic/religion/religious_distance_PSW2024.dta'
REGION_PATH <- 'data/public/meta/region.csv'
OTHER_DIR <- 'data/public/meta/country_pairs'
RESULTS_DIR <- 'results/04_taste_similarity'
FIGURE_DIR <- '04_taste_similarity/mds'
DIAGNOSTICS_PATH <- file.path(RESULTS_DIR, 'other_factor_diagnostics.csv')

region_meta <- load_region_meta(REGION_PATH)

########################################################
# PREPARE RELIGIOUS DISTANCES
########################################################
rel <- read_dta(RELIGION_PATH) %>%
    as_tibble() %>%
    mutate(
        country1 = countrycode::countrycode(countrycode_1, 'iso3c', 'iso2c'),
        country2 = countrycode::countrycode(countrycode_2, 'iso3c', 'iso2c')
    ) %>%
    filter(country1 %in% region_meta$iso2,
           country2 %in% region_meta$iso2) %>%
    group_by(country1, country2) %>%
    filter(year == max(year)) %>%
    summarise(dist = mean(reldist_weighted, na.rm = TRUE), .groups = 'drop')

run_similarity_pipeline(
    rel,
    label = 'rel',
    output_dir = OTHER_DIR,
    save_mds_table = FALSE,
    save_dist_to_mean = FALSE,
    region_path = REGION_PATH,
    diagnostics_path = DIAGNOSTICS_PATH,
    figure_dir = FIGURE_DIR,
    save_mds_plot = FALSE,
    method = 'PSW2024 latest-year weighted religious distance',
    reference_countries = region_meta$iso2
)
