#' Geographic similarity between countries.
#'
#' Source: PSW2024 average bilateral distance (avg_distance_norm).
#'
#' Inputs:
#' - `data/demographic/geography/geodist_PSW24.dta`
#' - `data/public/meta/region.csv`
#'
#' Outputs:
#' - Geographic similarity matrix in
#'   `data/public/meta/country_pairs/` (shared)
#' - Diagnostics in `results/04_taste_similarity/other_factor_diagnostics.csv`

source('analysis/util/setup.R')
suppressPackageStartupMessages(library(haven))

########################################################
# SETUP
########################################################
GEOGRAPHY_PATH <- 'data/demographic/geography/geodist_PSW24.dta'
REGION_PATH <- 'data/public/meta/region.csv'
OTHER_DIR <- 'data/public/meta/country_pairs'
RESULTS_DIR <- 'results/04_taste_similarity'
FIGURE_DIR <- '04_taste_similarity/mds'
DIAGNOSTICS_PATH <- file.path(RESULTS_DIR, 'other_factor_diagnostics.csv')

region_meta <- load_region_meta(REGION_PATH)

########################################################
# PREPARE GEOGRAPHIC DISTANCES
########################################################
geo <- read_dta(GEOGRAPHY_PATH) %>%
    as_tibble() %>%
    mutate(
        country1 = countrycode::countrycode(
            countrycode_1,
            'iso3c',
            'iso2c'
        ),
        country2 = countrycode::countrycode(
            countrycode_2,
            'iso3c',
            'iso2c'
        )
    ) %>%
    select(country1, country2, dist = avg_distance_norm) %>%
    filter(country1 %in% region_meta$iso2 & country2 %in% region_meta$iso2)

run_similarity_pipeline(
    geo,
    label = 'geo',
    output_dir = OTHER_DIR,
    save_mds_table = FALSE,
    save_dist_to_mean = FALSE,
    region_path = REGION_PATH,
    diagnostics_path = DIAGNOSTICS_PATH,
    figure_dir = FIGURE_DIR,
    save_mds_plot = FALSE,
    method = 'PSW2024 average bilateral geographic distance',
    reference_countries = region_meta$iso2
)
