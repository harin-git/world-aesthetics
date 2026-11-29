#' Linguistic similarity between countries.
#'
#' Source: PSW2024 weighted tree linguistic distance (lingdist_tree_weighted).
#'
#' Inputs:
#' - `data/demographic/language/linguistic_distance_PSW2024.csv`
#' - `data/public/meta/region.csv`
#'
#' Outputs:
#' - Linguistic similarity matrix in
#'   `data/public/meta/country_pairs/` (shared)
#' - Diagnostics in `results/04_taste_similarity/other_factor_diagnostics.csv`

source('analysis/util/setup.R')

########################################################
# SETUP
########################################################
LANGUAGE_PATH <- 'data/demographic/language/linguistic_distance_PSW2024.csv'
REGION_PATH <- 'data/public/meta/region.csv'
OTHER_DIR <- 'data/public/meta/country_pairs'
RESULTS_DIR <- 'results/04_taste_similarity'
FIGURE_DIR <- '04_taste_similarity/mds'
DIAGNOSTICS_PATH <- file.path(RESULTS_DIR, 'other_factor_diagnostics.csv')

region_meta <- load_region_meta(REGION_PATH)

########################################################
# PREPARE LINGUISTIC DISTANCES
########################################################
lang <- read_csv(
    LANGUAGE_PATH,
    show_col_types = FALSE
) %>%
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
    select(country1, country2, dist = lingdist_tree_weighted) %>%
    filter(country1 %in% region_meta$iso2 & country2 %in% region_meta$iso2)

run_similarity_pipeline(
    lang,
    label = 'lang',
    output_dir = OTHER_DIR,
    save_mds_table = FALSE,
    save_dist_to_mean = FALSE,
    region_path = REGION_PATH,
    diagnostics_path = DIAGNOSTICS_PATH,
    figure_dir = FIGURE_DIR,
    save_mds_plot = FALSE,
    method = 'PSW2024 weighted linguistic-tree distance',
    reference_countries = region_meta$iso2
)
