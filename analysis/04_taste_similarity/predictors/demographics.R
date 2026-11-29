#' Country-pair similarity in education and globalisation (Fig. 3c).
#'
#' For each indicator, similarity between two countries is the absolute
#' difference along that single dimension after z-scaling. Each indicator
#' yields its own similarity matrix and MDS table.
#'
#' Inputs:
#' - `data/public/meta/national_indicators.csv`
#' - `data/public/meta/region.csv`
#'
#' Outputs:
#' - Similarity matrices in `data/public/meta/country_pairs/`
#' - Diagnostics in `results/04_taste_similarity/other_factor_diagnostics.csv`

source('analysis/util/setup.R')

########################################################
# SETUP
########################################################
DEMOGRAPHIC_PATH <- 'data/public/meta/national_indicators.csv'
REGION_PATH <- 'data/public/meta/region.csv'
OTHER_DIR <- 'data/public/meta/country_pairs'
RESULTS_DIR <- 'results/04_taste_similarity'
FIGURE_DIR <- '04_taste_similarity/mds'
DIAGNOSTICS_PATH <- file.path(RESULTS_DIR, 'other_factor_diagnostics.csv')

region_meta <- load_region_meta(REGION_PATH)
demographic_data <- load_demographic(DEMOGRAPHIC_PATH) %>%
    select(iso2, all_of(DEMOGRAPHIC_PREDICTORS)) %>%
    filter(iso2 %in% region_meta$iso2) %>%
    mutate(
        across(
            all_of(DEMOGRAPHIC_PREDICTORS),
            ~ as.numeric(scale(.x))
        )
    )


########################################################
# COMPUTE PAIRWISE SIMILARITY
########################################################
for (v in DEMOGRAPHIC_PREDICTORS) {
    message(sprintf('Computing %s similarity', v))
    var_data <- demographic_data %>%
        select(iso2, value = all_of(v)) %>%
        filter(is.finite(value))
    var_dist <- expand_grid(
        country1 = var_data$iso2,
        country2 = var_data$iso2
    ) %>%
        left_join(var_data, by = c('country1' = 'iso2')) %>%
        left_join(var_data, by = c('country2' = 'iso2'),
                  suffix = c('1', '2')) %>%
        transmute(country1, country2, dist = abs(value1 - value2))

    run_similarity_pipeline(
        var_dist,
        label = v,
        save_dist_to_mean = FALSE,
        output_dir = OTHER_DIR,
        save_mds_table = FALSE,
        region_path = REGION_PATH,
        diagnostics_path = DIAGNOSTICS_PATH,
        figure_dir = FIGURE_DIR,
        save_mds_plot = FALSE,
        method = sprintf('Absolute difference in standardised %s', v),
        reference_countries = region_meta$iso2
    )
}
