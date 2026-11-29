#' Test cross-society two-note chord preference hypotheses.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#'   - data/public/meta/national_indicators.csv
#' Outputs:
#'   - results/06_universality/11_consonance_*
#'   - results/06_universality/12_equal_temperament_*
#'   - figures/06_universality/
#'   - source_data/Fig_4c.csv, source_data/Fig_4d.csv (rebuilt from all
#'     hypothesis summaries by compile_universality_tables())
#'   - source_data/Fig_5a.csv (consonance bars, panel a of the H11 figure)

source('analysis/util/setup.R')
source('analysis/06_universality/_regions.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
PREDICTORS_PATH <- 'data/public/meta/national_indicators.csv'
RESULTS_DIR <- 'results/06_universality'
FIGURE_DIR <- '06_universality'


########################################################
# DATA
########################################################
chord <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(type == 'chord') %>%
    add_relation(
        'chord',
        x_col = 'stim1',
        y_col = 'stim2',
        out_col = 'interval'
    )


########################################################
# CATEGORY TESTS
########################################################
tol <- UNIVERSALITY_REGIONS$chord$interval_tolerance
consonance_interval <- UNIVERSALITY_REGIONS$chord$consonant
dissonance_interval <- UNIVERSALITY_REGIONS$chord$dissonant

chord %>%
    mutate(category = case_when(
        sapply(
            interval,
            function(i) any(abs(i - consonance_interval) <= tol)
        ) ~ 'Consonance',
        sapply(
            interval,
            function(i) any(abs(i - dissonance_interval) <= tol)
        ) ~ 'Dissonance'
    )) %>%
    run_category_test(
        c1 = 'Consonance',
        c2 = 'Dissonance',
        label = 'Consonance vs. Dissonance',
        hypothesis_id = '11_consonance',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )

chord %>%
    mutate(category = case_when(
        sapply(interval, function(x) {
            any(abs(x - UNIVERSALITY_REGIONS$chord$equal_temperament) <= tol)
        }) ~ '12-Tone',
        TRUE ~ 'Non 12-Tone'
    )) %>%
    run_category_test(
        c1 = '12-Tone',
        c2 = 'Non 12-Tone',
        label = '12-Tone vs. Non 12-Tone',
        hypothesis_id = '12_equal_temperament',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )