#' Test cross-society melody preference hypotheses.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#'   - data/public/meta/national_indicators.csv
#' Outputs:
#'   - results/06_universality/13_small_intervals_*
#'   - results/06_universality/14_high_low_melody_*
#'   - results/06_universality/15_ascending_descending_*
#'   - figures/06_universality/
#'   - source_data/Fig_4c.csv, source_data/Fig_4d.csv (rebuilt from all
#'     hypothesis summaries by compile_universality_tables())

source('analysis/util/setup.R')
source('analysis/06_universality/_regions.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
PREDICTORS_PATH <- 'data/public/meta/national_indicators.csv'
RESULTS_DIR <- 'results/06_universality'
FIGURE_DIR <- '06_universality'


########################################################
# DATA
########################################################
melody <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(type == 'melody') %>%
    add_relation(
        'melody',
        x_col = 'stim1',
        y_col = 'stim2',
        out_col = 'interval'
    )


########################################################
# CATEGORY TESTS
########################################################
melody %>%
    mutate(category = case_when(
        abs(interval) > UNIVERSALITY_REGIONS$melody$minimum_interval &
            abs(interval) <=
                UNIVERSALITY_REGIONS$melody$small_interval_max ~ 'small',
        abs(interval) >
            UNIVERSALITY_REGIONS$melody$small_interval_max ~ 'large'
    )) %>%
    run_category_test(
        c1 = 'small',
        c2 = 'large',
        label = 'small vs. large melodic intervals',
        hypothesis_id = '13_small_intervals',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )

melody %>%
    mutate(category = case_when(
        interval > 0 ~ 'ascending',
        interval < 0 ~ 'descending'
    )) %>%
    run_category_test(
        c1 = 'ascending',
        c2 = 'descending',
        label = 'ascending vs. descending melodies',
        hypothesis_id = '15_ascending_descending',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )

melody %>%
    mutate(category = case_when(
        stim1 >= UNIVERSALITY_REGIONS$melody$pitch_split &
            stim2 >= UNIVERSALITY_REGIONS$melody$pitch_split ~ 'high',
        stim1 <= UNIVERSALITY_REGIONS$melody$pitch_split &
            stim2 <= UNIVERSALITY_REGIONS$melody$pitch_split ~ 'low'
    )) %>%
    run_category_test(
        c1 = 'high',
        c2 = 'low',
        label = 'high vs. low melodies',
        hypothesis_id = '14_high_low_melody',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )
