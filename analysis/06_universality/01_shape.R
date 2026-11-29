#' Test cross-society shape-preference hypotheses.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#'   - data/public/meta/national_indicators.csv
#' Outputs:
#'   - results/06_universality/01_square_*
#'   - results/06_universality/02_golden_ratio_*
#'   - results/06_universality/03_landscape_portrait_*
#'   - results/06_universality/04_large_small_*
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
shape <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(type == 'shape') %>%
    add_relation(
        'shape',
        x_col = 'stim1',
        y_col = 'stim2',
        out_col = 'log_ratio'
    ) %>%
    mutate(abs_log_ratio = abs(log_ratio))


########################################################
# PEAK TESTS
########################################################
run_neighbour_test(
    shape,
    coord_col = 'log_ratio',
    target_r = UNIVERSALITY_REGIONS$shape$square_target,
    tol = UNIVERSALITY_REGIONS$shape$square_tolerance,
    direction = 'peak',
    label = 'Symmetric Shapes',
    hypothesis_id = '01_square',
    predictors_path = PREDICTORS_PATH,
    results_dir = RESULTS_DIR,
    figure_dir = FIGURE_DIR,
    y_label = 'Liking at r = 1 - mean(flanks) (Z-score)',
    print_transform = exp,
    print_unit = ' (ratio)'
)

run_neighbour_test(
    shape,
    coord_col = 'abs_log_ratio',
    target_r = UNIVERSALITY_REGIONS$shape$golden_target,
    tol = UNIVERSALITY_REGIONS$shape$golden_tolerance,
    direction = 'peak',
    label = 'Golden Ratio',
    hypothesis_id = '02_golden_ratio',
    predictors_path = PREDICTORS_PATH,
    results_dir = RESULTS_DIR,
    figure_dir = FIGURE_DIR,
    y_label = 'Liking at golden ratio - mean(flanks) (Z-score)',
    print_transform = exp,
    print_unit = ' (ratio)'
)


########################################################
# CATEGORY TESTS
########################################################
shape %>%
    mutate(category = case_when(
        stim1 > stim2 ~ 'Wide',
        stim1 < stim2 ~ 'Long'
    )) %>%
    run_category_test(
        c1 = 'Wide',
        c2 = 'Long',
        label = 'Wide vs. Long Orientation',
        hypothesis_id = '03_landscape_portrait',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )

shape %>%
    mutate(category = case_when(
        (stim1 + stim2) > UNIVERSALITY_REGIONS$shape$size_split ~ 'Large',
        (stim1 + stim2) < UNIVERSALITY_REGIONS$shape$size_split ~ 'Small'
    )) %>%
    run_category_test(
        c1 = 'Large',
        c2 = 'Small',
        label = 'Large vs. Small Shapes',
        hypothesis_id = '04_large_small',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )
