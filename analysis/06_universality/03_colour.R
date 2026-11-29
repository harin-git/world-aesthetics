#' Test cross-society colour-pair preference hypotheses.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#'   - data/public/meta/national_indicators.csv
#' Outputs:
#'   - results/06_universality/08_colour_contrast_*
#'   - results/06_universality/09_blue_*
#'   - results/06_universality/10_mud_colour_*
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
colour <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(type == 'colour') %>%
    add_relation(
        'colour',
        x_col = 'stim1',
        y_col = 'stim2',
        out_col = 'hue_dist'
    )


########################################################
# CATEGORY TESTS
########################################################
colour %>%
    mutate(category = if_else(
        hue_dist <= UNIVERSALITY_REGIONS$colour$contrast_split,
        'Less',
        'More'
    )) %>%
    run_category_test(
        c1 = 'Less',
        c2 = 'More',
        label = 'Less vs. More Contrasting Combinations',
        hypothesis_id = '08_colour_contrast',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )

colour %>%
    mutate(category = case_when(
        stim1 > UNIVERSALITY_REGIONS$colour$blue[1] &
            stim1 < UNIVERSALITY_REGIONS$colour$blue[2] ~ 'Blue',
        stim2 > UNIVERSALITY_REGIONS$colour$blue[1] &
            stim2 < UNIVERSALITY_REGIONS$colour$blue[2] ~ 'Blue',
        TRUE                      ~ 'Not Blue'
    )) %>%
    run_category_test(
        c1 = 'Blue',
        c2 = 'Not Blue',
        label = 'Like Blue',
        hypothesis_id = '09_blue',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )

colour %>%
    mutate(category = case_when(
        stim1 > UNIVERSALITY_REGIONS$colour$mud[1] &
            stim1 < UNIVERSALITY_REGIONS$colour$mud[2] ~ 'Mud colour',
        stim2 > UNIVERSALITY_REGIONS$colour$mud[1] &
            stim2 < UNIVERSALITY_REGIONS$colour$mud[2] ~ 'Mud colour',
        TRUE                     ~ 'Not Mud colour'
    )) %>%
    run_category_test(
        c1 = 'Not Mud colour',
        c2 = 'Mud colour',
        label = 'Dislike Mud colour',
        hypothesis_id = '10_mud_colour',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR
    )
