#' Report Tsimane effect sizes and equivalence for four manuscript contrasts.
#'
#' Method: Pool classified trials within each category, standardize the
#' contrast by the pooled within-category trial SD, and test equivalence
#' within +/-0.2 standardized units using participant-cluster bootstrap.
#' The primary trial-weighted bootstrap result is retained for comparison.
#' Inputs: data/public/ratings/online_tsimane_ratings.csv; H1, H5, H9, H10 primary tables.
#' Output: results/07_global_integration/tsimane_reporting.csv

source('analysis/util/setup.R')
source('analysis/06_universality/_regions.R')
source('analysis/07_global_integration/_tsimane_reporting_helpers.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
RESULTS_DIR <- 'results/07_global_integration'
PRIMARY_DIR <- 'results/06_universality'
MARGIN_D <- 0.2
N_BOOT <- 10000L
SEED <- 20260707L

raw <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(iso2 == 'Tsimane', !is.na(participant_id),
           is.finite(z_answer))

shape <- raw %>%
    filter(type == 'shape') %>%
    add_relation('shape', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'log_ratio')
square <- classify_trials(
    shape, 'log_ratio',
    make_windows(UNIVERSALITY_REGIONS$shape$square_target,
                 UNIVERSALITY_REGIONS$shape$square_tolerance)
)

straight <- UNIVERSALITY_REGIONS$curvature$straight
curved <- raw %>%
    filter(type == 'curvature') %>%
    mutate(category = if_else(
        stim1 > straight[1] & stim1 < straight[2] &
            stim2 > straight[1] & stim2 < straight[2],
        'Straight', 'Curve'
    ))

colour <- raw %>% filter(type == 'colour')
colour_pair_categories <- function(band, target, complement) {
    colour %>%
        mutate(category = if_else(
            (stim1 > band[1] & stim1 < band[2]) |
                (stim2 > band[1] & stim2 < band[2]),
            target, complement
        ))
}
blue <- colour_pair_categories(
    UNIVERSALITY_REGIONS$colour$blue, 'Blue', 'Not Blue'
)
mud <- colour_pair_categories(
    UNIVERSALITY_REGIONS$colour$mud,
    'Mud colour', 'Not Mud colour'
)

contrasts <- list(
    '01_square' = square,
    '05_curve_straight' = curved,
    '09_blue' = blue,
    '10_mud_colour' = mud
)
labels <- c(
    '01_square' = 'Square - mean of aspect-ratio flanks',
    '05_curve_straight' = 'Curve - low-control-point region',
    '09_blue' = 'Pairs containing blue - other colour pairs',
    '10_mud_colour' = 'Other colour pairs - pairs containing mud-colour hue'
)
categories <- list(
    '01_square' = list(target = 'target',
                       comparison = c('left_neighbour', 'right_neighbour')),
    '05_curve_straight' = list(target = 'Curve', comparison = 'Straight'),
    '09_blue' = list(target = 'Blue', comparison = 'Not Blue'),
    '10_mud_colour' = list(target = 'Not Mud colour',
                           comparison = 'Mud colour')
)

report <- purrr::imap_dfr(contrasts, \(trials, id) {
    primary <- read_csv(file.path(PRIMARY_DIR,
                                  paste0(id, '_society_results.csv')),
                        show_col_types = FALSE) %>%
        filter(iso2 == 'Tsimane')
    if (nrow(primary) != 1L) {
        stop(sprintf('Expected one primary Tsimane result for %s.', id))
    }
    stats <- clustered_trial_equivalence(
        trials, categories[[id]]$target, categories[[id]]$comparison,
        margin_d = MARGIN_D, n_boot = N_BOOT, seed = SEED
    )
    if (sign(stats$effect_z) != sign(primary$m_diff)) {
        stop(sprintf('Trial and primary effect orientations differ for %s.',
                     id))
    }
    stats %>%
        mutate(hypothesis_id = id,
               contrast = labels[[id]],
               primary_trial_weighted_effect_z = primary$m_diff,
               primary_directional_p = primary$p_value,
               primary_two_sided_p = primary$p_value_two,
               .before = n_participants)
})

save_table(report, file.path(RESULTS_DIR, 'tsimane_reporting.csv'))
print(report, width = Inf)
