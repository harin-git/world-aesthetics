#' Test cross-society curvature preference hypotheses.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#'   - data/public/meta/national_indicators.csv
#'   - data/public/meta/region.csv
#' Outputs:
#'   - results/06_universality/05_curve_straight_*
#'   - results/06_universality/06_s_curve_*
#'   - results/06_universality/07_c_curve_*
#'   - results/06_universality/curvature_*
#'   - results/06_universality/straight_line_above_average_boot.csv
#'   - results/06_universality/tsimane_curvature_straight_curve.csv
#'   - figures/06_universality/
#'   - source_data/Fig_4c.csv, source_data/Fig_4d.csv (rebuilt from all
#'     hypothesis summaries by compile_universality_tables())

source('analysis/util/setup.R')
source('analysis/06_universality/_regions.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
PREDICTORS_PATH <- 'data/public/meta/national_indicators.csv'
REGION_PATH <- 'data/public/meta/region.csv'
RESULTS_DIR <- 'results/06_universality'
FIGURE_DIR <- '06_universality'
N_BOOT <- BOOTSTRAP_N_DEFAULT
N_BOOT_TSIMANE <- 10000L
SEED <- 20260707L
N_CORES <- detect_cores()


########################################################
# DATA
########################################################
curve <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(type == 'curvature', !is.na(z_answer)) %>%
    add_relation(
        'curvature',
        x_col = 'stim1',
        y_col = 'stim2',
        out_col = 'cp_diff'
    )

straight_range <- UNIVERSALITY_REGIONS$curvature$straight
straight_threshold <- max(abs(straight_range))
straight_sensitivity <- UNIVERSALITY_REGIONS$curvature$straight_sensitivity
shape_threshold <- UNIVERSALITY_REGIONS$curvature$shape_threshold


########################################################
# CURVATURE REGION HELPERS
########################################################

categorise_straight_region <- function(df, threshold) {
    df %>%
        mutate(category = if_else(
            abs(stim1) < threshold & abs(stim2) < threshold,
            'Straight', 'Curve'
        ))
}


summarise_straight_support <- function(df, threshold) {
    trial_support <- df %>%
        mutate(in_straight_region =
                   abs(stim1) < threshold & abs(stim2) < threshold) %>%
        group_by(iso2) %>%
        summarise(
            threshold = threshold,
            n_trials = n(),
            n_straight_trials = sum(in_straight_region),
            straight_trial_rate = mean(in_straight_region),
            .groups = 'drop'
        )

    participant_support <- df %>%
        mutate(in_straight_region =
                   abs(stim1) < threshold & abs(stim2) < threshold) %>%
        group_by(iso2, participant_id) %>%
        summarise(
            n_straight_trials = sum(in_straight_region),
            .groups = 'drop'
        ) %>%
        group_by(iso2) %>%
        summarise(
            n_participants = n(),
            n_exposed_participants = sum(n_straight_trials > 0L),
            exposed_participant_rate =
                n_exposed_participants / n_participants,
            median_straight_trials_exposed =
                median(n_straight_trials[n_straight_trials > 0L]),
            .groups = 'drop'
        )

    trial_support %>%
        left_join(participant_support, by = 'iso2')
}


########################################################
# CURVE VS. LOW-CONTROL REGION
########################################################

curve_primary <- categorise_straight_region(curve, straight_threshold)

primary_summary <- curve_primary %>%
    run_category_test(
        c1 = 'Curve',
        c2 = 'Straight',
        label = 'Curve vs. Straight',
        hypothesis_id = '05_curve_straight',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR,
        n_boot = N_BOOT,
        n_parallel = N_CORES,
        seed = SEED
    )


########################################################
# STRAIGHT-REGION SUPPORT AND SENSITIVITY
########################################################

straight_thresholds <- sort(c(straight_threshold, straight_sensitivity))

straight_support <- map_dfr(
    straight_thresholds,
    ~ summarise_straight_support(curve, .x)
)

save_table(
    straight_support,
    file.path(RESULTS_DIR, 'curvature_straight_region_support.csv')
)

straight_sensitivity_summary <- map_dfr(
    straight_sensitivity,
    function(threshold) {
        message(sprintf(
            'Running curvature straight-region sensitivity: +/- %.1f',
            threshold
        ))

        sensitivity_boot <- categorise_straight_region(curve, threshold) %>%
            compare_boot(
                method = 'category',
                n_boot = N_BOOT,
                n_parallel = N_CORES,
                seed = SEED
            )

        summarise_boot(
            sensitivity_boot,
            method = 'category',
            category1 = 'Curve',
            category2 = 'Straight'
        ) %>%
            mutate(threshold = threshold, is_primary = FALSE, .before = iso2)
    }
)

straight_sensitivity_summary <- primary_summary %>%
    mutate(
        threshold = straight_threshold,
        is_primary = TRUE,
        .before = iso2
    ) %>%
    bind_rows(straight_sensitivity_summary) %>%
    arrange(threshold, iso2)

save_table(
    straight_sensitivity_summary,
    file.path(RESULTS_DIR, 'curvature_straight_sensitivity.csv')
)


########################################################
# LOW-CONTROL REGION ABOVE AVERAGE
########################################################

straight_line <- curve %>%
    filter(
        stim1 > straight_range[1] & stim1 < straight_range[2],
        stim2 > straight_range[1] & stim2 < straight_range[2]
    )

straight_participants <- straight_line %>%
    filter(!is.na(iso2), !is.na(participant_id)) %>%
    distinct(iso2, participant_id)

straight_boot <- mclapply(seq_len(N_BOOT), function(b) {
    set.seed(SEED + b)
    sampled <- straight_participants %>%
        group_by(iso2) %>%
        reframe(
            participant_id = sample(participant_id, size = dplyr::n(), replace = TRUE),
            .boot_id = seq_len(dplyr::n())
        )

    sampled %>%
        left_join(straight_line,
                  by = c('iso2', 'participant_id'),
                  relationship = 'many-to-many') %>%
        group_by(iso2) %>%
        summarise(mean_z = mean(z_answer, na.rm = TRUE), .groups = 'drop') %>%
        mutate(boot = b)
}, mc.cores = N_CORES, mc.set.seed = FALSE) %>%
    bind_rows()

straight_summary <- straight_boot %>%
    group_by(iso2) %>%
    summarise(
        mean_z_est = mean(mean_z, na.rm = TRUE),
        ci_lower = quantile(mean_z, 0.025, na.rm = TRUE),
        ci_upper = quantile(mean_z, 0.975, na.rm = TRUE),
        p_value = boot_p(mean_z, side = 'pos'),
        n_boot = sum(is.finite(mean_z)),
        .groups = 'drop'
    ) %>%
    rename(mean_z = mean_z_est) %>%
    left_join(
        load_region_meta(REGION_PATH) %>% select(iso2, country, region),
              by = 'iso2') %>%
    arrange(p_value, desc(mean_z))

save_table(
    straight_summary,
    file.path(RESULTS_DIR, 'straight_line_above_average_boot.csv')
)

print(straight_summary %>% filter(mean_z > 0, p_value < 0.01))


# S-shape vs. No S-shape ------------------------------------------------------
curve %>%
    mutate(category = case_when(
        stim1 >  shape_threshold & stim2 < -shape_threshold ~ 'S-shape',
        stim1 < -shape_threshold & stim2 >  shape_threshold ~ 'S-shape',
        TRUE                      ~ 'No S-shape'
    )) %>%
    run_category_test(
        c1 = 'S-shape',
        c2 = 'No S-shape',
        label = 'S-shape vs. No S-shape',
        hypothesis_id = '06_s_curve',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR,
        n_boot = N_BOOT,
        n_parallel = N_CORES,
        seed = SEED
    )


# C-shape vs. No C-shape ------------------------------------------------------
curve %>%
    mutate(category = case_when(
        stim1 < -shape_threshold & stim2 < -shape_threshold ~ 'C-shape',
        stim1 >  shape_threshold & stim2 >  shape_threshold ~ 'C-shape',
        TRUE                      ~ 'No C-shape'
    )) %>%
    run_category_test(
        c1 = 'C-shape',
        c2 = 'No C-shape',
        label = 'C-shape vs. No C-shape',
        hypothesis_id = '07_c_curve',
        predictors_path = PREDICTORS_PATH,
        results_dir = RESULTS_DIR,
        figure_dir = FIGURE_DIR,
        n_boot = N_BOOT,
        n_parallel = N_CORES,
        seed = SEED
    )


# Tsimane curve vs. straight manuscript statistic -----------------------------
tsimane_curve_straight <- curve %>%
    filter(iso2 == 'Tsimane') %>%
    mutate(category = if_else(
        stim1 > straight_range[1] & stim1 < straight_range[2] &
        stim2 > straight_range[1] & stim2 < straight_range[2],
        'Straight', 'Curve'
    )) %>%
    filter(category %in% c('Straight', 'Curve'))

tsimane_participant_means <- tsimane_curve_straight %>%
    group_by(participant_id, category) %>%
    summarise(mean_z = mean(z_answer, na.rm = TRUE), .groups = 'drop') %>%
    pivot_wider(names_from = category, values_from = mean_z) %>%
    filter(!is.na(Straight), !is.na(Curve)) %>%
    mutate(diff_straight_minus_curve = Straight - Curve)

set.seed(SEED)
n_tsimane_participants <- nrow(tsimane_participant_means)
tsimane_boot <- map_dfr(seq_len(N_BOOT_TSIMANE), \(i) {
    boot_df <- tsimane_participant_means %>%
        slice_sample(n = n_tsimane_participants, replace = TRUE)

    tibble(
        straight_mean_z = mean(boot_df$Straight),
        curve_mean_z = mean(boot_df$Curve),
        cohen_d_straight_minus_curve =
            mean(boot_df$diff_straight_minus_curve) /
            sd(boot_df$diff_straight_minus_curve)
    )
})

ci95 <- function(x) {
    quantile(x, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
}

straight_ci <- ci95(tsimane_boot$straight_mean_z)
curve_ci <- ci95(tsimane_boot$curve_mean_z)
d_ci <- ci95(tsimane_boot$cohen_d_straight_minus_curve)

tsimane_summary <- tibble(
    straight_mean_z = mean(tsimane_participant_means$Straight),
    straight_mean_z_lower = straight_ci[1],
    straight_mean_z_upper = straight_ci[2],
    curve_mean_z = mean(tsimane_participant_means$Curve),
    curve_mean_z_lower = curve_ci[1],
    curve_mean_z_upper = curve_ci[2],
    cohen_d_straight_minus_curve =
        mean(tsimane_participant_means$diff_straight_minus_curve) /
        sd(tsimane_participant_means$diff_straight_minus_curve),
    cohen_d_lower = d_ci[1],
    cohen_d_upper = d_ci[2],
    p_value = t.test(tsimane_participant_means$Straight,
                     tsimane_participant_means$Curve,
                     paired = TRUE,
                     alternative = 'greater')$p.value,
    n_participants = n_tsimane_participants
)

save_table(
    tsimane_summary,
    file.path(RESULTS_DIR, 'tsimane_curvature_straight_curve.csv')
)

print(tsimane_summary)
