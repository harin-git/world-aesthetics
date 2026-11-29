#' Compute country-level relational and absolute preference marginals.
#'
#' Method: Fit Nadaraya-Watson curves at 0.5h, h, and 2h; absolute curves
#' average fits from the two stimulus axes. Optional confidence intervals
#' resample participants within country.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv (response timeouts excluded)
#' Outputs:
#'   - processed/05_relation_absolute/1d_kde/{0.5h,h,2h}/

source('analysis/util/setup.R')
source('analysis/05_relation_absolute/_config.R')


########################################################
# SETUP
########################################################
RUN_BOOTSTRAP <- FALSE
N_BOOT <- 1000L
N_GRID <- 512L
SEED <- 20260906L
DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
PROCESSED_DIR <- 'processed/05_relation_absolute/1d_kde'


########################################################
# MARGINAL ESTIMATION
########################################################
prepare_relational_trials <- function(df, modality) {
    relation_range <- MARGINAL_CONFIG[[modality]]$relation_range

    add_relation(
        df,
        modality = modality,
        x_col = 'stim1',
        y_col = 'stim2',
        out_col = 'coordinate'
    ) %>%
        filter(
            is.finite(coordinate),
            between(coordinate, relation_range[1], relation_range[2])
        )
}


prepare_absolute_trials <- function(df, modality, axis) {
    absolute_range <- MARGINAL_CONFIG[[modality]]$absolute_range

    df %>%
        mutate(
            coordinate = if (modality == 'shape') {
                log(.data[[axis]])
            } else {
                .data[[axis]]
            }
        ) %>%
        filter(
            is.finite(coordinate),
            between(coordinate, absolute_range[1], absolute_range[2])
        )
}


fit_country_curve <- function(df, x_col, fit_range, bandwidth,
                              period = NULL, n_grid = N_GRID) {
    df %>%
        group_by(country) %>%
        reframe(
            kde_fit(
                .data[[x_col]],
                z_answer,
                range = fit_range,
                bandwidth = bandwidth,
                period = period,
                n_grid = n_grid
            )
        ) %>%
        transmute(country, coordinate = x, value = y)
}


fit_marginals <- function(df, modality, bandwidth_multiplier,
                          n_grid = N_GRID) {
    config <- MARGINAL_CONFIG[[modality]]
    bandwidth <- config$bandwidth * bandwidth_multiplier

    relational <- prepare_relational_trials(df, modality) %>%
        fit_country_curve(
            x_col = 'coordinate',
            fit_range = config$relation_range,
            bandwidth = bandwidth,
            n_grid = n_grid
        ) %>%
        mutate(component = 'Relational')

    absolute_x <- prepare_absolute_trials(df, modality, 'stim1') %>%
        fit_country_curve(
            x_col = 'coordinate',
            fit_range = config$absolute_range,
            bandwidth = bandwidth,
            period = config$absolute_period,
            n_grid = n_grid
        ) %>%
        rename(value_x = value)

    absolute_y <- prepare_absolute_trials(df, modality, 'stim2') %>%
        fit_country_curve(
            x_col = 'coordinate',
            fit_range = config$absolute_range,
            bandwidth = bandwidth,
            period = config$absolute_period,
            n_grid = n_grid
        ) %>%
        rename(value_y = value)

    absolute <- inner_join(
        absolute_x,
        absolute_y,
        by = c('country', 'coordinate')
    ) %>%
        transmute(
            country,
            coordinate,
            value = (value_x + value_y) / 2,
            component = 'Absolute'
        )

    bind_rows(relational, absolute) %>%
        mutate(
            experiment = modality,
            bandwidth = bandwidth,
            bandwidth_multiplier = bandwidth_multiplier,
            component = factor(
                component,
                levels = c('Relational', 'Absolute')
            ),
            .before = coordinate
        )
}


########################################################
# PARTICIPANT BOOTSTRAP
########################################################
resample_participants <- function(df) {
    participant_draws <- df %>%
        distinct(country, participant_id) %>%
        group_by(country) %>%
        reframe(
            participant_id = sample(
                participant_id,
                size = n(),
                replace = TRUE
            ),
            draw_id = seq_len(n())
        )

    participant_draws %>%
        left_join(
            df,
            by = c('country', 'participant_id'),
            relationship = 'many-to-many'
        ) %>%
        select(-draw_id)
}


bootstrap_marginals <- function(df, modality, bandwidth_multiplier,
                                n_boot = N_BOOT,
                                n_grid = N_GRID,
                                n_cores = detect_cores(),
                                seed = SEED) {
    bootstrap_draws <- parallel::mclapply(
        seq_len(n_boot),
        function(draw) {
            set.seed(seed + draw)
            resample_participants(df) %>%
                fit_marginals(
                    modality,
                    bandwidth_multiplier = bandwidth_multiplier,
                    n_grid = n_grid
                )
        },
        mc.cores = n_cores,
        mc.set.seed = FALSE
    )

    bind_rows(bootstrap_draws) %>%
        group_by(country, experiment, component, coordinate) %>%
        summarise(
            ci_lower = quantile(value, 0.025, na.rm = TRUE),
            ci_upper = quantile(value, 0.975, na.rm = TRUE),
            .groups = 'drop'
        )
}


########################################################
# COMPUTE ALL BANDWIDTH SETS
########################################################
# Response timeouts are excluded, matching the hypothesis tests.
trials <- load_experiment_data(
    DATA_PATH,
    columns = c(
        'type', 'participant_id', 'stim1', 'stim2', 'z_answer',
        'country', 'country_short', 'region', 'region_colour',
        'global_region', 'failed', 'failed_reason'
    ),
    exclude_failed = TRUE
) %>%
    filter(
        is.finite(stim1),
        is.finite(stim2),
        is.finite(z_answer),
        !is.na(country),
        !is.na(participant_id)
    )

country_metadata <- trials %>%
    distinct(
        country,
        country_short,
        region,
        region_colour,
        global_region
    )

walk2(
    BANDWIDTH_MULTIPLIERS,
    names(BANDWIDTH_MULTIPLIERS),
    function(bandwidth_multiplier, bandwidth_label) {
        message(sprintf('Computing bandwidth set: %s', bandwidth_label))
        output_dir <- file.path(PROCESSED_DIR, bandwidth_label)

        all_marginals <- map_dfr(MODALITIES, function(modality) {
            message(sprintf('  Estimating %s marginals', modality))
            modality_trials <- trials %>% filter(type == modality)
            marginals <- fit_marginals(
                modality_trials,
                modality,
                bandwidth_multiplier = bandwidth_multiplier
            )

            if (RUN_BOOTSTRAP) {
                bootstrap_ci <- bootstrap_marginals(
                    modality_trials,
                    modality,
                    bandwidth_multiplier = bandwidth_multiplier
                )
                marginals <- left_join(
                    marginals,
                    bootstrap_ci,
                    by = c(
                        'country',
                        'experiment',
                        'component',
                        'coordinate'
                    )
                )
            } else {
                marginals <- marginals %>%
                    mutate(ci_lower = NA_real_, ci_upper = NA_real_)
            }

            marginals <- marginals %>%
                left_join(country_metadata, by = 'country') %>%
                mutate(
                    country_short = coalesce(country_short, country),
                    region = coalesce(region, 'Unknown'),
                    region_colour = coalesce(
                        region_colour,
                        '#BDBDBD'
                    ),
                    region = factor(region, levels = REGION_LEVELS),
                    cluster = if_else(
                        coalesce(
                            global_region == 'Small-scale',
                            FALSE
                        ) | country == 'Tsimané',
                        'Small-scale',
                        'Online'
                    )
                )

            save_table(
                marginals,
                file.path(output_dir, sprintf('%s.csv', modality))
            )

            marginals
        })

        save_table(
            all_marginals,
            file.path(output_dir, 'all_1d_marginals.csv')
        )
    }
)
