#' Validate universality hypothesis helpers with synthetic data.
#'
#' Method: Run deterministic category and neighbour bootstraps and assert
#' expected effects, p-values, sensitivity grids, and FDR handling.
#'
#' Inputs:
#'   - None
#' Outputs:
#'   - Console assertion status only

source('analysis/util/setup.R')
source('analysis/06_universality/_regions.R')


########################################################
# VALIDATION CHECKS
########################################################
stopifnot(
    nrow(ROI_SENSITIVITY_SETTINGS) == 30L,
    all(
        ROI_SENSITIVITY_SETTINGS %>%
            count(hypothesis_id) %>%
            pull(n) == 3L
    ),
    all(
        ROI_SENSITIVITY_SETTINGS %>%
            filter(is_primary) %>%
            count(hypothesis_id) %>%
            pull(n) == 1L
    )
)

square_grid <- ROI_SENSITIVITY_SETTINGS %>%
    filter(hypothesis_id == '01_square') %>%
    arrange(setting)
stopifnot(
    identical(as.character(square_grid$setting),
              c('restricted', 'primary', 'relaxed')),
    isTRUE(all.equal(unname(square_grid$parameter_value),
                     UNIVERSALITY_REGIONS$shape$square_tolerance *
                         c(0.75, 1, 1.25)))
)

curve_shape_grid <- ROI_SENSITIVITY_SETTINGS %>%
    filter(hypothesis_id == '06_s_curve') %>%
    arrange(setting)
stopifnot(
    isTRUE(all.equal(
        unname(curve_shape_grid$parameter_value),
        c(31.25, 25, 18.75)
    ))
)

blue_grid <- ROI_SENSITIVITY_SETTINGS %>%
    filter(hypothesis_id == '09_blue') %>%
    arrange(setting)
stopifnot(
    isTRUE(all.equal(rowMeans(select(blue_grid, lower, upper)),
                     rep(mean(UNIVERSALITY_REGIONS$colour$blue), 3L))),
    all(diff(blue_grid$upper - blue_grid$lower) > 0)
)

toy_category <- tidyr::crossing(
    iso2 = c('AA', 'BB'),
    participant_id = seq_len(12),
    category = c('target', 'comparison')
) %>%
    mutate(
        participant_id = paste(iso2, participant_id, sep = '_'),
        z_answer = if_else(category == 'target', 1, 0)
    )

category_boot_1 <- compare_boot(
    toy_category, method = 'category', n_boot = 100L,
    n_parallel = 1L, seed = 100L
)
category_boot_2 <- compare_boot(
    toy_category, method = 'category', n_boot = 100L,
    n_parallel = 1L, seed = 100L
)
stopifnot(identical(category_boot_1, category_boot_2))

category_summary <- summarise_boot(
    category_boot_1, method = 'category',
    category1 = 'target', category2 = 'comparison'
)
stopifnot(
    nrow(category_summary) == 2L,
    all(abs(category_summary$m_diff - 1) < 1e-12),
    all(category_summary$p_value == 1 / 101)
)

toy_null <- toy_category %>% mutate(z_answer = 0)
null_summary <- compare_boot(
    toy_null, method = 'category', n_boot = 100L,
    n_parallel = 1L, seed = 100L
) %>%
    summarise_boot(
        method = 'category',
        category1 = 'target', category2 = 'comparison'
    )
stopifnot(all(null_summary$p_value == 1))

toy_reversed <- toy_category %>%
    mutate(z_answer = if_else(category == 'target', 0, 1))
reversed_summary <- compare_boot(
    toy_reversed, method = 'category', n_boot = 100L,
    n_parallel = 1L, seed = 100L
) %>%
    summarise_boot(
        method = 'category',
        category1 = 'target', category2 = 'comparison'
    )
stopifnot(
    all(reversed_summary$p_value == 1),
    all(reversed_summary$p_value_two == 1 / 50.5)
)

missing_category_errors <- tryCatch(
    {
        compare_boot(
            toy_category %>% filter(category == 'target'),
            method = 'category', n_boot = 10L, n_parallel = 1L
        )
        FALSE
    },
    error = function(e) TRUE
)
stopifnot(missing_category_errors)

toy_peak <- tidyr::crossing(
    iso2 = c('AA', 'BB'),
    participant_id = seq_len(12),
    coordinate = c(-1, 0, 1)
) %>%
    mutate(
        participant_id = paste(iso2, participant_id, sep = '_'),
        z_answer = if_else(coordinate == 0, 1, 0)
    )

peak_boot <- neighbour_boot(
    toy_peak,
    coord_col = 'coordinate',
    windows = make_windows(target_r = 0, tol = 0.5),
    direction = 'peak',
    n_boot = 100L,
    n_parallel = 1L,
    n_min = 5L,
    seed = 100L
)
peak_summary <- summarise_neighbour(peak_boot)
stopifnot(
    nrow(peak_summary) == 2L,
    all(abs(peak_summary$m_diff - 1) < 1e-12),
    all(peak_summary$p_value == 1 / 101)
)

adjusted <- add_fdr(bind_rows(
    category_summary %>% mutate(iso2 = c('AA', 'BB')),
    category_summary[1, ] %>% mutate(iso2 = 'Tsimane')
))
stopifnot(
    all(!is.na(adjusted$p_fdr[adjusted$iso2 != 'Tsimane'])),
    is.na(adjusted$p_fdr[adjusted$iso2 == 'Tsimane'])
)

message('All synthetic universality method checks passed.')
