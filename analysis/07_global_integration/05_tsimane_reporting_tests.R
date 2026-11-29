#' Synthetic checks for pooled-trial contrasts and clustered equivalence tests.
source('analysis/util/setup.R')
source('analysis/07_global_integration/_tsimane_reporting_helpers.R')

set.seed(121)
category_trials <- tidyr::crossing(
    participant_id = sprintf('p%03d', seq_len(120)),
    category = c('Target', 'Other'),
    trial = seq_len(3)
) %>%
    mutate(z_answer = rnorm(n()) + if_else(category == 'Target', 0.02, 0))
# One participant contributes many target trials. The point estimate must
# weight their trials, not their participant-level category mean equally.
extra <- tibble(participant_id = rep('p001', 100),
                category = 'Target', trial = seq_len(100), z_answer = 4)
unequal <- bind_rows(category_trials, extra)
result <- clustered_trial_equivalence(
    unequal, 'Target', 'Other', margin_d = 0.3,
    n_boot = 300L, seed = 11L
)
observed <- unequal %>%
    group_by(category) %>%
    summarise(m = mean(z_answer), .groups = 'drop')
stopifnot(result$n_participants == 120L,
          result$n_trials == nrow(unequal),
          isTRUE(all.equal(result$effect_z,
                           observed$m[observed$category == 'Target'] -
                           observed$m[observed$category == 'Other'])),
          result$d_pooled > 0,
          result$p_equivalence > 0.05,
          !result$equivalent)

neutral <- category_trials %>%
    mutate(z_answer = z_answer - if_else(category == 'Target', 0.02, 0)) %>%
    clustered_trial_equivalence('Target', 'Other',
                                margin_d = 0.3, n_boot = 300L, seed = 11L)
stopifnot(neutral$equivalent, neutral$p_equivalence < 0.05,
          neutral$d_ci90_lower > -0.3, neutral$d_ci90_upper < 0.3)

peak_trials <- tibble(
    participant_id = rep(c('a', 'b', 'c'), each = 4),
    category = rep(c('target', 'target', 'left_neighbour',
                     'right_neighbour'), 3),
    z_answer = c(2, 4, 1, 3, 4, 4, 1, 1, 1, 1, 0, 0)
)
peak <- clustered_trial_equivalence(
    peak_trials, 'target', c('left_neighbour', 'right_neighbour'),
    margin_d = 0.3, n_boot = 100L, seed = 7L
)
stopifnot(isTRUE(all.equal(peak$effect_z, 5 / 3)),
          peak$n_participants == 3L)
stopifnot(inherits(try(clustered_trial_equivalence(
    category_trials, 'Target', 'Other', margin_d = 0,
    n_boot = 10L), silent = TRUE), 'try-error'))
cat('Tsimane reporting synthetic checks passed.\n')
