#' Standardize pooled-trial contrasts and resample whole participants.
#' A two-category contrast is mean(A) - mean(B). For a peak, the comparison
#' is mean(target) - (mean(left) + mean(right))/2. The denominator is the
#' pooled within-category trial SD (three categories for a peak).

clustered_trial_equivalence <- function(df, target, comparison,
                                        margin_d = 0.2, n_boot = 5000L,
                                        seed = 20260707L) {
    levels <- c(target, comparison)
    if (length(unique(levels)) != length(levels) ||
        !length(comparison) %in% c(1L, 2L)) {
        stop('Expected distinct target and one or two comparison categories.')
    }
    if (length(margin_d) != 1L || !is.finite(margin_d) || margin_d <= 0 ||
        length(n_boot) != 1L || !is.finite(n_boot) ||
        n_boot < 1L || n_boot != as.integer(n_boot)) {
        stop('margin_d must be positive and n_boot a positive integer.')
    }

    trials <- df %>%
        filter(!is.na(participant_id), category %in% levels,
               is.finite(z_answer))
    if (!nrow(trials)) stop('No usable classified trials.')
    participants <- unique(trials$participant_id)
    per_person <- trials %>%
        mutate(category = factor(category, levels = levels)) %>%
        group_by(participant_id, category, .drop = FALSE) %>%
        summarise(n = n(), total = sum(z_answer),
                  total_sq = sum(z_answer^2), .groups = 'drop')
    indices <- match(per_person$participant_id, participants)
    stats <- array(0, dim = c(length(participants), length(levels), 3L))
    stats[cbind(indices, as.integer(per_person$category), 1L)] <- per_person$n
    stats[cbind(indices, as.integer(per_person$category), 2L)] <- per_person$total
    stats[cbind(indices, as.integer(per_person$category), 3L)] <- per_person$total_sq

    calculate <- function(sampled) {
        totals <- apply(stats[sampled, , , drop = FALSE], c(2L, 3L), sum)
        counts <- totals[, 1L]
        if (any(counts < 2L)) return(c(effect_z = NA_real_, d_pooled = NA_real_))
        means <- totals[, 2L] / counts
        # The subtraction keeps both flanks equally weighted, as in H1.
        effect <- means[1L] - mean(means[-1L])
        within_ss <- sum(pmax(0, totals[, 3L] - totals[, 2L]^2 / counts))
        pooled_sd <- sqrt(within_ss / (sum(counts) - length(levels)))
        if (!is.finite(pooled_sd) || pooled_sd == 0) {
            return(c(effect_z = effect, d_pooled = NA_real_))
        }
        c(effect_z = effect, d_pooled = effect / pooled_sd)
    }

    point <- calculate(seq_along(participants))
    if (!is.finite(point[['d_pooled']])) stop('Pooled trial SD is zero.')
    set.seed(seed)
    draws <- replicate(n_boot, calculate(sample(
        seq_along(participants), length(participants), replace = TRUE
    )))
    valid <- draws['d_pooled', is.finite(draws['d_pooled', ])]
    if (length(valid) < 0.95 * n_boot) {
        stop('More than 5% of cluster bootstrap replicates lack support.')
    }
    ci95 <- quantile(valid, c(0.025, 0.975), names = FALSE)
    ci90 <- quantile(valid, c(0.05, 0.95), names = FALSE)
    # Percentile-bootstrap one-sided tails for effects at the two bounds.
    p_lower <- (1 + sum(valid <= -margin_d)) / (length(valid) + 1)
    p_upper <- (1 + sum(valid >= margin_d)) / (length(valid) + 1)

    tibble(n_participants = length(participants), n_trials = nrow(trials),
           effect_z = point[['effect_z']], d_pooled = point[['d_pooled']],
           d_ci95_lower = ci95[1L], d_ci95_upper = ci95[2L],
           d_ci90_lower = ci90[1L], d_ci90_upper = ci90[2L],
           n_boot_valid = length(valid), margin_d = margin_d,
           p_tost_lower = p_lower, p_tost_upper = p_upper,
           p_equivalence = max(p_lower, p_upper),
           equivalent = max(p_lower, p_upper) < 0.05)
}