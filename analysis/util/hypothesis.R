#' Hypothesis-testing utilities for the world-aesthetics study.
#'
#' Sourced via analysis/util/setup.R; do not source directly.
#'
#' Two classes of tests are supported:
#'
#'   1. Category / correlation tests via `compare_boot()` + `summarise_boot()`,
#'      with a high-level wrapper `run_category_test()`.
#'      Participant-cluster bootstrap within country, per-country effect size is
#'      a mean contrast (category) or Fisher-z correlation (correlation).
#'
#'   2. Peak / trough tests via `neighbour_boot()` + `summarise_neighbour()`,
#'      with a high-level wrapper `run_neighbour_test()`.
#'      The test is a raw three-window contrast on the relational coordinate:
#'      the mean of `z_answer` inside a pre-registered target window is
#'      compared to the pooled mean of the two flanking windows. No smoothing
#'      is applied, so the result does not depend on a bandwidth choice. The
#'      per-country statistic is
#'
#'          stat = target_mean - (left_mean + right_mean) / 2        (peak)
#'          stat = (left_mean + right_mean) / 2 - target_mean        (trough)
#'
#' Per-country reporting conventions (applied by both summarisers):
#'   - Two-sided 95% percentile confidence interval on the bootstrap statistic.
#'   - One-sided percentile p-value using the pre-registered direction, plus a
#'     two-sided companion `p_value_two` for reversed-direction detection (e.g.
#'     Tsimane consonance).
#'   - All bootstrap p-values use the `(1 + #)/(1 + B)` correction so p is never
#'     exactly zero and the resolution limit is explicit.
#'
#' Aggregation across countries is handled by `aggregate_universality()`, which
#' tests the observed proportion of p < 0.05 countries against the 5% chance
#' rate using a one-sided binomial test. Benjamini-Hochberg q-values are also
#' reported across online societies within each hypothesis; raw p-values remain
#' the preregistered basis of the paper-table percentages.

suppressPackageStartupMessages(library(parallel))

BOOTSTRAP_SEED_DEFAULT <- 20260707L
BOOTSTRAP_N_DEFAULT <- 10000L


# -----------------------------------------------------------------------------
# Internal helper: +1-corrected percentile bootstrap p-value
# -----------------------------------------------------------------------------

#' @param x numeric vector of bootstrap replicates of a statistic
#' @param side "pos", "neg", or "two"
#' Uses the Davison & Hinkley (1997) (1 + #)/(1 + B) convention so p is never 0.
boot_p <- function(x, side = 'pos') {
    x <- x[is.finite(x)]
    B <- length(x)
    if (B == 0L) return(NA_real_)
    p_pos <- (1 + sum(x <= 0)) / (1 + B)
    p_neg <- (1 + sum(x >= 0)) / (1 + B)
    switch(side,
        pos = p_pos,
        neg = p_neg,
        two = min(1, 2 * min(p_pos, p_neg)),
        stop(sprintf('Unknown side: %s', side))
    )
}


# -----------------------------------------------------------------------------
# Category / correlation bootstrap
# -----------------------------------------------------------------------------

#' Participant-cluster bootstrap for category and correlation hypotheses.
#'
#' @param df Data frame with `participant_id`, `iso2`, `z_answer`, and the
#'   method-specific column (`category` or `predictor`).
#' @param method One of "category" or "correlation".
#' @param n_boot Number of bootstrap iterations.
#' @param n_parallel Number of parallel cores.
#' @param seed Base seed; bootstrap draw `b` uses `seed + b`.
compare_boot <- function(df, method = 'category',
                         n_boot = BOOTSTRAP_N_DEFAULT, n_parallel = detect_cores(),
                         seed = BOOTSTRAP_SEED_DEFAULT) {
    stopifnot(method %in% c('category', 'correlation'))
    if (!is.numeric(n_boot) || length(n_boot) != 1L || n_boot < 1L) {
        stop('n_boot must be a positive scalar.')
    }
    method_col <- switch(method, category = 'category', correlation = 'predictor')
    required_cols <- c('iso2', 'participant_id', 'z_answer', method_col)
    missing <- setdiff(required_cols, colnames(df))
    if (length(missing)) {
        stop(sprintf('compare_boot(%s): missing required column(s): %s',
                     method, paste(missing, collapse = ', ')))
    }

    df <- df %>% filter(!is.na(z_answer))
    if (method == 'category') {
        df <- df %>% filter(!is.na(category))
        if (n_distinct(df$category) < 2L) {
            stop('Category bootstrap requires two observed categories.')
        }
    }

    participant_map <- df %>%
        filter(!is.na(iso2), !is.na(participant_id)) %>%
        distinct(iso2, participant_id)

    boot_store <- mclapply(seq_len(n_boot), function(b) {
        set.seed(seed + b)
        sampled <- participant_map %>%
            group_by(iso2) %>%
            reframe(
                participant_id = sample(participant_id, size = dplyr::n(), replace = TRUE),
                .boot_id = seq_len(dplyr::n())
            )
        boot_data <- sampled %>%
            left_join(df, by = c('iso2', 'participant_id'),
                      relationship = 'many-to-many') %>%
            select(-.boot_id)

        if (method == 'category') {
            boot_data %>%
                filter(!is.na(iso2), !is.na(category)) %>%
                group_by(iso2, category) %>%
                summarise(m = mean(z_answer, na.rm = TRUE), .groups = 'drop') %>%
                mutate(boot = b)
        } else {
            boot_data %>%
                filter(!is.na(iso2)) %>%
                group_by(iso2) %>%
                summarise(r = {
                    cr <- suppressWarnings(cor(predictor, z_answer, use = 'complete.obs'))
                    if (is.na(cr)) NA_real_
                    else atanh(max(min(cr, 1 - 1e-6), -1 + 1e-6))
                }, .groups = 'drop') %>%
                mutate(boot = b)
        }
    }, mc.cores = n_parallel, mc.set.seed = FALSE)

    bind_rows(boot_store)
}


#' Summarise category / correlation bootstrap output.
summarise_boot <- function(boot_result, method,
                           category1 = NULL, category2 = NULL,
                           expected_direction = 'positive',
                           alpha = 0.05, save_name = NULL) {
    stopifnot(method %in% c('category', 'correlation'))
    stopifnot(expected_direction %in% c('positive', 'negative'))
    if (!nrow(boot_result)) stop('Cannot summarise an empty bootstrap result.')
    one_side <- if (expected_direction == 'positive') 'pos' else 'neg'

    ci_lower_q <- alpha / 2
    ci_upper_q <- 1 - alpha / 2

    if (method == 'correlation') {
        summary <- boot_result %>%
            group_by(iso2) %>%
            summarise(
                m_diff      = tanh(mean(r, na.rm = TRUE)),
                ci_lower    = tanh(quantile(r, ci_lower_q, na.rm = TRUE)),
                ci_upper    = tanh(quantile(r, ci_upper_q, na.rm = TRUE)),
                p_value     = boot_p(r, one_side),
                p_value_two = boot_p(r, 'two'),
                n_boot_valid = sum(is.finite(r)),
                .groups = 'drop'
            )
    } else {
        if (is.null(category1) || is.null(category2)) {
            stop("summarise_boot(method='category') requires category1 and category2")
        }
        summary <- boot_result %>%
            pivot_wider(names_from = category, values_from = m) %>%
            mutate(difference = !!sym(category1) - !!sym(category2)) %>%
            filter(!is.na(difference)) %>%
            group_by(iso2) %>%
            summarise(
                m_diff      = mean(difference, na.rm = TRUE),
                ci_lower    = quantile(difference, ci_lower_q, na.rm = TRUE),
                ci_upper    = quantile(difference, ci_upper_q, na.rm = TRUE),
                p_value     = boot_p(difference, one_side),
                p_value_two = boot_p(difference, 'two'),
                n_boot_valid = sum(is.finite(difference)),
                .groups = 'drop'
            )
    }

    if (!is.null(save_name)) {
        warning('summarise_boot(save_name=) is deprecated; high-level wrappers save final adjusted results.')
    }
    summary
}


# -----------------------------------------------------------------------------
# Raw three-window peak / trough test
# -----------------------------------------------------------------------------

#' Build the three-window table used by `neighbour_boot()`.
#'
#' Each row describes one literature target `r0` and the three adjacent
#' windows centred on it, all of the same full width `2 * tol`:
#'
#'   target = [r0 - tol,        r0 + tol]
#'   left   = [r0 - 3 * tol,    r0 -     tol)
#'   right  = (r0 +     tol,    r0 + 3 * tol]
make_windows <- function(target_r, tol) {
    tibble(
        target_r  = target_r,
        tol       = tol,
        target_lo = target_r -     tol,
        target_hi = target_r +     tol,
        left_lo   = target_r - 3 * tol,
        left_hi   = target_r -     tol,
        right_lo  = target_r +     tol,
        right_hi  = target_r + 3 * tol
    )
}


#' Pretty-print a window table for sanity checking before running the bootstrap.
print_windows <- function(windows, transform = identity, unit = '', digits = 3) {
    fmt <- function(x) sprintf(paste0('%.', digits, 'f'), transform(x))
    for (i in seq_len(nrow(windows))) {
        w <- windows[i, ]
        cat(sprintf('Target %d (r0 = %s%s, tol = %.3g):\n',
                    i, fmt(w$target_r), unit, w$tol))
        cat(sprintf('  left  : [%s, %s)%s\n',
                    fmt(w$left_lo),  fmt(w$left_hi),  unit))
        cat(sprintf('  target: [%s, %s ]%s\n',
                    fmt(w$target_lo), fmt(w$target_hi), unit))
        cat(sprintf('  right : (%s, %s]%s\n',
                    fmt(w$right_lo), fmt(w$right_hi), unit))
    }
    invisible(windows)
}


#' Label each trial as `target`, `left_neighbour`, `right_neighbour`, or drop.
classify_trials <- function(df, coord_col, windows) {
    x <- df[[coord_col]]
    purrr::map_dfr(seq_len(nrow(windows)), function(i) {
        w <- windows[i, ]
        category <- dplyr::case_when(
            x >= w$target_lo & x <= w$target_hi ~ 'target',
            x >= w$left_lo   & x <  w$left_hi   ~ 'left_neighbour',
            x >  w$right_lo  & x <= w$right_hi  ~ 'right_neighbour',
            TRUE ~ NA_character_
        )
        df %>%
            mutate(target_r = w$target_r, category = category) %>%
            filter(!is.na(category))
    })
}


#' Participant-cluster bootstrap of a three-window neighbour comparison on raw
#' trials, used for peak and trough tests.
neighbour_boot <- function(df, coord_col, windows,
                           direction = 'peak',
                           n_boot = BOOTSTRAP_N_DEFAULT, n_parallel = detect_cores(),
                           n_min = 5L,
                           seed = BOOTSTRAP_SEED_DEFAULT) {
    if (!direction %in% c('peak', 'trough')) {
        stop("direction must be either 'peak' or 'trough'.")
    }
    if (!coord_col %in% colnames(df)) {
        stop(sprintf("neighbour_boot: missing coordinate column '%s'.", coord_col))
    }
    if (!is.numeric(n_min) || length(n_min) != 1L || n_min < 1L) {
        stop('n_min must be a positive scalar.')
    }
    classified <- classify_trials(df, coord_col, windows) %>%
        filter(!is.na(iso2), !is.na(participant_id), !is.na(z_answer)) %>%
        select(iso2, participant_id, target_r, category, z_answer)

    participant_map <- classified %>% distinct(iso2, participant_id)
    all_categories  <- c('target', 'left_neighbour', 'right_neighbour')

    boot_store <- mclapply(seq_len(n_boot), function(b) {
        set.seed(seed + b)
        sampled <- participant_map %>%
            group_by(iso2) %>%
            reframe(
                participant_id = sample(participant_id, size = dplyr::n(), replace = TRUE),
                .boot_id = seq_len(dplyr::n())
            )

        sampled <- sampled %>%
            left_join(classified, by = c('iso2', 'participant_id'),
                      relationship = 'many-to-many')

        per_cat <- sampled %>%
            group_by(iso2, target_r, category) %>%
            summarise(m = mean(z_answer), n = dplyr::n(), .groups = 'drop') %>%
            tidyr::complete(iso2, target_r, category = all_categories,
                            fill = list(m = NA_real_, n = 0L))

        wide <- per_cat %>%
            pivot_wider(names_from = category, values_from = c(m, n),
                        values_fill = list(m = NA_real_, n = 0L)) %>%
            mutate(flank_mean = (m_left_neighbour + m_right_neighbour) / 2,
                   diff_left  = m_target - m_left_neighbour,
                   diff_right = m_target - m_right_neighbour,
                   sufficient_support =
                       n_target >= n_min &
                       n_left_neighbour >= n_min &
                       n_right_neighbour >= n_min)

        wide <- if (direction == 'peak') {
            wide %>% mutate(stat = m_target   - flank_mean)
        } else {
            wide %>% mutate(stat = flank_mean - m_target)
        }

        wide <- wide %>%
            mutate(
                m_target = if_else(sufficient_support, m_target, NA_real_),
                across(c(flank_mean, diff_left, diff_right, stat),
                       ~ if_else(sufficient_support, .x, NA_real_))
            )

        wide %>%
            mutate(boot = b) %>%
            transmute(
                iso2, target_r,
                target_mean = m_target,
                left_mean   = m_left_neighbour,
                right_mean  = m_right_neighbour,
                flank_mean,
                diff_left, diff_right, stat, boot
            )
    }, mc.cores = n_parallel, mc.set.seed = FALSE)

    bind_rows(boot_store)
}


#' Summarise a neighbour-test bootstrap.
summarise_neighbour <- function(boot_result, alpha = 0.05, save_name = NULL) {
    if (!nrow(boot_result)) stop('Cannot summarise an empty neighbour bootstrap.')
    n_targets <- length(unique(boot_result$target_r))
    if (n_targets != 1L) {
        stop(paste(
            'A neighbour hypothesis must have exactly one pre-specified target.',
            'Pool symmetric targets before testing or analyse them as separate hypotheses.'
        ))
    }
    per_target <- boot_result %>%
        group_by(iso2, target_r) %>%
        summarise(
            m_diff       = mean(stat, na.rm = TRUE),
            ci_lower     = quantile(stat, alpha / 2,     na.rm = TRUE),
            ci_upper     = quantile(stat, 1 - alpha / 2, na.rm = TRUE),
            diff_left    = mean(diff_left,  na.rm = TRUE),
            diff_right   = mean(diff_right, na.rm = TRUE),
            p_value      = boot_p(stat, 'pos'),
            p_value_two  = boot_p(stat, 'two'),
            n_boot_valid = sum(is.finite(stat)),
            .groups = 'drop'
        )

    if (!is.null(save_name)) {
        warning('summarise_neighbour(save_name=) is deprecated; high-level wrappers save final adjusted results.')
    }
    per_target
}


# -----------------------------------------------------------------------------
# Aggregate universality test + FDR helper
# -----------------------------------------------------------------------------

aggregate_universality <- function(boot_summary,
                                   p_null = 0.05, alpha_country = 0.05,
                                   p_col = 'p_value',
                                   exclude = c('Tsimane')) {
    online <- boot_summary %>% filter(!iso2 %in% exclude)
    n_total <- nrow(online)
    n_sig   <- sum(online[[p_col]] < alpha_country, na.rm = TRUE)
    if (n_total == 0L) {
        return(tibble(n_sig = 0L, n_total = 0L, rate = NA_real_,
                      binom_p = NA_real_,
                      binom_ci_lower = NA_real_, binom_ci_upper = NA_real_))
    }
    bt <- binom.test(n_sig, n_total, p = p_null, alternative = 'greater')
    tibble(n_sig          = as.integer(n_sig),
           n_total        = as.integer(n_total),
           rate           = n_sig / n_total,
           binom_p        = bt$p.value,
           binom_ci_lower = bt$conf.int[1],
           binom_ci_upper = bt$conf.int[2])
}


add_fdr <- function(boot_summary, exclude = 'Tsimane', alpha = 0.05) {
    online <- boot_summary %>%
        filter(!iso2 %in% exclude) %>%
        mutate(
            p_fdr = p.adjust(p_value, method = 'BH'),
            p_value_two_fdr = p.adjust(p_value_two, method = 'BH')
        )

    excluded <- boot_summary %>%
        filter(iso2 %in% exclude) %>%
        mutate(p_fdr = NA_real_, p_value_two_fdr = NA_real_)

    bind_rows(online, excluded) %>%
        mutate(
            significant_raw = !is.na(p_value) & p_value < alpha,
            significant_fdr = !is.na(p_fdr) & p_fdr < alpha
        ) %>%
        arrange(iso2)
}


# -----------------------------------------------------------------------------
# Reporting
# -----------------------------------------------------------------------------

#' Print a compact per-hypothesis significance report.
report_significance <- function(boot_summary, alpha = 0.05, p_null = 0.05) {
    agg <- aggregate_universality(boot_summary,
                                  p_null = p_null,
                                  alpha_country = alpha)

    cat(sprintf('%d/%d online countries with p < %s (%.0f%%)\n',
                agg$n_sig, agg$n_total, alpha, 100 * agg$rate))
    cat(sprintf('Binomial test vs. %.0f%% chance: p = %.3g (95%% CI on rate: %.2f-%.2f)\n',
                100 * p_null, agg$binom_p,
                agg$binom_ci_lower, agg$binom_ci_upper))

    if ('p_fdr' %in% colnames(boot_summary)) {
        agg_fdr <- aggregate_universality(
            boot_summary, p_null = p_null, alpha_country = alpha,
            p_col = 'p_fdr'
        )
        cat(sprintf('%d/%d online countries with BH q < %s (%.0f%%; descriptive)\n',
                    agg_fdr$n_sig, agg_fdr$n_total, alpha,
                    100 * agg_fdr$rate))
    }

    tsimane_row <- boot_summary %>% filter(iso2 == 'Tsimane')
    if (nrow(tsimane_row) == 1L) {
        tp_one <- tsimane_row$p_value[1]
        tp_two <- if ('p_value_two' %in% colnames(tsimane_row)) tsimane_row$p_value_two[1] else NA_real_
        verdict <- if (isTRUE(tp_one < alpha)) 'significant' else 'not significant (one-sided)'
        cat(sprintf('Tsimane %s: one-sided p = %.3g', verdict, tp_one))
        if (!is.na(tp_two)) cat(sprintf('; two-sided p = %.3g', tp_two))
        cat('\n')
        if (!is.na(tp_two) && !isTRUE(tp_one < alpha) && isTRUE(tp_two < alpha)) {
            cat(sprintf('  (Tsimane shows a reversed-direction effect: m_diff = %.3f)\n',
                        tsimane_row$m_diff[1]))
        }
    } else {
        cat('Tsimane row not present in this summary\n')
    }
    cat('\n')

    invisible(list(summary = boot_summary, aggregate = agg))
}


# -----------------------------------------------------------------------------
# Hypothesis metadata and generated outputs
# -----------------------------------------------------------------------------

UNIVERSALITY_HYPOTHESES <- tribble(
    ~hypothesis_id, ~no, ~modality, ~candidate, ~reference, ~small_scale_applicable,
    '01_square',                 1L, 'shape',     'Square (1:1)',                    'McManus, 1980',              TRUE,
    '02_golden_ratio',           2L, 'shape',     'Golden ratio (1.618)',            'Fechner, 1876',              TRUE,
    '03_landscape_portrait',     3L, 'shape',     'Landscape > portrait',            'Green, 1995; McManus, 1980', TRUE,
    '04_large_small',            4L, 'shape',     'Large > small',                   'Silvera et al., 2002',       TRUE,
    '05_curve_straight',         5L, 'curvature', 'Curve > straight',                'Bertamini et al., 2016',     TRUE,
    '06_s_curve',                6L, 'curvature', 'S curve',                         'Hogarth, 1753',              TRUE,
    '07_c_curve',                7L, 'curvature', 'C curve',                         'Hogarth, 1753',              TRUE,
    '08_colour_contrast',        8L, 'colour',    'Smaller > larger contrast',       'Schloss & Palmer, 2011',     TRUE,
    '09_blue',                   9L, 'colour',    'Like blue colour',                'Palmer & Schloss, 2010',     TRUE,
    '10_mud_colour',            10L, 'colour',    'Dislike mud colour',              'Palmer & Schloss, 2010',     TRUE,
    '11_consonance',            11L, 'chord',     'Consonance > dissonance',         'McDermott et al., 2016',     TRUE,
    '12_equal_temperament',     12L, 'chord',     '12-tone equal temperament',       'Marjieh et al., 2024',       TRUE,
    '13_small_intervals',       13L, 'melody',    'Small > large intervals',         'Savage et al., 2015',        TRUE,
    '14_high_low_melody',       14L, 'melody',    'High > low',                      'Collier & Hubbard, 2001',    TRUE,
    '15_ascending_descending',  15L, 'melody',    'Ascending > descending',          'Vos & Troost, 1989',         FALSE
)


get_hypothesis_metadata <- function(hypothesis_id) {
    metadata <- UNIVERSALITY_HYPOTHESES %>%
        filter(.data$hypothesis_id == !!hypothesis_id)
    if (nrow(metadata) != 1L) {
        stop(sprintf("Unknown or duplicated hypothesis_id: '%s'.", hypothesis_id))
    }
    metadata
}


correlate_effect_with_predictors <- function(joined_df,
                                             predictors = UNIVERSALITY_PREDICTORS) {
    online <- joined_df %>% filter(iso2 != 'Tsimane')

    map_dfr(predictors, function(variable) {
        pair <- online %>%
            transmute(
                effect = m_diff,
                value = .data[[variable]]
            ) %>%
            filter(is.finite(effect), is.finite(value))

        fit <- if (nrow(pair) >= 4L &&
                   sd(pair$effect) > 0 && sd(pair$value) > 0) {
            tryCatch(cor.test(pair$effect, pair$value, method = 'pearson'),
                     error = function(e) NULL)
        } else {
            NULL
        }

        tibble(
            predictor = variable,
            predictor_label = unname(PREDICTOR_LABELS[variable]),
            r = if (is.null(fit)) NA_real_ else unname(fit$estimate),
            ci_lower = if (is.null(fit)) NA_real_ else unname(fit$conf.int[1]),
            ci_upper = if (is.null(fit)) NA_real_ else unname(fit$conf.int[2]),
            p_value = if (is.null(fit)) NA_real_ else fit$p.value,
            n_countries = nrow(pair)
        )
    }) %>%
        mutate(
            predictor = factor(predictor, levels = predictors),
            predictor_label = factor(
                predictor_label,
                levels = unname(PREDICTOR_LABELS[predictors])
            )
        )
}


#' Generate one three-panel universality figure and save its backing correlations.
plot_comparison <- function(boot_summary, hypothesis_id, y_label,
                            predictors_path, results_dir, figure_dir) {
    joined_df <- boot_summary %>%
        left_join(load_predictors(predictors_path), by = 'iso2')

    missing_predictors <- setdiff(UNIVERSALITY_PREDICTORS, colnames(joined_df))
    if (length(missing_predictors)) {
        stop(sprintf('Missing universality predictor(s): %s',
                     paste(missing_predictors, collapse = ', ')))
    }

    cor_result <- correlate_effect_with_predictors(joined_df)
    save_table(
        cor_result %>% mutate(across(where(is.factor), as.character)),
        file.path(results_dir,
                  sprintf('%s_predictor_correlations.csv', hypothesis_id))
    )

    bar_df <- joined_df %>%
        select(iso2, m_diff, ci_lower, ci_upper, region, region_colour,
               p_value, p_fdr) %>%
        mutate(
            bar_fill = if_else(iso2 == 'Tsimane', 'gray60', region_colour),
            region = if_else(iso2 == 'Tsimane', 'Tsimane', region),
            iso2 = fct_reorder(iso2, m_diff)
        )

    # Panel a of the consonance figure is Fig. 5a in the paper.
    if (hypothesis_id == '11_consonance') {
        save_source_data(
            bar_df %>% mutate(iso2 = as.character(iso2)) %>% arrange(m_diff),
            'Fig_5a'
        )
    }

    p_bar <- bar_df %>%
        ggplot(aes(x = iso2, y = m_diff, fill = bar_fill)) +
        geom_col(width = 0.7) +
        geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                      width = 0.3, linewidth = 0.2) +
        geom_hline(yintercept = 0, linewidth = 0.3) +
        scale_fill_identity() +
        labs(x = NULL, y = y_label) +
        theme(
            axis.text.x = element_text(size = 5, angle = 90, hjust = 1, vjust = 0.5),
            panel.grid.major.x = element_blank()
        )

    region_levels <- bar_df %>%
        group_by(region) %>%
        summarise(mean_m_diff = mean(m_diff, na.rm = TRUE), .groups = 'drop') %>%
        arrange(mean_m_diff) %>%
        pull(region)

    p_region <- bar_df %>%
        mutate(region = factor(region, levels = region_levels)) %>%
        ggplot(aes(region, m_diff, colour = bar_fill)) +
        geom_jitter(width = 0.1, size = 0.7, alpha = 0.6) +
        geom_boxplot(outlier.shape = NA, linewidth = 0.3) +
        scale_colour_identity() +
        labs(x = NULL, y = y_label) +
        coord_flip()

    p_cor <- cor_result %>%
        ggplot(aes(x = predictor_label, y = r)) +
        geom_hline(yintercept = 0, colour = 'gray50', linewidth = 0.3) +
        geom_col(width = 0.65, fill = 'gray80', colour = 'black', linewidth = 0.25) +
        geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                      width = 0.15, linewidth = 0.35) +
        coord_cartesian(ylim = c(-1, 1)) +
        labs(x = NULL, y = 'Pearson correlation with society effect') +
        theme(axis.text.x = element_text(angle = 35, hjust = 1))

    combined <- (
        (p_bar + p_region + plot_layout(widths = c(3, 1))) /
            p_cor +
            plot_layout(heights = c(1.35, 1)) +
            plot_annotation(tag_levels = 'a')
    )

    save_plot(
        file.path(figure_dir, hypothesis_id),
        plot = combined, size = 'full', height = 140
    )

    invisible(cor_result)
}


compile_universality_tables <- function(results_dir) {
    summary_files <- list.files(
        results_dir,
        pattern = '^[0-9]{2}_.+_summary[.]csv$',
        full.names = TRUE
    )
    if (!length(summary_files)) return(invisible(NULL))

    detailed <- map_dfr(summary_files, ~ read_csv(.x, show_col_types = FALSE)) %>%
        distinct(hypothesis_id, .keep_all = TRUE) %>%
        right_join(UNIVERSALITY_HYPOTHESES, by = 'hypothesis_id') %>%
        arrange(no)

    save_table(
        detailed,
        file.path(results_dir, 'universality_detailed_summary.csv')
    )

    paper <- detailed %>%
        transmute(
            no,
            candidate,
            reference,
            online = if_else(
                is.na(raw_rate), NA_character_,
                sprintf('%.0f%%', 100 * raw_rate)
            ),
            small_scale = case_when(
                !small_scale_applicable ~ NA,
                is.na(tsimane_p_value) ~ FALSE,
                TRUE ~ tsimane_p_value < 0.05
            )
        )
    save_table(paper, file.path(results_dir, 'universality_paper_table.csv'))
    # Fig. 4c (visual candidates) and Fig. 4d (auditory candidates).
    paper_sense <- paper %>%
        left_join(select(UNIVERSALITY_HYPOTHESES, no, modality), by = 'no')
    save_source_data(
        paper_sense %>% filter(modality %in% SENSE_MODALITIES$visual),
        'Fig_4c'
    )
    save_source_data(
        paper_sense %>% filter(modality %in% SENSE_MODALITIES$auditory),
        'Fig_4d'
    )
    invisible(list(detailed = detailed, paper = paper))
}


finalise_hypothesis <- function(boot_summary, hypothesis_id, y_label,
                                predictors_path, results_dir, figure_dir) {
    metadata <- get_hypothesis_metadata(hypothesis_id)
    adjusted <- add_fdr(boot_summary)
    adjusted <- adjusted %>%
        mutate(
            hypothesis_id = hypothesis_id,
            candidate = metadata$candidate,
            .before = iso2
        )

    save_table(
        adjusted,
        file.path(results_dir,
                  sprintf('%s_society_results.csv', hypothesis_id))
    )

    raw_agg <- aggregate_universality(adjusted, p_col = 'p_value')
    fdr_agg <- aggregate_universality(adjusted, p_col = 'p_fdr')
    tsimane <- adjusted %>% filter(iso2 == 'Tsimane')

    summary_row <- tibble(
        hypothesis_id = hypothesis_id,
        raw_n_sig = raw_agg$n_sig,
        n_online = raw_agg$n_total,
        raw_rate = raw_agg$rate,
        binom_p = raw_agg$binom_p,
        binom_ci_lower = raw_agg$binom_ci_lower,
        binom_ci_upper = raw_agg$binom_ci_upper,
        fdr_n_sig = fdr_agg$n_sig,
        fdr_rate = fdr_agg$rate,
        tsimane_effect = if (nrow(tsimane) == 1L) tsimane$m_diff else NA_real_,
        tsimane_p_value = if (nrow(tsimane) == 1L) tsimane$p_value else NA_real_,
        tsimane_p_value_two =
            if (nrow(tsimane) == 1L) tsimane$p_value_two else NA_real_
    )
    save_table(
        summary_row,
        file.path(results_dir,
                  sprintf('%s_summary.csv', hypothesis_id))
    )

    report_significance(adjusted)
    plot_comparison(
        adjusted,
        hypothesis_id = hypothesis_id,
        y_label = y_label,
        predictors_path = predictors_path,
        results_dir = results_dir,
        figure_dir = figure_dir
    )
    compile_universality_tables(results_dir)

    invisible(adjusted)
}


# -----------------------------------------------------------------------------
# High-level wrappers: collapse the 8-line {compare_boot -> summarise_boot ->
# report_significance -> plot_comparison} block into a single call.
# -----------------------------------------------------------------------------

#' Run a category-contrast universality test end-to-end.
#'
#' Caller is expected to have already attached a `category` column to `df`,
#' with values in `c(c1, c2)` for trials that belong to either category and
#' NA otherwise. Trials with a non-matching category are dropped.
#'
#' @param df Trial-level data with `iso2`, `participant_id`, `z_answer`,
#'   and a `category` column.
#' @param c1,c2 Names of the two categories to contrast.
#' @param label Human-readable label used in progress messages.
#' @param hypothesis_id Stable ID used for outputs under
#'   `results/06_universality/` and `figures/06_universality/`.
#' @param predictors_path Country-level predictor CSV.
#' @param results_dir Directory for statistical CSV outputs.
#' @param figure_dir Directory relative to `figures/` for plots.
#' @param expected_direction "positive" if c1 > c2 is the predicted direction,
#'   "negative" otherwise.
#' @param y_label Y-axis label for the bar / scatter plots. If NULL, defaults
#'   to "<c1> - <c2> Liking (Z-score)".
#' @param n_boot,n_parallel Bootstrap settings.
#' @param seed Base seed for deterministic participant resampling.
#' @return The boot summary tibble (invisibly).
run_category_test <- function(df, c1, c2, label, hypothesis_id,
                              predictors_path, results_dir, figure_dir,
                              expected_direction = 'positive',
                              y_label = NULL,
                              n_boot = BOOTSTRAP_N_DEFAULT, n_parallel = detect_cores(),
                              seed = BOOTSTRAP_SEED_DEFAULT) {
    df <- df %>% filter(category %in% c(c1, c2))

    message(sprintf('Running category test: %s vs. %s [%s]', c1, c2, label))
    boot_result <- compare_boot(df, method = 'category',
                                n_boot = n_boot, n_parallel = n_parallel,
                                seed = seed)
    boot_summary <- summarise_boot(boot_result, method = 'category',
                                   category1 = c1, category2 = c2,
                                   expected_direction = expected_direction)

    if (is.null(y_label)) y_label <- sprintf('%s - %s Liking (Z-score)', c1, c2)
    boot_summary <- finalise_hypothesis(
        boot_summary,
        hypothesis_id = hypothesis_id,
        y_label = y_label,
        predictors_path = predictors_path,
        results_dir = results_dir,
        figure_dir = figure_dir
    )

    invisible(boot_summary)
}


#' Run a correlation universality test end-to-end.
#'
#' Caller is expected to have attached a `predictor` column to `df` (the
#' continuous predictor that should correlate with `z_answer`).
run_correlation_test <- function(df, label, hypothesis_id,
                                 predictors_path, results_dir, figure_dir,
                                 expected_direction = 'positive',
                                 y_label = NULL,
                                 n_boot = BOOTSTRAP_N_DEFAULT, n_parallel = detect_cores(),
                                 seed = BOOTSTRAP_SEED_DEFAULT) {
    message(sprintf('Running correlation test [%s]', label))
    boot_result <- compare_boot(df, method = 'correlation',
                                n_boot = n_boot, n_parallel = n_parallel,
                                seed = seed)
    boot_summary <- summarise_boot(boot_result, method = 'correlation',
                                   expected_direction = expected_direction)

    if (is.null(y_label)) y_label <- 'Correlation (Fisher-z back-transformed)'
    boot_summary <- finalise_hypothesis(
        boot_summary,
        hypothesis_id = hypothesis_id,
        y_label = y_label,
        predictors_path = predictors_path,
        results_dir = results_dir,
        figure_dir = figure_dir
    )

    invisible(boot_summary)
}


#' Run a peak / trough neighbour test end-to-end.
#'
#' @param df Trial-level data with `iso2`, `participant_id`, `z_answer`,
#'   and the relational coordinate `coord_col`.
#' @param coord_col Name of the relational coordinate column on `df`.
#' @param target_r Target location(s) on the relational coordinate.
#' @param tol Half-width of the target window. Scalar or vector of length
#'   `length(target_r)`.
#' @param direction "peak" or "trough".
#' @param label Slug for saved files.
#' @param y_label Y-axis label for the bar / scatter plots. Defaults to a
#'   modality-agnostic phrasing.
#' @param predictors_path Country-level predictor CSV.
#' @param results_dir Directory for statistical CSV outputs.
#' @param figure_dir Directory relative to `figures/` for plots.
#' @param print_transform Function applied to window edges in the printed
#'   sanity-check table (e.g. `exp` for log-ratio coordinates).
#' @param print_unit String appended after each printed edge.
#' @param seed Base seed for deterministic participant resampling.
run_neighbour_test <- function(df, coord_col, target_r, tol,
                               direction, label, hypothesis_id,
                               predictors_path, results_dir, figure_dir,
                               y_label = NULL,
                               print_transform = identity,
                               print_unit = '',
                               n_boot = BOOTSTRAP_N_DEFAULT, n_parallel = detect_cores(),
                               seed = BOOTSTRAP_SEED_DEFAULT) {
    if (length(target_r) != 1L || length(tol) != 1L) {
        stop(paste(
            'run_neighbour_test requires one target and one tolerance.',
            'Pool symmetric coordinates before calling or use separate hypotheses.'
        ))
    }
    windows <- make_windows(target_r = target_r, tol = tol)
    print_windows(windows, transform = print_transform, unit = print_unit)

    message(sprintf('Running neighbour test (%s) [%s]', direction, label))
    boot_result <- neighbour_boot(df, coord_col = coord_col,
                                  windows = windows, direction = direction,
                                  n_boot = n_boot, n_parallel = n_parallel,
                                  seed = seed)
    boot_summary <- summarise_neighbour(boot_result)

    if (is.null(y_label)) {
        y_label <- if (direction == 'peak') 'Peak vs. flank (Z-score)'
                   else                     'Flank vs. trough (Z-score)'
    }
    boot_summary <- finalise_hypothesis(
        boot_summary,
        hypothesis_id = hypothesis_id,
        y_label = y_label,
        predictors_path = predictors_path,
        results_dir = results_dir,
        figure_dir = figure_dir
    )

    invisible(boot_summary)
}
