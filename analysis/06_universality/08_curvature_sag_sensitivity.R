#' Re-test curvature hypotheses with geometric (sag-based) regions.
#'
#' Method: The primary curvature regions are boxes on the two Bezier
#' control-point displacements. Those boxes do not match S- and C-shaped
#' curves on visible curvature, because equal displacements give a maximum
#' sag of 0.75 |d| while opposite displacements give lobes of only
#' |d| * sqrt(3) / 6. Vision research identifies sag, the maximum deviation
#' from the chord, as the best cue for curvature discrimination, and its
#' ratio to chord length as a scale-invariant measure (Foster et al., 1993;
#' Whitaker & McGraw, 1998). This sensitivity analysis therefore classifies
#' each rendered curve by its maximum deviation from straightness, expressed
#' as a percentage of the 100-unit chord, and by whether it has a visible
#' inflection.
#'
#'   - Low curvature: maximum deviation below 2%, 3% or 4% of the chord.
#'   - S-shape: an inflection whose smaller lobe deviates at least 2.5% of
#'     the chord, with maximum deviation at least 12.5%, 10% or 7.5%.
#'   - C-shape: no such visible inflection, same maximum-deviation cut-offs.
#'
#' S and C categories therefore share one curvature-magnitude threshold.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#' Outputs:
#'   - results/06_universality/curvature_sag_sensitivity_society_results.csv
#'   - results/06_universality/curvature_sag_sensitivity_summary.csv
#'   - results/06_universality/curvature_sag_sensitivity_coverage.csv

source('analysis/util/setup.R')
source('analysis/06_universality/_regions.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
RESULTS_DIR <- 'results/06_universality'
N_BOOT <- BOOTSTRAP_N_DEFAULT
N_CORES <- detect_cores()
SEED <- BOOTSTRAP_SEED_DEFAULT

STRAIGHT_THRESHOLDS <- c(restricted = 2, central = 3, relaxed = 4)
SHAPE_THRESHOLDS <- c(restricted = 12.5, central = 10, relaxed = 7.5)
MINOR_LOBE_MIN <- 2.5


########################################################
# GEOMETRY
########################################################

#' Maximum deviation and lobe sizes of the rendered cubic Bezier curve.
#'
#' The curve runs from (50, 0) to (50, 100) with control points
#' (50 + a, 25) and (50 + b, 75), so its horizontal deviation from the
#' vertical chord is 3 t (1 - t) ((1 - t) a + t b). Values are percentages
#' of the 100-unit chord.
curve_geometry <- function(a, b, n_grid = 401L, chunk = 50000L) {
    t <- seq(0, 1, length.out = n_grid)
    w1 <- 3 * t * (1 - t)^2
    w2 <- 3 * t^2 * (1 - t)
    out <- vector('list', ceiling(length(a) / chunk))
    for (i in seq_along(out)) {
        idx <- ((i - 1L) * chunk + 1L):min(i * chunk, length(a))
        x <- outer(w1, a[idx]) + outer(w2, b[idx])
        pos <- pmax(apply(x, 2, max), 0)
        neg <- pmax(-apply(x, 2, min), 0)
        out[[i]] <- tibble(
            max_dev = pmax(pos, neg),
            minor_lobe = pmin(pos, neg)
        )
    }
    bind_rows(out)
}


########################################################
# DATA
########################################################

curve <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(type == 'curvature', !is.na(z_answer))

curve <- bind_cols(curve, curve_geometry(curve$stim1, curve$stim2)) %>%
    mutate(inflected = minor_lobe >= MINOR_LOBE_MIN)


########################################################
# DEFINITIONS
########################################################

define_sag <- function(hypothesis_id, setting) {
    if (hypothesis_id == '05_curve_straight') {
        thr <- STRAIGHT_THRESHOLDS[[setting]]
        return(list(
            threshold = thr,
            data = curve %>%
                mutate(category = if_else(max_dev < thr, 'Straight', 'Curve')),
            c1 = 'Curve', c2 = 'Straight'
        ))
    }
    thr <- SHAPE_THRESHOLDS[[setting]]
    if (hypothesis_id == '06_s_curve') {
        return(list(
            threshold = thr,
            data = curve %>%
                mutate(category = if_else(inflected & max_dev >= thr,
                                          'S-shape', 'No S-shape')),
            c1 = 'S-shape', c2 = 'No S-shape'
        ))
    }
    if (hypothesis_id == '07_c_curve') {
        return(list(
            threshold = thr,
            data = curve %>%
                mutate(category = if_else(!inflected & max_dev >= thr,
                                          'C-shape', 'No C-shape')),
            c1 = 'C-shape', c2 = 'No C-shape'
        ))
    }
    stop(sprintf('No sag definition for %s.', hypothesis_id))
}


########################################################
# BOOTSTRAP
########################################################

hypothesis_ids <- c('05_curve_straight', '06_s_curve', '07_c_curve')
settings <- names(STRAIGHT_THRESHOLDS)
society_results <- list()
coverage_results <- list()

for (hypothesis_id in hypothesis_ids) {
    for (setting in settings) {
        message(sprintf('Sag sensitivity: %s [%s]', hypothesis_id, setting))
        def <- define_sag(hypothesis_id, setting)

        result <- def$data %>%
            compare_boot(method = 'category', n_boot = N_BOOT,
                         n_parallel = N_CORES, seed = SEED) %>%
            summarise_boot(method = 'category', category1 = def$c1,
                           category2 = def$c2,
                           expected_direction = 'positive') %>%
            select(iso2, m_diff, ci_lower, ci_upper, p_value, p_value_two,
                   n_boot_valid) %>%
            add_fdr() %>%
            mutate(hypothesis_id = hypothesis_id, setting = setting,
                   threshold_pct_chord = def$threshold, .before = iso2)

        key <- paste(hypothesis_id, setting, sep = '__')
        society_results[[key]] <- result
        coverage_results[[key]] <- def$data %>%
            group_by(iso2) %>%
            summarise(
                n_trials = n(),
                n_target_trials = sum(category == def$c1),
                n_comparator_trials = sum(category == def$c2),
                n_target_participants =
                    n_distinct(participant_id[category == def$c1]),
                .groups = 'drop'
            ) %>%
            mutate(hypothesis_id = hypothesis_id, setting = setting,
                   threshold_pct_chord = def$threshold, .before = iso2)
    }
}

society_results <- bind_rows(society_results)
coverage_results <- bind_rows(coverage_results)

summary_table <- society_results %>%
    group_by(hypothesis_id, setting, threshold_pct_chord) %>%
    group_modify(\(df, keys) {
        raw <- aggregate_universality(df, p_col = 'p_value')
        fdr <- aggregate_universality(df, p_col = 'p_fdr')
        tsimane <- df %>% filter(iso2 == 'Tsimane')
        tibble(
            raw_n_sig = raw$n_sig,
            n_online = raw$n_total,
            raw_rate = raw$rate,
            fdr_n_sig = fdr$n_sig,
            median_effect = median(df$m_diff[df$iso2 != 'Tsimane'],
                                   na.rm = TRUE),
            tsimane_effect =
                if (nrow(tsimane) == 1L) tsimane$m_diff else NA_real_,
            tsimane_p_value =
                if (nrow(tsimane) == 1L) tsimane$p_value else NA_real_
        )
    }) %>%
    ungroup() %>%
    mutate(setting = factor(setting, levels = settings)) %>%
    arrange(hypothesis_id, setting) %>%
    mutate(setting = as.character(setting))

save_table(society_results,
           file.path(RESULTS_DIR,
                     'curvature_sag_sensitivity_society_results.csv'))
save_table(summary_table,
           file.path(RESULTS_DIR, 'curvature_sag_sensitivity_summary.csv'))
save_table(coverage_results,
           file.path(RESULTS_DIR, 'curvature_sag_sensitivity_coverage.csv'))

print(summary_table)
message('Curvature sag sensitivity complete.')
