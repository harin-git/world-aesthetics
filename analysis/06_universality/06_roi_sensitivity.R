#' Evaluate sensitivity to restricted and relaxed hypothesis regions.
#'
#' Reuses primary society results and rerun each localized hypothesis
#' with region widths or thresholds shifted by 25%.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#'   - results/06_universality/*_society_results.csv
#' Outputs:
#'   - results/06_universality/roi_sensitivity_*.csv
#'   - figures/06_universality/roi_sensitivity_*

source('analysis/util/setup.R')
source('analysis/06_universality/_regions.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
RESULTS_DIR <- 'results/06_universality'
FIGURE_DIR <- '06_universality'
N_BOOT <- BOOTSTRAP_N_DEFAULT
N_CORES <- detect_cores()
SEED <- BOOTSTRAP_SEED_DEFAULT
SETTINGS <- c('restricted', 'primary', 'relaxed')


########################################################
# DATA
########################################################

experiment_data <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(!is.na(z_answer))

shape <- experiment_data %>%
    filter(type == 'shape') %>%
    add_relation('shape', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'log_ratio') %>%
    mutate(abs_log_ratio = abs(log_ratio))

curve <- experiment_data %>%
    filter(type == 'curvature')

colour <- experiment_data %>%
    filter(type == 'colour')

chord <- experiment_data %>%
    filter(type == 'chord') %>%
    add_relation('chord', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'interval')

melody <- experiment_data %>%
    filter(type == 'melody') %>%
    add_relation('melody', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'interval')


########################################################
# ROI DEFINITIONS
########################################################

get_config <- function(hypothesis_id, setting) {
    config <- ROI_SENSITIVITY_SETTINGS %>%
        filter(
            .data$hypothesis_id == !!hypothesis_id,
            as.character(.data$setting) == !!setting
        )
    if (nrow(config) != 1L) {
        stop(sprintf('Expected one sensitivity config for %s/%s.',
                     hypothesis_id, setting))
    }
    config
}


define_analysis <- function(hypothesis_id, setting) {
    config <- get_config(hypothesis_id, setting)
    value <- config$parameter_value

    if (hypothesis_id == '01_square') {
        return(list(
            kind = 'neighbour', data = shape, coord_col = 'log_ratio',
            target_r = UNIVERSALITY_REGIONS$shape$square_target,
            tolerance = value, direction = 'peak'
        ))
    }
    if (hypothesis_id == '02_golden_ratio') {
        return(list(
            kind = 'neighbour', data = shape, coord_col = 'abs_log_ratio',
            target_r = UNIVERSALITY_REGIONS$shape$golden_target,
            tolerance = value, direction = 'peak'
        ))
    }

    if (hypothesis_id == '05_curve_straight') {
        analysis_data <- curve %>%
            mutate(category = if_else(
                abs(stim1) < value & abs(stim2) < value,
                'Straight', 'Curve'
            ))
        return(list(
            kind = 'category', data = analysis_data,
            c1 = 'Curve', c2 = 'Straight', expected_direction = 'positive'
        ))
    }
    if (hypothesis_id == '06_s_curve') {
        analysis_data <- curve %>%
            mutate(category = case_when(
                stim1 > value & stim2 < -value ~ 'S-shape',
                stim1 < -value & stim2 > value ~ 'S-shape',
                TRUE ~ 'No S-shape'
            ))
        return(list(
            kind = 'category', data = analysis_data,
            c1 = 'S-shape', c2 = 'No S-shape',
            expected_direction = 'positive'
        ))
    }
    if (hypothesis_id == '07_c_curve') {
        analysis_data <- curve %>%
            mutate(category = case_when(
                stim1 < -value & stim2 < -value ~ 'C-shape',
                stim1 > value & stim2 > value ~ 'C-shape',
                TRUE ~ 'No C-shape'
            ))
        return(list(
            kind = 'category', data = analysis_data,
            c1 = 'C-shape', c2 = 'No C-shape',
            expected_direction = 'positive'
        ))
    }
    if (hypothesis_id %in% c('09_blue', '10_mud_colour')) {
        target <- if (hypothesis_id == '09_blue') 'Target' else 'Mud colour'
        comparator <- if (hypothesis_id == '09_blue') 'Not Target' else 'Not Mud colour'
        analysis_data <- colour %>%
            mutate(category = if_else(
                (stim1 > config$lower & stim1 < config$upper) |
                    (stim2 > config$lower & stim2 < config$upper),
                target, comparator
            ))
        return(list(
            kind = 'category', data = analysis_data,
            c1 = if (hypothesis_id == '09_blue') target else comparator,
            c2 = if (hypothesis_id == '09_blue') comparator else target,
            expected_direction = 'positive'
        ))
    }
    if (hypothesis_id == '11_consonance') {
        tol <- value
        consonant <- UNIVERSALITY_REGIONS$chord$consonant
        dissonant <- UNIVERSALITY_REGIONS$chord$dissonant
        in_consonant <- vapply(
            chord$interval,
            \(x) any(abs(x - consonant) <= tol),
            logical(1)
        )
        in_dissonant <- vapply(
            chord$interval,
            \(x) any(abs(x - dissonant) <= tol),
            logical(1)
        )
        if (any(in_consonant & in_dissonant)) {
            stop(sprintf(
                'Consonance and dissonance ROIs overlap at tolerance %.4f.', tol
            ))
        }
        analysis_data <- chord %>%
            mutate(category = case_when(
                in_consonant ~ 'Consonance',
                in_dissonant ~ 'Dissonance',
                TRUE ~ NA_character_
            ))
        return(list(
            kind = 'category', data = analysis_data,
            c1 = 'Consonance', c2 = 'Dissonance',
            expected_direction = 'positive'
        ))
    }
    if (hypothesis_id == '12_equal_temperament') {
        tol <- value
        equal_temperament <- UNIVERSALITY_REGIONS$chord$equal_temperament
        analysis_data <- chord %>%
            mutate(category = if_else(
                vapply(
                    interval,
                    \(x) any(abs(x - equal_temperament) <= tol),
                    logical(1)
                ),
                '12-Tone', 'Non 12-Tone'
            ))
        return(list(
            kind = 'category', data = analysis_data,
            c1 = '12-Tone', c2 = 'Non 12-Tone',
            expected_direction = 'positive'
        ))
    }
    if (hypothesis_id == '13_small_intervals') {
        analysis_data <- melody %>%
            mutate(category = case_when(
                abs(interval) > UNIVERSALITY_REGIONS$melody$minimum_interval &
                    abs(interval) <= value ~ 'small',
                abs(interval) > value ~ 'large',
                TRUE ~ NA_character_
            ))
        return(list(
            kind = 'category', data = analysis_data,
            c1 = 'small', c2 = 'large', expected_direction = 'positive'
        ))
    }

    stop(sprintf('No sensitivity analysis definition for %s.', hypothesis_id))
}


########################################################
# COVERAGE
########################################################

coverage_from_categories <- function(analysis, hypothesis_id, setting) {
    if (analysis$kind == 'neighbour') {
        classified <- classify_trials(
            analysis$data,
            analysis$coord_col,
            make_windows(analysis$target_r, analysis$tolerance)
        )
        target_levels <- 'target'
        comparator_levels <- c('left_neighbour', 'right_neighbour')
    } else {
        classified <- analysis$data %>%
            filter(category %in% c(analysis$c1, analysis$c2))
        target_levels <- analysis$c1
        comparator_levels <- analysis$c2
    }

    available <- analysis$data %>%
        group_by(iso2) %>%
        summarise(
            n_available_trials = n(),
            n_available_participants = n_distinct(participant_id),
            .groups = 'drop'
        )

    participant_coverage <- classified %>%
        group_by(iso2, participant_id) %>%
        summarise(
            target_trials = sum(category %in% target_levels),
            comparator_trials = sum(category %in% comparator_levels),
            .groups = 'drop'
        ) %>%
        group_by(iso2) %>%
        summarise(
            n_exposed_participants = n(),
            n_target_participants = sum(target_trials > 0),
            n_comparator_participants = sum(comparator_trials > 0),
            median_target_trials_exposed =
                median(target_trials[target_trials > 0]),
            median_comparator_trials_exposed =
                median(comparator_trials[comparator_trials > 0]),
            .groups = 'drop'
        )

    trial_coverage <- classified %>%
        group_by(iso2) %>%
        summarise(
            n_classified_trials = n(),
            n_target_trials = sum(category %in% target_levels),
            n_comparator_trials = sum(category %in% comparator_levels),
            n_left_trials = if ('left_neighbour' %in% unique(category)) {
                sum(category == 'left_neighbour')
            } else {
                NA_integer_
            },
            n_right_trials = if ('right_neighbour' %in% unique(category)) {
                sum(category == 'right_neighbour')
            } else {
                NA_integer_
            },
            .groups = 'drop'
        )

    available %>%
        left_join(trial_coverage, by = 'iso2') %>%
        left_join(participant_coverage, by = 'iso2') %>%
        mutate(
            sparse_roi = n_target_trials < 5 | n_comparator_trials < 5 |
                (!is.na(n_left_trials) & (n_left_trials < 5 | n_right_trials < 5)),
            across(
                c(n_classified_trials, n_target_trials, n_comparator_trials,
                  n_exposed_participants, n_target_participants,
                  n_comparator_participants),
                ~ replace_na(.x, 0)
            ),
            classified_trial_rate = n_classified_trials / n_available_trials,
            target_participant_rate =
                n_target_participants / n_available_participants,
            comparator_participant_rate =
                n_comparator_participants / n_available_participants,
            hypothesis_id = hypothesis_id,
            setting = setting,
            .before = iso2
        )
}


########################################################
# BOOTSTRAP
########################################################

run_alternative <- function(analysis) {
    if (analysis$kind == 'neighbour') {
        neighbour_boot(
            analysis$data,
            coord_col = analysis$coord_col,
            windows = make_windows(analysis$target_r, analysis$tolerance),
            direction = analysis$direction,
            n_boot = N_BOOT,
            n_parallel = N_CORES,
            seed = SEED
        ) %>%
            summarise_neighbour()
    } else {
        analysis$data %>%
            filter(category %in% c(analysis$c1, analysis$c2)) %>%
            compare_boot(
                method = 'category',
                n_boot = N_BOOT,
                n_parallel = N_CORES,
                seed = SEED
            ) %>%
            summarise_boot(
                method = 'category',
                category1 = analysis$c1,
                category2 = analysis$c2,
                expected_direction = analysis$expected_direction
            )
    }
}


normalise_result <- function(result, config) {
    result %>%
        select(iso2, m_diff, ci_lower, ci_upper, p_value, p_value_two,
               n_boot_valid) %>%
        add_fdr() %>%
        mutate(
            hypothesis_id = config$hypothesis_id,
            setting = as.character(config$setting),
            parameter = config$parameter,
            parameter_value = config$parameter_value,
            lower = config$lower,
            upper = config$upper,
            is_primary = config$is_primary,
            .before = iso2
        )
}


hypothesis_ids <- unique(ROI_SENSITIVITY_SETTINGS$hypothesis_id)
society_results <- list()
coverage_results <- list()

for (hypothesis_id in hypothesis_ids) {
    for (setting in SETTINGS) {
        message(sprintf('ROI sensitivity: %s [%s]', hypothesis_id, setting))
        config <- get_config(hypothesis_id, setting)
        analysis <- define_analysis(hypothesis_id, setting)

        result <- if (setting == 'primary') {
            read_csv(
                file.path(
                    RESULTS_DIR,
                    sprintf('%s_society_results.csv', hypothesis_id)
                ),
                show_col_types = FALSE
            )
        } else {
            run_alternative(analysis)
        }

        key <- paste(hypothesis_id, setting, sep = '__')
        society_results[[key]] <- normalise_result(result, config)
        coverage_results[[key]] <- coverage_from_categories(
            analysis, hypothesis_id, setting
        )
    }
}

society_results <- bind_rows(society_results) %>%
    mutate(setting = factor(setting, levels = SETTINGS))

coverage_results <- bind_rows(coverage_results) %>%
    left_join(
        ROI_SENSITIVITY_SETTINGS %>%
            mutate(setting = as.character(setting)) %>%
            select(hypothesis_id, setting, parameter, parameter_value,
                   lower, upper, is_primary),
        by = c('hypothesis_id', 'setting')
    ) %>%
    mutate(setting = factor(setting, levels = SETTINGS))


########################################################
# STABILITY AND AGGREGATE SUMMARIES
########################################################

primary_reference <- society_results %>%
    filter(setting == 'primary') %>%
    select(
        hypothesis_id, iso2,
        primary_effect = m_diff,
        primary_significant_raw = significant_raw,
        primary_significant_fdr = significant_fdr
    )

society_results <- society_results %>%
    left_join(primary_reference, by = c('hypothesis_id', 'iso2')) %>%
    mutate(
        effect_change_from_primary = m_diff - primary_effect,
        raw_classification_matches_primary =
            significant_raw == primary_significant_raw,
        fdr_classification_matches_primary =
            significant_fdr == primary_significant_fdr
    )

summarise_setting <- function(df, keys) {
    raw <- aggregate_universality(df, p_col = 'p_value')
    fdr <- aggregate_universality(df, p_col = 'p_fdr')
    online <- df %>% filter(iso2 != 'Tsimane')
    tsimane <- df %>% filter(iso2 == 'Tsimane')

    tibble(
        parameter = first(df$parameter),
        parameter_value = first(df$parameter_value),
        lower = first(df$lower),
        upper = first(df$upper),
        is_primary = first(df$is_primary),
        raw_n_sig = raw$n_sig,
        n_online = raw$n_total,
        raw_rate = raw$rate,
        binom_p = raw$binom_p,
        binom_ci_lower = raw$binom_ci_lower,
        binom_ci_upper = raw$binom_ci_upper,
        fdr_n_sig = fdr$n_sig,
        fdr_rate = fdr$rate,
        median_effect = median(online$m_diff, na.rm = TRUE),
        median_abs_effect_change =
            median(abs(online$effect_change_from_primary), na.rm = TRUE),
        effect_correlation_with_primary = suppressWarnings(
            cor(online$m_diff, online$primary_effect, use = 'complete.obs')
        ),
        raw_classification_agreement = mean(
            online$raw_classification_matches_primary, na.rm = TRUE
        ),
        fdr_classification_agreement = mean(
            online$fdr_classification_matches_primary, na.rm = TRUE
        ),
        tsimane_effect =
            if (nrow(tsimane) == 1L) tsimane$m_diff else NA_real_,
        tsimane_p_value =
            if (nrow(tsimane) == 1L) tsimane$p_value else NA_real_
    )
}

sensitivity_summary <- society_results %>%
    mutate(setting = as.character(setting)) %>%
    group_by(hypothesis_id, setting) %>%
    group_modify(summarise_setting) %>%
    ungroup() %>%
    left_join(
        UNIVERSALITY_HYPOTHESES %>% select(hypothesis_id, no, candidate),
        by = 'hypothesis_id'
    ) %>%
    mutate(setting = factor(setting, levels = SETTINGS)) %>%
    arrange(no, setting)


########################################################
# SAVE TABLES
########################################################

save_table(
    society_results %>% mutate(setting = as.character(setting)),
    file.path(RESULTS_DIR, 'roi_sensitivity_society_results.csv')
)
save_table(
    sensitivity_summary %>% mutate(setting = as.character(setting)),
    file.path(RESULTS_DIR, 'roi_sensitivity_summary.csv')
)
save_table(
    coverage_results %>% mutate(setting = as.character(setting)),
    file.path(RESULTS_DIR, 'roi_sensitivity_coverage.csv')
)


########################################################
# SUPPLEMENTARY FIGURES
########################################################

plot_summary <- sensitivity_summary %>%
    mutate(candidate = fct_reorder(candidate, no))

p_raw <- plot_summary %>%
    ggplot(aes(setting, raw_rate, group = candidate)) +
    geom_errorbar(
        aes(ymin = binom_ci_lower, ymax = binom_ci_upper),
        width = 0.12, linewidth = 0.3
    ) +
    geom_line(linewidth = 0.35) +
    geom_point(size = 1.4) +
    facet_wrap(~ candidate, ncol = 5) +
    scale_y_continuous(
        labels = scales::label_percent(accuracy = 1),
        limits = c(0, 1)
    ) +
    labs(x = NULL, y = 'Online societies with raw P < 0.05') +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))

p_fdr <- plot_summary %>%
    ggplot(aes(setting, fdr_rate, group = candidate)) +
    geom_line(linewidth = 0.35) +
    geom_point(size = 1.4, shape = 17) +
    facet_wrap(~ candidate, ncol = 5) +
    scale_y_continuous(
        labels = scales::label_percent(accuracy = 1),
        limits = c(0, 1)
    ) +
    labs(x = NULL, y = 'Online societies with BH q < 0.05') +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))

summary_figure <- p_raw / p_fdr +
    plot_annotation(tag_levels = 'a')

save_plot(
    file.path(FIGURE_DIR, 'roi_sensitivity_summary'),
    plot = summary_figure,
    size = 'full',
    height = 150
)

effect_plot_data <- society_results %>%
    filter(iso2 != 'Tsimane') %>%
    left_join(
        UNIVERSALITY_HYPOTHESES %>% select(hypothesis_id, no, candidate),
        by = 'hypothesis_id'
    ) %>%
    mutate(candidate = fct_reorder(candidate, no))

p_effect <- effect_plot_data %>%
    ggplot(aes(setting, m_diff)) +
    geom_hline(yintercept = 0, colour = 'gray60', linewidth = 0.25) +
    geom_boxplot(outlier.shape = NA, width = 0.55, linewidth = 0.3) +
    geom_jitter(width = 0.08, size = 0.25, alpha = 0.25) +
    facet_wrap(~ candidate, ncol = 5, scales = 'free_y') +
    labs(x = NULL, y = 'Society effect') +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))

p_agreement <- plot_summary %>%
    filter(setting != 'primary') %>%
    ggplot(aes(setting, raw_classification_agreement)) +
    geom_col(width = 0.6, fill = 'gray75', colour = 'black', linewidth = 0.25) +
    facet_wrap(~ candidate, ncol = 5) +
    scale_y_continuous(
        labels = scales::label_percent(accuracy = 1),
        limits = c(0, 1)
    ) +
    labs(x = NULL, y = 'Raw significance classification matching primary') +
    theme(axis.text.x = element_text(angle = 35, hjust = 1))

effects_figure <- p_effect / p_agreement +
    plot_annotation(tag_levels = 'a')

save_plot(
    file.path(FIGURE_DIR, 'roi_sensitivity_effects'),
    plot = effects_figure,
    size = 'full',
    height = 160
)

