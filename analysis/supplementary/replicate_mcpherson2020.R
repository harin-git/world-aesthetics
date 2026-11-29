#' Replicate McPherson et al. (2020) interval-preference profiles.
#'
#' The published no-header matrices contain one participant per row and one
#' interval per column. We compare their online sample with our US and Canadian
#' samples, and their Bolivian Tsimane sample with our Tsimane sample.
#'
#' Inputs:
#'   - data/replication_data/mcpherson2020/Fig4bOnline.csv
#'   - data/replication_data/mcpherson2020/Fig3fBolivia.csv
#'   - data/public/ratings/online_tsimane_ratings.csv
#' Outputs:
#'   - results/extra_replications/mcpherson2020_interval_summaries.csv
#'   - results/extra_replications/mcpherson2020_profile_correlations.csv
#'   - figures/extra_replications/mcpherson2020.png

source('analysis/util/setup.R')

REFERENCE_ONLINE_PATH <- 'data/replication_data/mcpherson2020/Fig4bOnline.csv'
REFERENCE_TSIMANE_PATH <- 'data/replication_data/mcpherson2020/Fig3fBolivia.csv'
PROJECT_DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
SUMMARY_PATH <- 'results/extra_replications/mcpherson2020_interval_summaries.csv'
CORRELATION_PATH <- 'results/extra_replications/mcpherson2020_profile_correlations.csv'
FIGURE_PATH <- 'extra_replications/mcpherson2020'

ONLINE_INTERVALS <- 0:14
TSIMANE_INTERVALS <- c(0, 2, 4, 5, 6, 7, 11, 12, 13)
INTERVAL_TOLERANCE <- 0.25
INTERVAL_LABELS <- c(
    '0' = 'U', '1' = 'm2', '2' = 'M2', '3' = 'm3', '4' = 'M3',
    '5' = 'P4', '6' = 'TT', '7' = 'P5', '8' = 'm6', '9' = 'M6',
    '10' = 'm7', '11' = 'M7', '12' = 'Oct', '13' = 'm9', '14' = 'M9'
)
CONSONANT_INTERVALS <- c(3, 4, 5, 7, 8, 9, 12)
DISSONANT_INTERVALS <- c(1, 2, 6, 10, 11, 13, 14)
INTERVAL_COLOURS <- c(
    Unison = 'grey75',
    Consonant = COLOUR_PALETTE[2],
    Dissonant = COLOUR_PALETTE[1]
)


########################################################
# HELPERS
########################################################
read_reference_matrix <- function(path, intervals, source, comparison) {
    matrix_data <- read_csv(
        path,
        col_names = FALSE,
        col_types = cols(.default = col_double()),
        na = c('', 'NA'),
        show_col_types = FALSE
    )

    if (ncol(matrix_data) != length(intervals)) {
        stop(sprintf(
            '%s has %d columns; expected %d interval columns.',
            path, ncol(matrix_data), length(intervals)
        ))
    }

    names(matrix_data) <- as.character(intervals)

    matrix_data %>%
        mutate(participant_id = sprintf('%s_%03d', source, row_number())) %>%
        pivot_longer(
            cols = -participant_id,
            names_to = 'interval',
            values_to = 'participant_mean'
        ) %>%
        mutate(
            interval = as.numeric(interval),
            source = source,
            comparison = comparison,
            source_type = 'McPherson et al. (2020)',
            rating_scale = '4 point',
            n_trials = NA_integer_
        ) %>%
        select(
            comparison, source, source_type, rating_scale, participant_id,
            interval, participant_mean, n_trials
        )
}

nearest_interval <- function(x, targets, tolerance = INTERVAL_TOLERANCE) {
    map_dbl(x, function(value) {
        if (is.na(value)) {
            return(NA_real_)
        }
        distance <- abs(targets - value)
        nearest <- which.min(distance)
        if (distance[nearest] <= tolerance) targets[nearest] else NA_real_
    })
}

summarise_intervals <- function(data) {
    data %>%
        filter(!is.na(participant_mean)) %>%
        group_by(comparison, source, source_type, rating_scale, interval) %>%
        summarise(
            n_participants = n(),
            mean_rating = mean(participant_mean),
            sd_rating = sd(participant_mean),
            se_rating = sd_rating / sqrt(n_participants),
            ci_half_width = if_else(
                n_participants > 1,
                qt(0.975, df = n_participants - 1) * se_rating,
                NA_real_
            ),
            ci_lower = mean_rating - ci_half_width,
            ci_upper = mean_rating + ci_half_width,
            .groups = 'drop'
        ) %>%
        mutate(
            interval_label = unname(INTERVAL_LABELS[as.character(interval)]),
            interval_category = case_when(
                interval == 0 ~ 'Unison',
                interval %in% CONSONANT_INTERVALS ~ 'Consonant',
                interval %in% DISSONANT_INTERVALS ~ 'Dissonant'
            ),
            interval_tolerance = if_else(
                source_type == 'Our',
                INTERVAL_TOLERANCE,
                NA_real_
            )
        ) %>%
        select(
            comparison, source, source_type, rating_scale, interval,
            interval_label, interval_category, interval_tolerance,
            n_participants, mean_rating, sd_rating, se_rating,
            ci_lower, ci_upper
        ) %>%
        arrange(comparison, source_type, interval)
}

align_profiles <- function(summary_data, comparison, reference_source, our_source) {
    reference <- summary_data %>%
        filter(source == reference_source) %>%
        select(
            interval, interval_label, interval_category,
            reference_mean = mean_rating,
            reference_ci_lower = ci_lower,
            reference_ci_upper = ci_upper
        )

    ours <- summary_data %>%
        filter(source == our_source) %>%
        select(
            interval,
            our_mean = mean_rating,
            our_ci_lower = ci_lower,
            our_ci_upper = ci_upper
        )

    inner_join(reference, ours, by = 'interval') %>%
        mutate(comparison = comparison, .before = 1)
}

profile_correlation <- function(aligned_data, reference_source, our_source,
                                reference_scale, our_scale) {
    pearson_r <- cor(
        aligned_data$reference_mean,
        aligned_data$our_mean,
        method = 'pearson'
    )

    tibble(
        comparison = first(aligned_data$comparison),
        reference_source = reference_source,
        our_source = our_source,
        reference_rating_scale = reference_scale,
        our_rating_scale = our_scale,
        n_intervals = nrow(aligned_data),
        pearson_r = pearson_r,
        p = cor.test(aligned_data$reference_mean, aligned_data$our_mean,
                     method = 'pearson')$p.value,
        correlation_interpretation =
            'descriptive correlation of aligned interval means'
    )
}

plot_profile <- function(data, title, scale_limits = NULL,
                         show_legend = FALSE) {
    breaks <- sort(unique(data$interval))

    p <- ggplot(
        data,
        aes(x = interval, y = mean_rating, fill = interval_category)
    ) +
        geom_col(width = 0.8, colour = 'white', linewidth = 0.2) +
        geom_errorbar(
            aes(ymin = ci_lower, ymax = ci_upper),
            colour = 'black',
            width = 0.15,
            linewidth = 0.3
        ) +
        scale_fill_manual(
            values = INTERVAL_COLOURS,
            breaks = names(INTERVAL_COLOURS),
            name = NULL
        ) +
        scale_x_continuous(
            breaks = breaks,
            labels = unname(INTERVAL_LABELS[as.character(breaks)])
        ) +
        labs(
            title = title,
            x = '',
            y = sprintf('Mean rating (%s)', first(data$rating_scale))
        ) +
        theme(
            legend.position = if (show_legend) 'top' else 'none',
            legend.direction = 'horizontal'
        )

    if (is.null(scale_limits)) {
        p <- p +
            scale_y_continuous(
                limits = c(0, max(data$ci_upper) * 1.08),
                expand = expansion(mult = c(0, 0))
            )
    } else {
        p <- p +
            scale_y_continuous(breaks = seq(0, 4, by = 1)) +
            coord_cartesian(ylim = scale_limits)
    }

    p
}

plot_correlation <- function(data, correlation, title, x_label, y_label) {
    ggplot(
        data,
        aes(
            x = reference_mean,
            y = our_mean,
            colour = interval_category
        )
    ) +
        geom_errorbar(
            aes(ymin = our_ci_lower, ymax = our_ci_upper),
            width = 0,
            linewidth = 0.3
        ) +
        geom_errorbar(
            aes(
                xmin = reference_ci_lower,
                xmax = reference_ci_upper
            ),
            orientation = 'y',
            width = 0,
            linewidth = 0.3
        ) +
        geom_smooth(
            aes(group = 1),
            method = 'lm',
            formula = y ~ x,
            se = FALSE,
            colour = 'grey45',
            linewidth = 0.45
        ) +
        geom_point(
            shape = 21,
            size = 2,
            stroke = 0.35,
            fill = 'white'
        ) +
        geom_label(
            aes(label = interval_label),
            fill = 'white',
            size = 2,
            linewidth = 0.2,
            show.legend = FALSE
        ) +
        scale_colour_manual(values = INTERVAL_COLOURS, guide = 'none') +
        labs(
            title = sprintf('%s\nPearson r = %.2f', title, correlation$pearson_r),
            x = x_label,
            y = y_label
        ) +
        expand_limits(
            x = range(data$reference_mean) + c(-0.08, 0.08),
            y = range(data$our_mean) + c(-0.15, 0.15)
        )
}


########################################################
# PARTICIPANT-LEVEL INTERVAL MEANS
########################################################
reference_online <- read_reference_matrix(
    REFERENCE_ONLINE_PATH,
    ONLINE_INTERVALS,
    source = 'Reference online',
    comparison = 'Online'
)

reference_tsimane <- read_reference_matrix(
    REFERENCE_TSIMANE_PATH,
    TSIMANE_INTERVALS,
    source = 'Reference Tsimane',
    comparison = 'Tsimane'
)

project_chords <- load_experiment_data(
    PROJECT_DATA_PATH,
    modalities = 'chord',
    columns = c(
        'iso2', 'type', 'participant_id', 'failed', 'failed_reason',
        'answer', 'stim1', 'stim2', 'answer_scale_min', 'answer_scale_max'
    ),
    exclude_failed = TRUE
) %>%
    filter(
        iso2 %in% c('US', 'CA', 'Tsimane'),
        !is.na(answer),
        !is.na(stim1),
        !is.na(stim2)
    ) %>%
    mutate(
        comparison = if_else(iso2 == 'Tsimane', 'Tsimane', 'Online'),
        source = if_else(iso2 == 'Tsimane', 'Our Tsimane', 'Our US + Canada'),
        rating_scale = if_else(iso2 == 'Tsimane', '1–4', '1–7'),
        raw_interval = abs(stim1 - stim2),
        interval = if_else(
            comparison == 'Tsimane',
            nearest_interval(raw_interval, TSIMANE_INTERVALS),
            nearest_interval(raw_interval, ONLINE_INTERVALS)
        )
    ) %>%
    filter(!is.na(interval))

observed_scales <- project_chords %>%
    distinct(comparison, answer_scale_min, answer_scale_max)
expected_scales <- tribble(
    ~comparison, ~answer_scale_min, ~answer_scale_max,
    'Online', 1, 7,
    'Tsimane', 1, 4
)
if (nrow(anti_join(observed_scales, expected_scales, by = names(expected_scales))) > 0) {
    stop('Unexpected rating scale in the World Aesthetics chord data.')
}

project_participant_means <- project_chords %>%
    group_by(comparison, source, rating_scale, participant_id, interval) %>%
    summarise(
        participant_mean = mean(answer),
        n_trials = n(),
        .groups = 'drop'
    ) %>%
    mutate(source_type = 'World Aesthetics', .after = source) %>%
    select(
        comparison, source, source_type, rating_scale, participant_id,
        interval, participant_mean, n_trials
    )

participant_means <- bind_rows(
    reference_online,
    reference_tsimane,
    project_participant_means
)


########################################################
# INTERVAL SUMMARIES AND ALIGNED PROFILE CORRELATIONS
########################################################
interval_summaries <- summarise_intervals(participant_means)

online_aligned <- align_profiles(
    interval_summaries,
    comparison = 'Online',
    reference_source = 'Reference online',
    our_source = 'Our US + Canada'
)
tsimane_aligned <- align_profiles(
    interval_summaries,
    comparison = 'Tsimane',
    reference_source = 'Reference Tsimane',
    our_source = 'Our Tsimane'
)

online_correlation <- profile_correlation(
    online_aligned,
    reference_source = 'Reference online',
    our_source = 'Our US + Canada',
    reference_scale = '1–4',
    our_scale = '1–7'
)
tsimane_correlation <- profile_correlation(
    tsimane_aligned,
    reference_source = 'Reference Tsimane',
    our_source = 'Our Tsimane',
    reference_scale = '1–4',
    our_scale = '1–4'
)
profile_correlations <- bind_rows(online_correlation, tsimane_correlation)

save_table(interval_summaries, SUMMARY_PATH)
save_table(profile_correlations, CORRELATION_PATH)


########################################################
# FIGURE
########################################################
reference_online_plot <- plot_profile(
    filter(interval_summaries, source == 'Reference online'),
    'McPherson et al. online',
    show_legend = TRUE
)
our_online_plot <- plot_profile(
    filter(interval_summaries, source == 'Our US + Canada'),
    'World Aesthetics: US + Canada'
)
online_correlation_plot <- plot_correlation(
    online_aligned,
    online_correlation,
    'Aligned online profiles',
    'McPherson online mean (1–4)',
    'Our US + Canada mean (1–7)'
)

reference_tsimane_plot <- plot_profile(
    filter(interval_summaries, source == 'Reference Tsimane'),
    'McPherson et al. Tsimane',
    scale_limits = c(1, 3.5)
)
our_tsimane_plot <- plot_profile(
    filter(interval_summaries, source == 'Our Tsimane'),
    'World Aesthetics: Tsimane',
    scale_limits = c(1, 3.5)
)
tsimane_correlation_plot <- plot_correlation(
    tsimane_aligned,
    tsimane_correlation,
    'Aligned Tsimane profiles',
    'McPherson Tsimane mean (1–4)',
    'Our Tsimane mean (1–4)'
)

replication_figure <- (
    reference_online_plot | our_online_plot | online_correlation_plot
) / (
    reference_tsimane_plot | our_tsimane_plot | tsimane_correlation_plot
) +
    plot_annotation(tag_levels = 'a')

save_plot(
    FIGURE_PATH,
    plot = replication_figure,
    size = 'full',
    height = 118
)
