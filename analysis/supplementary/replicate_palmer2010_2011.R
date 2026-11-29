#' Replicate Palmer and Schloss colour-preference profiles.
#'
#' Screenshot-derived reference values are compared with participant-level
#' summaries from the GB colour sample. The paired panels are intended for
#' visual comparison; digitized points are not treated as raw observations.
#'
#' Inputs:
#'   - processed/extra_replications/{palmer2010,schloss2011}_digitized.csv
#'   - data/public/ratings/online_tsimane_ratings.csv
#'
#' Outputs:
#'   - results/extra_replications/{palmer2010,schloss2011}_replication.csv
#'   - figures/extra_replications/{palmer2010,schloss2011}.png

source('analysis/util/setup.R')


########################################################
# SETUP
########################################################
DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
PROCESSED_DIR <- 'processed/extra_replications'
RESULTS_DIR <- 'results/extra_replications'
FIGURE_DIR <- 'extra_replications'

HUE_LEVELS <- c('R', 'O', 'Y', 'H', 'G', 'C', 'B', 'P')
HUE_PALETTE <- c(
    R = '#E67199', O = '#E87B49', Y = '#C19700', H = '#73B04D',
    G = '#00BAA0', C = '#00AEE3', B = '#7996FB', P = '#BF7EDC'
)
VARIANT_SHAPES <- c(Saturated = 16, Light = 17, Muted = 18, Dark = 15)

to_palmer_hue <- function(x) {
    index <- (floor(((x %% 360) + 22.5) / 45) %% 8) + 1
    HUE_LEVELS[index]
}


########################################################
# DATA
########################################################
palmer_reference <- read_csv(
    file.path(PROCESSED_DIR, 'palmer2010_digitized.csv'),
    show_col_types = FALSE
) %>%
    mutate(
        hue = factor(hue, levels = HUE_LEVELS),
        variant = factor(variant, levels = names(VARIANT_SHAPES))
    )

schloss_reference <- read_csv(
    file.path(PROCESSED_DIR, 'schloss2011_digitized.csv'),
    show_col_types = FALSE
) %>%
    mutate(ground_hue = factor(ground_hue, levels = HUE_LEVELS))

our_data <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(iso2 == 'GB', type == 'colour', is.finite(answer)) %>%
    mutate(
        figure_hue = to_palmer_hue(stim1),
        ground_hue = to_palmer_hue(stim2),
        figure_index = match(figure_hue, HUE_LEVELS) - 1L,
        ground_index = match(ground_hue, HUE_LEVELS) - 1L,
        hue_difference = abs(figure_index - ground_index),
        hue_difference = pmin(hue_difference, 8L - hue_difference)
    )


########################################################
# PALMER AND SCHLOSS 2010
########################################################
palmer_ours <- our_data %>%
    group_by(participant_id, figure_hue) %>%
    summarise(value = mean(answer), .groups = 'drop') %>%
    mutate(figure_hue = factor(figure_hue, levels = HUE_LEVELS)) %>%
    group_by(figure_hue) %>%
    summarise(mean_ci(value), n_participants = n(), .groups = 'drop')

palmer_results <- bind_rows(
    palmer_reference %>%
        transmute(
            source = 'Reference', series = as.character(variant),
            hue = as.character(hue), estimate = preference,
            ci_lower = NA_real_, ci_upper = NA_real_,
            n_participants = NA_integer_
        ),
    palmer_ours %>%
        transmute(
            source = 'Our GB data', series = 'Fixed chroma/lightness',
            hue = as.character(figure_hue), estimate = m,
            ci_lower = lower_ci, ci_upper = upper_ci, n_participants
        )
)

save_table(
    palmer_results,
    file.path(RESULTS_DIR, 'palmer2010_replication.csv')
)

palmer_reference_plot <- ggplot(
    palmer_reference,
    aes(hue, preference, group = variant, shape = variant)
) +
    geom_line(colour = 'grey35', linewidth = 0.4) +
    geom_point(aes(colour = hue), size = 1.8) +
    scale_colour_manual(values = HUE_PALETTE, guide = 'none') +
    scale_shape_manual(values = VARIANT_SHAPES, name = NULL) +
    labs(
        tag = 'a', title = 'Palmer & Schloss (2010)',
        x = 'Hue', y = 'Mean colour preference'
    ) +
    theme(legend.position = 'bottom')

palmer_ours_plot <- ggplot(palmer_ours, aes(figure_hue, m, group = 1)) +
    geom_line(colour = 'grey35', linewidth = 0.4) +
    geom_errorbar(
        aes(ymin = lower_ci, ymax = upper_ci),
        width = 0.15, linewidth = 0.3
    ) +
    geom_point(aes(colour = figure_hue), size = 1.8) +
    scale_colour_manual(values = HUE_PALETTE, guide = 'none') +
    labs(
        tag = 'b',
        title = 'Our GB data',
        x = 'Hue', y = 'Mean liking (7 point)'
    )


########################################################
# SCHLOSS AND PALMER 2011
########################################################
schloss_ours <- our_data %>%
    group_by(participant_id, ground_hue, hue_difference) %>%
    summarise(value = mean(answer), .groups = 'drop') %>%
    mutate(ground_hue = factor(ground_hue, levels = HUE_LEVELS)) %>%
    group_by(ground_hue, hue_difference) %>%
    summarise(mean_ci(value), n_participants = n(), .groups = 'drop')

schloss_results <- bind_rows(
    schloss_reference %>%
        transmute(
            source = 'Reference',
            ground_hue = as.character(ground_hue), hue_difference,
            estimate = preference, ci_lower = NA_real_, ci_upper = NA_real_,
            n_participants = NA_integer_
        ),
    schloss_ours %>%
        transmute(
            source = 'Our GB data',
            ground_hue = as.character(ground_hue), hue_difference,
            estimate = m, ci_lower = lower_ci, ci_upper = upper_ci,
            n_participants
        )
)

save_table(
    schloss_results,
    file.path(RESULTS_DIR, 'schloss2011_replication.csv')
)

schloss_reference_plot <- ggplot(
    schloss_reference,
    aes(
        hue_difference, preference,
        colour = ground_hue, group = ground_hue
    )
) +
    geom_line(linewidth = 0.4) +
    geom_point(size = 1.2) +
    scale_colour_manual(values = HUE_PALETTE, name = 'Ground hue') +
    scale_x_continuous(breaks = 0:4) +
    labs(
        tag = 'c', title = 'Schloss & Palmer (2011)',
        x = 'Hue difference', y = 'Average preference rating'
    ) +
    theme(legend.position = 'bottom')

schloss_ours_plot <- ggplot(
    schloss_ours,
    aes(hue_difference, m, colour = ground_hue, group = ground_hue)
) +
    geom_line(linewidth = 0.4) +
    geom_point(size = 1.2) +
    geom_errorbar(
        aes(ymin = lower_ci, ymax = upper_ci),
        width = 0.08, linewidth = 0.25
    ) +
    scale_colour_manual(values = HUE_PALETTE, name = 'Ground hue') +
    scale_x_continuous(breaks = 0:4) +
    labs(
        tag = 'd',
        title = 'Our GB data',
        x = 'Hue difference', y = 'Mean liking (7 point)'
    ) +
    theme(legend.position = 'none')

########################################################
# JOINT FIGURE
########################################################
colour_replication_figure <- (palmer_reference_plot + palmer_ours_plot) /
    (schloss_reference_plot + schloss_ours_plot)

save_plot(
    file.path(FIGURE_DIR, 'colour_replication'),
    plot = colour_replication_figure,
    size = 'full',
    height = 150
)
