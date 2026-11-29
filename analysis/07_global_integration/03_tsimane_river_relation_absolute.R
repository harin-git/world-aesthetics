#' Estimate Tsimane river-group relational and absolute marginals.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#' Outputs:
#'   - processed/07_global_integration/tsimane_river_1d_marginals.csv
#'   - figures/07_global_integration/tsimane_river_marginals.png

source('analysis/util/setup.R')
source('analysis/05_relation_absolute/_config.R')
source('analysis/06_universality/_regions.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
PROCESSED_DIR <- 'processed/07_global_integration'
N_GRID <- 512L
BANDWIDTH_MULTIPLIER <- 1

modality_labels <- c(
    shape = 'Shape',
    curvature = 'Curvature',
    colour = 'Colour',
    chord = 'Chord',
    melody = 'Melody'
)


########################################################
# MARGINAL ESTIMATION
########################################################
add_river <- function(df) {
    df %>%
        filter(iso2 == 'Tsimane') %>%
        mutate(down_up_river = river_group)
}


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


fit_river_curve <- function(df, x_col, fit_range, bandwidth,
                            period = NULL, n_grid = N_GRID) {
    df %>%
        group_by(down_up_river) %>%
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
        transmute(down_up_river, coordinate = x, value = y)
}


fit_marginals <- function(df, modality, bandwidth_multiplier,
                          n_grid = N_GRID) {
    config <- MARGINAL_CONFIG[[modality]]
    bandwidth <- config$bandwidth * bandwidth_multiplier

    relational <- prepare_relational_trials(df, modality) %>%
        fit_river_curve(
            x_col = 'coordinate',
            fit_range = config$relation_range,
            bandwidth = bandwidth,
            n_grid = n_grid
        ) %>%
        mutate(component = 'Relational')

    absolute_x <- prepare_absolute_trials(df, modality, 'stim1') %>%
        fit_river_curve(
            x_col = 'coordinate',
            fit_range = config$absolute_range,
            bandwidth = bandwidth,
            period = config$absolute_period,
            n_grid = n_grid
        ) %>%
        rename(value_x = value)

    absolute_y <- prepare_absolute_trials(df, modality, 'stim2') %>%
        fit_river_curve(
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
        by = c('down_up_river', 'coordinate')
    ) %>%
        transmute(
            down_up_river,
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
            down_up_river = factor(
                down_up_river,
                levels = c('Down River', 'Up River')
            ),
            .before = coordinate
        )
}


########################################################
# PLOTTING
########################################################
roi_boxes <- function(plot_df, modality, component) {
    roi_df <- HYPOTHESIS_ROIS %>%
        filter(
            .data$modality == .env$modality,
            .data$component == .env$component
        )
    if (nrow(roi_df) == 0L) {
        return(roi_df %>% mutate(ymin = double(), ymax = double()))
    }

    panel_range <- range(plot_df$value, finite = TRUE)
    roi_df %>%
        mutate(
            local_range = map2(
                xmin,
                xmax,
                \(lower, upper) {
                    local_values <- plot_df %>%
                        filter(
                            coordinate >= lower,
                            coordinate <= upper,
                            is.finite(value)
                        ) %>%
                        pull(value)
                    if (length(local_values) == 0L) {
                        panel_range
                    } else {
                        range(local_values)
                    }
                }
            ),
            local_min = map_dbl(local_range, 1),
            local_max = map_dbl(local_range, 2)
        ) %>%
        group_by(hypothesis) %>%
        mutate(
            hypothesis_min = min(local_min),
            hypothesis_max = max(local_max),
            y_padding = max(
                (hypothesis_max - hypothesis_min) * 0.05,
                0.01
            ),
            ymin = hypothesis_min - y_padding,
            ymax = hypothesis_max + y_padding
        ) %>%
        ungroup() %>%
        select(
            -local_range, -local_min, -local_max,
            -hypothesis_min, -hypothesis_max, -y_padding
        )
}


plot_marginal_panel <- function(df, modality, component,
                                show_y_axis = FALSE,
                                show_title = TRUE,
                                show_legend = FALSE) {
    config <- MARGINAL_CONFIG[[modality]]
    is_relational <- component == 'Relational'
    plot_df <- df %>%
        filter(
            experiment == modality,
            .data$component == .env$component
        )
    roi_df <- roi_boxes(plot_df, modality, component)

    x_breaks <- if (is_relational) config$relation_breaks else config$absolute_breaks
    x_labels <- if (is_relational) config$relation_labels else config$absolute_labels
    x_label <- if (is_relational) config$relation_label else config$absolute_label

    p <- ggplot(plot_df, aes(coordinate, value, colour = down_up_river)) +
        geom_rect(
            data = roi_df,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            inherit.aes = FALSE,
            fill = 'grey70',
            alpha = 0.35
        ) +
        geom_line(linewidth = 0.45) +
        scale_colour_manual(values = RIVER_COLOURS, name = NULL) +
        scale_x_continuous(breaks = x_breaks, labels = x_labels) +
        labs(
            title = if (show_title) unname(modality_labels[modality]) else NULL,
            x = x_label,
            y = if (show_y_axis) sprintf('%s Z-liking', component) else NULL
        ) +
        theme(
            legend.position = if (show_legend) 'bottom' else 'none',
            plot.title = element_text(face = 'plain'),
            axis.title.x = element_text(size = 6)
        )

    if (!show_y_axis) {
        p <- p +
            theme(
                axis.text.y = element_blank(),
                axis.ticks.y = element_blank()
            )
    }
    p
}


plot_marginal_strip <- function(df, component, show_titles = TRUE,
                                show_legend = FALSE) {
    plots <- map2(
        MODALITIES,
        seq_along(MODALITIES),
        function(modality, index) {
            plot_marginal_panel(
                df,
                modality,
                component,
                show_y_axis = index == 1L,
                show_title = show_titles,
                show_legend = show_legend && index == 3L
            )
        }
    )
    wrap_plots(plots, nrow = 1)
}


########################################################
# ESTIMATION AND OUTPUTS
########################################################
trials <- load_experiment_data(
    DATA_PATH,
    columns = c('type', 'iso2', 'participant_id', 'river_group', 'stim1',
                'stim2', 'z_answer')
) %>%
    add_river() %>%
    filter(
        is.finite(stim1),
        is.finite(stim2),
        is.finite(z_answer),
        !is.na(participant_id)
    )

message(sprintf(
    'Tsimane participants: Down River %d, Up River %d',
    n_distinct(trials$participant_id[trials$down_up_river == 'Down River']),
    n_distinct(trials$participant_id[trials$down_up_river == 'Up River'])
))

marginals <- map_dfr(MODALITIES, function(modality) {
    message(sprintf('Estimating %s marginals', modality))
    fit_marginals(
        trials %>% filter(type == modality),
        modality,
        bandwidth_multiplier = BANDWIDTH_MULTIPLIER
    )
})

save_table(
    marginals,
    file.path(PROCESSED_DIR, 'tsimane_river_1d_marginals.csv')
)

relational_plot <- plot_marginal_strip(marginals, 'Relational', show_titles = TRUE)
absolute_plot <- plot_marginal_strip(
    marginals, 'Absolute', show_titles = FALSE, show_legend = TRUE
)

si_plot <- (
    (wrap_elements(full = relational_plot) + labs(tag = 'a')) /
        (wrap_elements(full = absolute_plot) + labs(tag = 'b'))
)

save_plot(
    '07_global_integration/tsimane_river_marginals',
    plot = si_plot,
    size = 'full',
    height = 90
)
