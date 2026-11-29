#' Plot online and Tsimane relational and absolute preference marginals.
#'
#' Inputs:
#'   - processed/05_relation_absolute/1d_kde/h/all_1d_marginals.csv
#' Outputs:
#'   - figures/05_relation_absolute/relational_marginals_h
#'   - figures/05_relation_absolute/absolute_marginals_h
#'   - source_data/Fig_4a.csv (relational curves as plotted)
#'   - source_data/Fig_4b.csv (absolute curves as plotted)

source('analysis/util/setup.R')
source('analysis/05_relation_absolute/_config.R')
source('analysis/06_universality/_regions.R')

PROCESSED_DIR <- 'processed/05_relation_absolute/1d_kde'
FIGURE_DIR <- '05_relation_absolute'
PRIMARY_BANDWIDTH <- 'h'

modality_labels <- c(
    shape = 'Shape',
    curvature = 'Curvature',
    colour = 'Colour',
    chord = 'Chord',
    melody = 'Melody'
)


########################################################
# DATA
########################################################
marginals_path <- file.path(
    PROCESSED_DIR,
    PRIMARY_BANDWIDTH,
    'all_1d_marginals.csv'
)

marginals <- read_csv(marginals_path, show_col_types = FALSE) %>%
    mutate(
        experiment = factor(experiment, levels = MODALITIES),
        component = factor(
            component,
            levels = c('Relational', 'Absolute')
        ),
        cluster = factor(cluster, levels = c('Online', 'Small-scale'))
    )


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
    online_df <- plot_df %>% filter(cluster == 'Online')
    tsimane_df <- plot_df %>% filter(cluster == 'Small-scale')

    x_breaks <- if (is_relational) config$relation_breaks else config$absolute_breaks
    x_labels <- if (is_relational) config$relation_labels else config$absolute_labels
    x_label <- if (is_relational) config$relation_label else config$absolute_label

    p <- ggplot() +
        geom_rect(
            data = roi_df,
            aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
            inherit.aes = FALSE,
            fill = 'grey70',
            alpha = 0.35
        ) +
        geom_line(
            data = online_df,
            aes(coordinate, value, group = country, colour = cluster),
            linewidth = 0.2, alpha = 0.35
        ) +
        geom_line(
            data = tsimane_df,
            aes(coordinate, value, colour = cluster),
            linewidth = 0.2
        ) +
        scale_colour_manual(
            values = ONLINE_SMALL_SCALE_COLOURS,
            labels = c(Online = 'Online', `Small-scale` = 'Tsimane'),
            name = NULL
        ) +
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
# FIGURE
########################################################
relational_plot <- plot_marginal_strip(
    marginals, 'Relational', show_titles = TRUE, show_legend = FALSE
)
absolute_plot <- plot_marginal_strip(
    marginals, 'Absolute', show_titles = TRUE, show_legend = FALSE
)

# Source data: the curve points drawn in each panel (hypothesis boxes omitted).
walk2(
    c('Relational', 'Absolute'),
    c('Fig_4a', 'Fig_4b'),
    \(component, name) save_source_data(
        marginals %>%
            filter(.data$component == .env$component) %>%
            select(experiment, component, cluster, country, country_short,
                   region, coordinate, value),
        name
    )
)

save_plot(
    sprintf('%s/relational_marginals_%s', FIGURE_DIR, PRIMARY_BANDWIDTH),
    plot = relational_plot,
    size = 'full',
    height = 38
)
save_plot(
    sprintf('%s/absolute_marginals_%s', FIGURE_DIR, PRIMARY_BANDWIDTH),
    plot = absolute_plot,
    size = 'full',
    height = 38
)
