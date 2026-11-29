#' Validate home and in-lab preference measurements.
#'
#' Lab participants could complete each modality at home, in the lab, or in
#' both settings. All available sessions are retained. Ratings are standardized
#' within participant, modality, and setting before comparing aggregate 2D
#' taste spaces and the relational and absolute marginals used in the main
#' analyses. Pearson correlations are descriptive similarities between aligned
#' smoothed curves or surfaces.
#'
#' Inputs:
#'   - data/public/ratings/lab_ratings.csv
#'
#' Outputs:
#'   - results/extra_lab_replication/lab_validation_correlations.csv
#'   - figures/extra_lab_replication/lab_validation.png
#'   - source_data/Fig_1d.csv (home-vs-lab correlations)
#'   - source_data/ED_Fig_1a.csv (2D taste-space grids, home and lab)
#'   - source_data/ED_Fig_1b.csv (relational marginals, home and lab)
#'   - source_data/ED_Fig_1c.csv (absolute marginals, home and lab)

source('analysis/util/setup.R')
source('analysis/05_relation_absolute/_config.R')


########################################################
# SETUP
########################################################
DATA_PATH <- 'data/public/ratings/lab_ratings.csv'
RESULTS_PATH <- 'results/extra_lab_replication/lab_validation_correlations.csv'
FIGURE_PATH <- 'extra_lab_replication/lab_validation'
N_GRID_2D <- 100L
N_GRID_1D <- 512L

SETTING_LEVELS <- c('online', 'lab')
SETTING_LABELS <- c(online = 'Home', lab = 'In lab')
SETTING_COLOURS <- c(
    Home = COLOUR_PALETTE[3],
    `In lab` = COLOUR_PALETTE[4]
)

MODALITY_LABELS <- c(
    shape = 'Shape',
    curvature = 'Curvature',
    colour = 'Colour',
    chord = 'Chord',
    melody = 'Melody'
)


########################################################
# DATA
########################################################
ratings <- read_csv(DATA_PATH, show_col_types = FALSE) %>%
    filter(
        type %in% MODALITIES,
        online_lab %in% SETTING_LEVELS,
        is.finite(answer)
    )

ratings <- ratings %>%
    group_by(type, participant_id, online_lab) %>%
    mutate(z_answer = as.numeric(scale(answer))) %>%
    ungroup() %>%
    filter(is.finite(z_answer)) %>%
    mutate(
        type = factor(type, levels = MODALITIES),
        setting = factor(
            online_lab,
            levels = SETTING_LEVELS,
            labels = unname(SETTING_LABELS)
        )
    )

participant_counts <- ratings %>%
    distinct(type, online_lab, participant_id) %>%
    count(type, online_lab, name = 'n_participants') %>%
    pivot_wider(
        names_from = online_lab,
        values_from = n_participants,
        names_prefix = 'n_'
    ) %>%
    rename(n_home = n_online, n_in_lab = n_lab)

message(sprintf(
    'Participants: %d home, %d in lab, %d unique',
    n_distinct(ratings$participant_id[ratings$online_lab == 'online']),
    n_distinct(ratings$participant_id[ratings$online_lab == 'lab']),
    n_distinct(ratings$participant_id)
))


########################################################
# TWO-DIMENSIONAL TASTE SPACES
########################################################
fit_taste_space <- function(df, modality) {
    map_dfr(SETTING_LEVELS, function(setting_name) {
        kernel_smooth(
            df %>%
                filter(
                    type == modality,
                    online_lab == setting_name
                ),
            range = RANGES[[modality]],
            n_grid = N_GRID_2D,
            Dx = DX_DEFAULT,
            l = L_DEFAULT,
            period = if (modality == 'colour') 360 else NULL
        ) %>%
            mutate(
                type = modality,
                online_lab = setting_name,
                setting = factor(
                    setting_name,
                    levels = SETTING_LEVELS,
                    labels = unname(SETTING_LABELS)
                ),
                .before = 1
            )
    })
}

taste_spaces <- map_dfr(
    MODALITIES,
    \(modality) fit_taste_space(ratings, modality)
)

correlate_aligned <- function(df, keys, level,
                              component = NA_character_) {
    aligned <- df %>%
        select(all_of(keys), online_lab, value) %>%
        pivot_wider(names_from = online_lab, values_from = value)

    tibble(
        level = level,
        component = component,
        correlation = cor(
            aligned$online,
            aligned$lab,
            use = 'complete.obs',
            method = 'pearson'
        ),
        n_grid_points = sum(
            is.finite(aligned$online) & is.finite(aligned$lab)
        )
    )
}

taste_space_correlations <- taste_spaces %>%
    group_by(type) %>%
    group_modify(\(.x, .y) {
        correlate_aligned(
            .x,
            keys = c('x', 'y'),
            level = 'taste_space_2d'
        )
    }) %>%
    ungroup()


########################################################
# RELATIONAL AND ABSOLUTE MARGINALS
########################################################
fit_setting_curve <- function(df, fit_range, bandwidth, period = NULL) {
    df %>%
        group_by(online_lab, setting) %>%
        reframe(
            kde_fit(
                coordinate,
                z_answer,
                range = fit_range,
                bandwidth = bandwidth,
                period = period,
                n_grid = N_GRID_1D
            )
        ) %>%
        transmute(
            online_lab,
            setting,
            coordinate = x,
            value = y
        )
}

fit_marginals <- function(df, modality) {
    config <- MARGINAL_CONFIG[[modality]]
    modality_data <- df %>% filter(type == modality)

    relational <- modality_data %>%
        add_relation(
            modality = modality,
            x_col = 'stim1',
            y_col = 'stim2',
            out_col = 'coordinate'
        ) %>%
        filter(
            is.finite(coordinate),
            between(
                coordinate,
                config$relation_range[1],
                config$relation_range[2]
            )
        ) %>%
        fit_setting_curve(
            fit_range = config$relation_range,
            bandwidth = config$bandwidth
        ) %>%
        mutate(component = 'Relational')

    absolute_x <- modality_data %>%
        mutate(
            coordinate = if (modality == 'shape') log(stim1) else stim1
        ) %>%
        filter(
            is.finite(coordinate),
            between(
                coordinate,
                config$absolute_range[1],
                config$absolute_range[2]
            )
        ) %>%
        fit_setting_curve(
            fit_range = config$absolute_range,
            bandwidth = config$bandwidth,
            period = config$absolute_period
        ) %>%
        rename(value_x = value)

    absolute_y <- modality_data %>%
        mutate(
            coordinate = if (modality == 'shape') log(stim2) else stim2
        ) %>%
        filter(
            is.finite(coordinate),
            between(
                coordinate,
                config$absolute_range[1],
                config$absolute_range[2]
            )
        ) %>%
        fit_setting_curve(
            fit_range = config$absolute_range,
            bandwidth = config$bandwidth,
            period = config$absolute_period
        ) %>%
        rename(value_y = value)

    absolute <- inner_join(
        absolute_x,
        absolute_y,
        by = c('online_lab', 'setting', 'coordinate')
    ) %>%
        transmute(
            online_lab,
            setting,
            coordinate,
            value = (value_x + value_y) / 2,
            component = 'Absolute'
        )

    bind_rows(relational, absolute) %>%
        mutate(type = modality, .before = 1)
}

marginals <- map_dfr(
    MODALITIES,
    \(modality) fit_marginals(ratings, modality)
)

marginal_correlations <- marginals %>%
    group_by(type, component) %>%
    group_modify(\(.x, .y) {
        correlate_aligned(
            .x,
            keys = 'coordinate',
            level = 'marginal_1d',
            component = .y$component
        ) %>%
            select(-component)
    }) %>%
    ungroup()

validation_results <- bind_rows(
    taste_space_correlations,
    marginal_correlations
) %>%
    left_join(participant_counts, by = 'type') %>%
    mutate(type = factor(type, levels = MODALITIES)) %>%
    relocate(n_home, n_in_lab, .before = n_grid_points) %>%
    arrange(type, level, component)

save_table(validation_results, RESULTS_PATH)
save_source_data(validation_results, 'Fig_1d')


########################################################
# FIGURE
########################################################
axis_labels <- list(
    shape = c('Width', 'Height'),
    curvature = c('Top control point', 'Bottom control point'),
    colour = c('Left hue', 'Right hue'),
    chord = c('Note 1', 'Note 2'),
    melody = c('Note 1', 'Note 2')
)

plot_taste_space_panel <- function(modality, setting_name, show_y = FALSE) {
    plot_df <- taste_spaces %>%
        filter(
            type == modality,
            online_lab == setting_name
        )
    correlation <- taste_space_correlations %>%
        filter(type == modality) %>%
        pull(correlation)
    labels <- axis_labels[[modality]]

    ggplot(plot_df, aes(x, y, fill = value)) +
        geom_raster() +
        scale_fill_viridis_c(
            option = 'plasma',
            limits = range(
                taste_spaces$value[taste_spaces$type == modality],
                finite = TRUE
            )
        ) +
        coord_fixed(
            xlim = RANGES[[modality]],
            ylim = RANGES[[modality]],
            expand = FALSE
        ) +
        labs(
            title = if (setting_name == 'online') {
                sprintf(
                    '%s\nr = %.2f',
                    MODALITY_LABELS[[modality]],
                    correlation
                )
            } else {
                NULL
            },
            x = labels[1],
            y = if (show_y) {
                sprintf(
                    paste0(
                        "<span style='font-size:7pt'><b>%s</b></span><br>",
                        "<span style='font-size:2pt'> </span><br>",
                        "<span style='font-size:5pt'>%s</span>"
                    ),
                    SETTING_LABELS[[setting_name]],
                    labels[2]
                )
            } else {
                NULL
            }
        ) +
        theme(
            legend.position = 'none',
            plot.title = element_text(size = 6),
            axis.title.x = element_text(size = 5),
            axis.title.y = ggtext::element_markdown(size = 5),
            axis.text = element_text(size = 4)
        )
}

taste_space_plots <- c(
    map2(
        MODALITIES,
        seq_along(MODALITIES),
        \(modality, index) {
            plot_taste_space_panel(
                modality,
                'online',
                show_y = index == 1L
            )
        }
    ),
    map2(
        MODALITIES,
        seq_along(MODALITIES),
        \(modality, index) {
            plot_taste_space_panel(
                modality,
                'lab',
                show_y = index == 1L
            )
        }
    )
)

taste_space_figure <- wrap_plots(taste_space_plots, ncol = 5)
save_source_data(
    taste_spaces %>%
        left_join(taste_space_correlations %>% select(type, correlation),
                  by = 'type'),
    'ED_Fig_1a'
)

plot_marginal_panel <- function(modality, component, show_y = FALSE,
                                show_legend = FALSE) {
    plot_df <- marginals %>%
        filter(
            type == modality,
            .data$component == .env$component
        )
    correlation <- marginal_correlations %>%
        filter(
            type == modality,
            .data$component == .env$component
        ) %>%
        pull(correlation)
    config <- MARGINAL_CONFIG[[modality]]
    is_relational <- component == 'Relational'

    ggplot(
        plot_df,
        aes(
            coordinate,
            value,
            colour = setting,
            group = setting
        )
    ) +
        geom_line(linewidth = 0.45) +
        scale_colour_manual(values = SETTING_COLOURS, name = NULL) +
        scale_x_continuous(
            breaks = if (is_relational) {
                config$relation_breaks
            } else {
                config$absolute_breaks
            },
            labels = if (is_relational) {
                config$relation_labels
            } else {
                config$absolute_labels
            }
        ) +
        labs(
            title = sprintf(
                '%s\nr = %.2f',
                MODALITY_LABELS[[modality]],
                correlation
            ),
            x = if (is_relational) {
                config$relation_label
            } else {
                config$absolute_label
            },
            y = if (show_y) sprintf('%s z-liking', component) else NULL
        ) +
        theme(
            legend.position = if (show_legend) 'bottom' else 'none',
            plot.title = element_text(size = 6),
            axis.title = element_text(size = 5),
            axis.text = element_text(size = 4)
        )
}

plot_marginal_strip <- function(component, show_legend = FALSE) {
    plots <- map2(
        MODALITIES,
        seq_along(MODALITIES),
        \(modality, index) {
            plot_marginal_panel(
                modality,
                component,
                show_y = index == 1L,
                show_legend = show_legend && index == 3L
            )
        }
    )

    wrap_plots(plots, nrow = 1)
}

relational_figure <- plot_marginal_strip(
    'Relational',
    show_legend = FALSE
)
absolute_figure <- plot_marginal_strip('Absolute', show_legend = TRUE)
marginal_source <- marginals %>%
    left_join(marginal_correlations %>% select(type, component, correlation),
              by = c('type', 'component'))
save_source_data(marginal_source %>% filter(component == 'Relational'), 'ED_Fig_1b')
save_source_data(marginal_source %>% filter(component == 'Absolute'), 'ED_Fig_1c')

validation_figure <- (
    (wrap_elements(full = taste_space_figure) + labs(tag = 'a')) /
        (wrap_elements(full = relational_figure) + labs(tag = 'b')) /
        (wrap_elements(full = absolute_figure) + labs(tag = 'c'))
) +
    plot_layout(heights = c(1.5, 0.7, 0.9))

save_plot(
    FIGURE_PATH,
    plot = validation_figure,
    size = 'full',
    height = 150
)
