#' Smooth preference ratings into country × modality 2D taste spaces.
#'
#' The primary set is rendered at low (100 × 100) or high (300 × 300)
#' resolution. Supplementary sensitivity sets use a 100 × 100 grid and
#' bandwidth multipliers of 0.5h and 2h. All sets save modality-level CSVs.
#' Sensitivity sets save only the five-modality country composites.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv (response timeouts excluded)
#'   - data/public/meta/region.csv
#'
#' Outputs:
#'   - processed/02_taste_space/by_iso2_<configuration>/*.csv
#'   - figures/02_taste_space/by_iso2_<configuration>/

source('analysis/util/setup.R')


########################################################
# SETUP
########################################################
SKIP_PROCESSED <- TRUE
HIGH_LOW_RES <- 'high'
RUN_BANDWIDTH_SENSITIVITY <- TRUE

PRIMARY_GRID_SIZE <- switch(
    HIGH_LOW_RES,
    low = 100L,
    high = 300L
)

primary_config <- list(
    output_label = HIGH_LOW_RES,
    display_label = NULL,
    n_grid = PRIMARY_GRID_SIZE,
    bandwidth_multiplier = 1,
    save_individual = TRUE
)

reliability_config <- list(
    output_label = 'low',
    display_label = 'h',
    n_grid = 100L,
    bandwidth_multiplier = 1,
    save_individual = FALSE
)

sensitivity_configs <- list(
    list(
        output_label = 'low_0.5h',
        display_label = '0.5h',
        n_grid = 100L,
        bandwidth_multiplier = 0.5,
        save_individual = FALSE
    ),
    list(
        output_label = 'low_2h',
        display_label = '2h',
        n_grid = 100L,
        bandwidth_multiplier = 2,
        save_individual = FALSE
    )
)

processing_configs <- c(
    list(primary_config),
    if (HIGH_LOW_RES == 'high') list(reliability_config) else list(),
    if (RUN_BANDWIDTH_SENSITIVITY) sensitivity_configs else list()
)


########################################################
# DATA
########################################################
# Response timeouts are excluded here, so taste spaces, 1D curves and
# hypothesis tests share one trial set. z-scores are unchanged (computed
# within participant and modality before exclusion).
ratings <- load_experiment_data(
    'data/public/ratings/online_tsimane_ratings.csv',
    columns = c('iso2', 'type', 'participant_id', 'stim1', 'stim2', 'z_answer',
                'failed', 'failed_reason'),
    exclude_failed = TRUE
) %>%
    select(-failed, -failed_reason)
region_meta <- read_csv(
    'data/public/meta/region.csv',
    show_col_types = FALSE
)

ratings <- ratings %>%
    left_join(region_meta, by = 'iso2')

populations <- unique(ratings$iso2)
message(sprintf('Processing %s populations', length(populations)))


########################################################
# PLOTTING
########################################################
plot_taste_space <- function(smoothed, experiment, stimulus_range) {
    x_label <- case_when(
        experiment == 'colour' ~ 'Left hue',
        experiment %in% c('chord', 'melody') ~ 'Note 1',
        experiment == 'shape' ~ 'Width',
        experiment == 'curvature' ~ 'Top displacement',
        TRUE ~ 'Stimulus 1'
    )
    y_label <- case_when(
        experiment == 'colour' ~ 'Right hue',
        experiment %in% c('chord', 'melody') ~ 'Note 2',
        experiment == 'shape' ~ 'Height',
        experiment == 'curvature' ~ 'Bottom displacement',
        TRUE ~ 'Stimulus 2'
    )

    p <- ggplot(smoothed, aes(x = x, y = y, fill = value)) +
        geom_raster() +
        labs(
            title = str_to_title(experiment),
            x = x_label,
            y = y_label,
            fill = 'Response'
        ) +
        coord_fixed(xlim = stimulus_range, ylim = stimulus_range)

    if (experiment == 'colour') {
        hcl_strip <- tibble(
            hue = seq(0, 360, length.out = 360),
            x = seq(0, 360, length.out = 360)
        )

        p <- p +
            annotation_custom(
                grob = ggplotGrob(
                    ggplot(hcl_strip, aes(x = x, y = 1)) +
                        geom_tile(
                            aes(fill = hcl(hue, 100, 60)),
                            height = 3
                        ) +
                        scale_fill_identity() +
                        theme_void()
                ),
                ymin = -10,
                ymax = 0,
                xmin = -20,
                xmax = 380
            ) +
            annotation_custom(
                grob = ggplotGrob(
                    ggplot(hcl_strip, aes(x = 1, y = x)) +
                        geom_tile(
                            aes(fill = hcl(hue, 80, 80)),
                            width = 3
                        ) +
                        scale_fill_identity() +
                        theme_void()
                ),
                xmin = -10,
                xmax = 0,
                ymin = -20,
                ymax = 380
            )
    }

    p + theme(legend.position = 'none')
}


########################################################
# TASTE-SPACE GENERATION
########################################################
generate_taste_space <- function(data, experiment, config) {
    iso2 <- unique(data$iso2)
    stopifnot(length(iso2) == 1L)

    experiment_data <- data %>%
        filter(
            type == experiment,
            is.finite(z_answer)
        )

    if (nrow(experiment_data) == 0L) {
        message(sprintf('No data for %s: %s', iso2, experiment))
        return(NULL)
    }

    stimulus_range <- RANGES[[experiment]]
    smoothed <- kernel_smooth(
        experiment_data,
        range = stimulus_range,
        n_grid = config$n_grid,
        Dx = DX_DEFAULT * config$bandwidth_multiplier,
        l = L_DEFAULT,
        period = if (experiment == 'colour') 360 else NULL
    )
    plot <- plot_taste_space(smoothed, experiment, stimulus_range)

    table_dir <- file.path(
        'processed/02_taste_space',
        sprintf('by_iso2_%s', config$output_label)
    )
    save_table(
        smoothed %>%
            mutate(
                iso2 = iso2,
                experiment = experiment,
                .before = 1
            ),
        file.path(table_dir, sprintf('%s_%s.csv', iso2, experiment))
    )

    if (config$save_individual) {
        individual_plot <- plot +
            theme_void() +
            theme(
                legend.position = 'none',
                plot.title = element_blank()
            )
        save_plot(
            sprintf(
                '02_taste_space/by_iso2_%s/%s/%s_%s_2d',
                config$output_label,
                iso2,
                iso2,
                experiment
            ),
            plot = individual_plot,
            size = 'custom',
            width = 100,
            height = 100
        )
    }

    plot
}


country_output_paths <- function(iso2, modalities, config) {
    table_dir <- file.path(
        'processed/02_taste_space',
        sprintf('by_iso2_%s', config$output_label)
    )
    table_paths <- file.path(
        table_dir,
        sprintf('%s_%s.csv', iso2, modalities)
    )
    figure_path <- file.path(
        'figures/02_taste_space',
        sprintf('by_iso2_%s', config$output_label),
        iso2,
        sprintf('%s_all_modalities.png', iso2)
    )

    list(tables = table_paths, figure = figure_path)
}


process_country <- function(data, config) {
    iso2 <- unique(data$iso2)
    stopifnot(length(iso2) == 1L)

    available_modalities <- MODALITIES[
        MODALITIES %in% unique(
            data$type[is.finite(data$z_answer)]
        )
    ]
    output_paths <- country_output_paths(
        iso2,
        available_modalities,
        config
    )
    tables_exist <- all(file.exists(output_paths$tables))
    figure_exists <- file.exists(output_paths$figure)

    if (SKIP_PROCESSED && tables_exist && figure_exists) {
        message(sprintf(
            'Skipping %s [%s] (tables and composite already exist)',
            iso2,
            config$output_label
        ))
        return(invisible(NULL))
    }

    if (SKIP_PROCESSED && tables_exist) {
        message(sprintf(
            'Rendering %s [%s] from existing tables',
            iso2,
            config$output_label
        ))
        modality_plots <- map2(
            available_modalities,
            output_paths$tables,
            \(modality, path) {
                plot_taste_space(
                    read_csv(path, show_col_types = FALSE),
                    modality,
                    RANGES[[modality]]
                )
            }
        )
    } else {
        message(sprintf(
            'Processing %s [%s; grid = %s; bandwidth = %sh]',
            iso2,
            config$output_label,
            config$n_grid,
            config$bandwidth_multiplier
        ))
        modality_plots <- map(
            available_modalities,
            \(modality) {
                generate_taste_space(data, modality, config)
            }
        ) %>%
            compact()
    }

    if (length(modality_plots) == 0L) {
        return(invisible(NULL))
    }

    country_name <- first(na.omit(data$country))
    if (is.null(country_name) || length(country_name) == 0L) {
        country_name <- iso2
    }
    subtitle <- sprintf(
        '%s (N = %s)',
        country_name,
        n_distinct(data$participant_id)
    )
    if (!is.null(config$display_label)) {
        subtitle <- sprintf(
            '%s; bandwidth = %s',
            subtitle,
            config$display_label
        )
    }

    composite <- wrap_plots(
        modality_plots,
        nrow = 1,
        guides = 'keep'
    ) +
        plot_annotation(subtitle = subtitle)

    save_plot(
        sprintf(
            '02_taste_space/by_iso2_%s/%s/%s_all_modalities',
            config$output_label,
            iso2,
            iso2
        ),
        plot = composite,
        size = 'full',
        height = 50
    )

    invisible(NULL)
}


########################################################
# RUN
########################################################
walk(processing_configs, function(config) {
    message(sprintf('Taste-space set: %s', config$output_label))

    walk(
        populations,
        \(iso2) {
            process_country(
                ratings %>% filter(.data$iso2 == .env$iso2),
                config
            )
        }
    )
})
