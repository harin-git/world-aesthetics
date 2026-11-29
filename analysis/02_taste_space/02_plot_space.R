#' Aggregate and plot global two-dimensional taste spaces.
#'
#' Country-level kernel-smoothed surfaces are averaged within modality. The
#' same surfaces are also rescaled within country for regional facet grids and
#' the compact curvature main figure.
#'
#' Inputs:
#'   - processed/02_taste_space/by_iso2_high/*.csv
#'   - data/public/meta/region.csv
#'
#' Outputs:
#'   - processed/02_taste_space/global_taste_space.csv
#'   - figures/02_taste_space/global_taste_space.png
#'   - figures/02_taste_space/per_modality_taste_space/*.png
#'   - figures/02_taste_space/curvature_taste_space_main.png

source('analysis/util/setup.R')
library(ggh4x)

region_meta <- load_region_meta(
    path = 'data/public/meta/region.csv'
)
all_taste_spaces <- load_from_folder(
    path = 'processed/02_taste_space/by_iso2_high'
)

########################################################
# PLOT TASTE SPACES
########################################################
#' @param nrow Number of facet rows when `by_country = TRUE`.
#' @param compact Shrink strips, spacing and margins so the country grid fits a
#'   double-column main figure (used with a wide `nrow = 3` layout).
#' @param outer_axes With `by_country`, keep tick values and axis titles on the
#'   outer panels (left column, bottom of each column), shared by the grid.
global_2d <- function(
    data,
    exp,
    scale = FALSE,
    by_country = FALSE,
    nrow = 5,
    compact = FALSE,
    outer_axes = FALSE
) {
    data <- data %>% filter(experiment == exp)

    # Set axis labels based on experiment type
    x_label <- case_when(
        exp == 'colour' ~ 'Left hue',
        exp %in% c('chord', 'melody') ~ 'Note 1',
        exp == 'shape' ~ 'Width',
        exp == 'curvature' ~ 'Top displacement',
        TRUE ~ 'Stimulus 1'
    )
    
    y_label <- case_when(
        exp == 'colour' ~ 'Right hue',
        exp %in% c('chord', 'melody') ~ 'Note 2',
        exp == 'shape' ~ 'Height',
        exp == 'curvature' ~ 'Bottom displacement',
        TRUE ~ 'Stimulus 2'
    )

    # if per_country, add region information and order by region
    if (by_country) {
        data <- data %>%
            left_join(region_meta) %>%
            mutate(
                region = factor(
                    region,
                    levels = c(
                        'Europe & Central Asia',
                        'North America',
                        'Latin America & Caribbean',
                        'Middle East & North Africa',
                        'Sub-Saharan Africa',
                        'East Asia & Pacific',
                        'South Asia'
                    )
                ),
                country_short = reorder(
                    country_short,
                    as.numeric(region)
                )
            )
    }

    # If plotting by country, rescale values to 0-1 range within each country
    # This ensures each country uses the full color scale range
    if (by_country && scale) {
        data <- data %>%
            group_by(country) %>%
            mutate(
                value = (
                    value - min(value, na.rm = TRUE)
                ) / (
                    max(value, na.rm = TRUE) -
                        min(value, na.rm = TRUE)
                )
            ) %>%
            ungroup()
    }
    
    p <- ggplot(data, aes(x = x, y = y, fill = value)) +
        geom_raster() +
        labs(
            x = x_label,
            y = y_label,
            fill = 'Response'
        )

    if (exp == 'colour') {
        hcl_strip <- data.frame(
            hue = seq(0, 360, length.out = 360),
            x = seq(0, 360, length.out = 360)
        ) %>%
            mutate(
                rgb_cols = farver::encode_colour(
                    cbind(0.7, 0.15, hue),
                    from = 'oklch'
                )
            )

        p <- p +
            annotation_custom(
                grob = ggplotGrob(
                    ggplot(hcl_strip, aes(x = x, y = 1)) +
                        geom_tile(
                            aes(fill = rgb_cols),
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
                            aes(fill = rgb_cols),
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

    if (by_country) {
        region_country_order <- data %>%
            select(
                region,
                country_short,
                region_colour,
                country
            ) %>%
            distinct() %>%
            arrange(region, country_short)

        if (compact) {
            spacer <- ' '
            facet_levels <- levels(data$country_short)

            if ('Tsimane' %in% facet_levels) {
                facet_levels <- append(
                    facet_levels,
                    spacer,
                    after = match(
                        'Tsimane',
                        facet_levels
                    ) - 1
                )
                data <- data %>%
                    mutate(
                        country_short = factor(
                            as.character(country_short),
                            levels = facet_levels
                        )
                    )
                p <- p + data
            }

            p <- p +
                facet_wrap2(
                    ~ country_short,
                    nrow = nrow,
                    drop = FALSE
                ) +
                coord_fixed() +
                theme(
                    strip.background = element_blank(),
                    strip.text = element_text(
                        family = 'Helvetica',
                        size = 6.5,
                        colour = 'black',
                        margin = margin(
                            0.3,
                            0,
                            0.3,
                            0,
                            'mm'
                        )
                    ),
                    panel.spacing.x = unit(0.4, 'mm'),
                    panel.spacing.y = unit(2.5, 'mm'),
                    plot.margin = margin(
                        0.5,
                        0.5,
                        0.5,
                        0.5,
                        'mm'
                    ),
                    axis.text.x = element_blank(),
                    axis.text.y = element_blank(),
                    axis.ticks = element_blank(),
                    axis.line = element_blank(),
                    axis.line.x.bottom = element_blank(),
                    axis.line.y.left = element_blank(),
                    axis.title.x = element_blank(),
                    axis.title.y = element_blank()
                )
        } else {
            strip_backgrounds <- adjustcolor(
                region_country_order$region_colour,
                alpha.f = 0.5
            )
            names(strip_backgrounds) <-
                region_country_order$country_short

            p <- p +
                facet_wrap2(
                    ~ country_short,
                    strip = strip_themed(
                        background_x = elem_list_rect(
                            fill = strip_backgrounds
                        )
                    ),
                    nrow = nrow
                ) +
                theme(
                    strip.background = element_rect(
                        colour = 'transparent',
                        linewidth = 0
                    ),
                    strip.text = element_text(size = 7)
                )

            if (outer_axes) {
                # Ticks and titles on the outer panels only (facet_wrap draws
                # axes at the left column and the bottom of each column).
                breaks <- switch(
                    exp,
                    shape = c(20, 40, 60),
                    curvature = c(-50, 0, 50),
                    colour = c(0, 180, 360),
                    c(60, 65, 70, 75)
                )
                # Colour keeps the default padding so the hue strips drawn just
                # outside the data range stay visible.
                pad <- if (exp == 'colour') waiver() else c(0, 0)
                p <- p +
                    scale_x_continuous(breaks = breaks, expand = pad) +
                    scale_y_continuous(breaks = breaks, expand = pad) +
                    theme(
                        axis.text = element_text(size = 5, colour = 'black'),
                        axis.ticks = element_line(linewidth = 0.2, colour = 'black'),
                        axis.ticks.length = unit(0.6, 'mm'),
                        axis.line = element_blank(),
                        axis.title = element_text(size = 7),
                        # room for edge tick labels of neighbouring panels
                        panel.spacing.x = unit(4, 'mm'),
                        aspect.ratio = 1
                    )
            } else {
                p <- p +
                    theme(
                        axis.text.x = element_blank(),
                        axis.text.y = element_blank(),
                        axis.ticks = element_blank(),
                        axis.line = element_blank(),
                        axis.title.x = element_blank(),
                        axis.title.y = element_blank()
                    )
            }
        }
    }

    return(p + theme(legend.position = 'none'))
}


########################################################
# GLOBAL TASTE SPACE
########################################################
taste_space_agg <- all_taste_spaces %>%
    group_by(experiment, x, y) %>%
    summarise(value = mean(value))

save_table(
    taste_space_agg,
    'processed/02_taste_space/global_taste_space.csv'
)

global_store <- list()
for (modality in MODALITIES) {
    global_store[[modality]] <- global_2d(
        taste_space_agg,
        modality
    )
}
p_global <- wrap_plots(global_store, nrow = 1)
save_plot(
    '02_taste_space/global_taste_space',
    plot = p_global,
    size = 'full',
    height = 40
)


########################################################
# PER MODALITY 2D KDE (for SI)
########################################################
for (modality in MODALITIES) {
    modality_plot <- global_2d(
        all_taste_spaces %>%
            filter(experiment == modality),
        modality,
        nrow = 6,
        scale = TRUE,
        by_country = TRUE,
        outer_axes = TRUE
    )
    save_plot(
        sprintf(
            '02_taste_space/per_modality_taste_space/%s',
            modality
        ),
        plot = modality_plot,
        size = 'custom',
        width = 270,
        height = 160
    )
}

########################################################
# MAIN FIGURE: CURVATURE BY COUNTRY
########################################################
p_curve <- global_2d(
    all_taste_spaces %>%
        filter(experiment == 'curvature'),
    'curvature',
    scale = TRUE,
    by_country = TRUE,
    nrow = 4,
    compact = TRUE
)
save_plot(
    '02_taste_space/curvature_taste_space_main',
    plot = p_curve,
    size = 'wide',
    height = 85
)
