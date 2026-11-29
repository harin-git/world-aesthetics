#' Plot relational and absolute preference curves for each society separately.
#'
#' Inputs:
#'   - processed/05_relation_absolute/1d_kde/h/all_1d_marginals.csv
#' Outputs:
#'   - figures/05_relation_absolute/by_society/<modality>.png

source('analysis/util/setup.R')
source('analysis/05_relation_absolute/_config.R')
library(ggh4x)

FIGURE_DIR <- '05_relation_absolute/by_society'
REGION_LEVELS <- c(
    'Europe & Central Asia', 'North America', 'Latin America & Caribbean',
    'Middle East & North Africa', 'Sub-Saharan Africa', 'East Asia & Pacific',
    'South Asia', 'Small-scale'
)

marginals <- read_csv(
    'processed/05_relation_absolute/1d_kde/h/all_1d_marginals.csv',
    show_col_types = FALSE
) %>%
    mutate(
        region = if_else(cluster == 'Small-scale', 'Small-scale', region),
        region_colour = if_else(cluster == 'Small-scale', 'black', region_colour),
        region = factor(region, levels = REGION_LEVELS),
        country_short = if_else(cluster == 'Small-scale', 'Tsimane', country_short)
    )
stopifnot(!any(is.na(marginals$region)))


society_panel <- function(modality, component, tag) {
    config <- MARGINAL_CONFIG[[modality]]
    is_relational <- component == 'Relational'
    df <- marginals %>%
        filter(experiment == modality, .data$component == .env$component)

    order <- df %>%
        distinct(country_short, region, region_colour) %>%
        arrange(region, country_short)
    df <- df %>%
        mutate(country_short = factor(country_short, levels = order$country_short))

    reference <- df %>%
        filter(cluster == 'Online') %>%
        group_by(coordinate) %>%
        summarise(value = mean(value), .groups = 'drop')

    strip_fill <- adjustcolor(order$region_colour, alpha.f = 0.5)

    ggplot(df, aes(coordinate, value)) +
        geom_line(data = reference, colour = 'grey55', linewidth = 0.25) +
        geom_line(aes(colour = region_colour), linewidth = 0.35) +
        scale_colour_identity() +
        scale_x_continuous(
            breaks = if (is_relational) config$relation_breaks else config$absolute_breaks,
            labels = if (is_relational) config$relation_labels else config$absolute_labels
        ) +
        facet_wrap2(
            ~ country_short, ncol = 10,
            strip = strip_themed(background_x = elem_list_rect(fill = strip_fill))
        ) +
        labs(
            tag = tag,
            x = if (is_relational) config$relation_label else config$absolute_label,
            y = sprintf('%s z-liking', component)
        ) +
        theme(
            strip.background = element_rect(colour = 'transparent', linewidth = 0),
            strip.text = element_text(size = 5.5, margin = margin(0.4, 0, 0.4, 0, 'mm')),
            axis.text = element_text(size = 4.5),
            axis.title = element_text(size = 7),
            panel.spacing = unit(0.8, 'mm')
        )
}


for (modality in MODALITIES) {
    p <- society_panel(modality, 'Relational', 'a') /
        society_panel(modality, 'Absolute', 'b')
    save_plot(file.path(FIGURE_DIR, modality), plot = p,
              size = 'full', height = 185)
}
