#' Supplementary figure: relational and absolute structure of the global taste spaces.
#'
#' Plots for each modality, the global taste space (100 x 100,
#' reference bandwidth) next to its relational and absolute approximations
#' (panel a), and the variance each approximation explains with bootstrap 95%
#' intervals (panel b).
#'
#' Inputs:
#'   - processed/05_relation_absolute/global_relation_absolute_surfaces.csv
#'   - results/05_relation_absolute/relation_absolute_variance.csv
#' Outputs:
#'   - figures/05_relation_absolute/relation_absolute_variance.png

source('analysis/util/setup.R')

surf <- read_csv('processed/05_relation_absolute/global_relation_absolute_surfaces.csv',
                 show_col_types = FALSE)
res <- read_csv('results/05_relation_absolute/relation_absolute_variance.csv',
                show_col_types = FALSE)

axis_labels <- list(
    shape = c('Width', 'Height'), curvature = c('Top displacement', 'Bottom displacement'),
    colour = c('Left hue', 'Right hue'), chord = c('Note 1', 'Note 2'),
    melody = c('Note 1', 'Note 2'))
row_labels <- c(observed = 'Global taste space', relational = 'Relational surface',
                absolute = 'Absolute surface')

tile <- function(m, which, show_title, show_row) {
    d <- surf %>% filter(experiment == m) %>% select(x, y, value = all_of(which))
    lim <- range(surf %>% filter(experiment == m) %>% pull(observed))
    ggplot(d, aes(x, y, fill = value)) +
        geom_raster() +
        scale_fill_viridis_c(option = 'plasma', limits = lim, oob = scales::squish,
                             guide = 'none') +
        coord_fixed(ratio = diff(range(d$x)) / diff(range(d$y)), expand = FALSE) +
        labs(title = if (show_title) str_to_title(m) else NULL,
             x = axis_labels[[m]][1],
             y = if (show_row) paste0(row_labels[[which]], '\n', axis_labels[[m]][2]) else axis_labels[[m]][2]) +
        theme(plot.title = element_text(size = 8, hjust = 0.5),
              axis.title = element_text(size = 5.5), axis.text = element_text(size = 5))
}

grid_plots <- list()
for (which in names(row_labels)) for (i in seq_along(MODALITIES)) {
    grid_plots[[length(grid_plots) + 1]] <-
        tile(MODALITIES[i], which, show_title = which == 'observed', show_row = i == 1)
}
grid_plots[[1]] <- grid_plots[[1]] + labs(tag = 'a')
p_a <- wrap_plots(grid_plots, ncol = 5)

bars <- res %>%
    filter(name %in% c('r2_relational', 'r2_absolute')) %>%
    mutate(surface = factor(name, c('r2_relational', 'r2_absolute'), c('Relational', 'Absolute')),
           experiment = factor(str_to_title(experiment), str_to_title(MODALITIES)))
p_b <- ggplot(bars, aes(experiment, estimate, fill = surface)) +
    geom_col(position = position_dodge(0.75), width = 0.7) +
    geom_errorbar(aes(ymin = lower, ymax = upper), position = position_dodge(0.75),
                  width = 0.2, linewidth = 0.3) +
    scale_fill_manual(values = c(Relational = '#00a4ff', Absolute = '#ff6800'), name = NULL) +
    scale_y_continuous(limits = c(0, 1), expand = c(0, 0)) +
    labs(x = NULL, y = expression('Variance explained ('*italic(R)^2*')'), tag = 'b') +
    theme(legend.position = 'right')

p <- p_a / p_b + plot_layout(heights = c(3, 1.1))
save_plot('05_relation_absolute/relation_absolute_variance', plot = p, size = 'full', height = 150)
