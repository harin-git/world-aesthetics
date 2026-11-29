#' Plot relational and absolute preference curves at 0.5h and 2h.
#'
#' Inputs:
#'   - processed/05_relation_absolute/1d_kde/{0.5h,2h}/all_1d_marginals.csv
#'   - analysis/05_relation_absolute/02_plot_taste_space_marginals.R (helpers)
#' Outputs:
#'   - figures/05_relation_absolute/marginals_bandwidth_sensitivity.png

source('analysis/util/setup.R')
source('analysis/05_relation_absolute/_config.R')
source('analysis/06_universality/_regions.R')

# Load the helper functions only, not the primary figure code.
helpers <- c('modality_labels', 'plot_marginal_panel', 'plot_marginal_strip')
for (e in parse('analysis/05_relation_absolute/02_plot_taste_space_marginals.R')) {
    if (is.call(e) && identical(e[[1]], as.name('<-')) &&
        as.character(e[[2]]) %in% helpers) eval(e)
}
stopifnot(all(map_lgl(helpers, exists)))

# No hypothesis-region bands at the sensitivity bandwidths.
roi_boxes <- function(plot_df, modality, component) {
    tibble(xmin = double(), xmax = double(), ymin = double(), ymax = double())
}

read_marginals <- function(bandwidth) {
    read_csv(file.path('processed/05_relation_absolute/1d_kde', bandwidth,
                       'all_1d_marginals.csv'), show_col_types = FALSE) %>%
        mutate(
            experiment = factor(experiment, levels = MODALITIES),
            component = factor(component, levels = c('Relational', 'Absolute')),
            cluster = factor(cluster, levels = c('Online', 'Small-scale'))
        )
}

bandwidth_block <- function(bandwidth, tags) {
    df <- read_marginals(bandwidth)
    rel <- plot_marginal_strip(df, 'Relational', show_titles = TRUE)
    abs <- plot_marginal_strip(df, 'Absolute', show_titles = FALSE)
    rel[[1]] <- rel[[1]] + labs(tag = tags[1])
    abs[[1]] <- abs[[1]] + labs(tag = tags[2])
    wrap_elements(full = (rel / abs) +
        plot_annotation(title = sprintf('Bandwidth = %s', bandwidth),
                        theme = theme(plot.title = element_text(hjust = 0.5, size = 8))))
}

p <- bandwidth_block('0.5h', c('a', 'b')) / bandwidth_block('2h', c('c', 'd'))
save_plot('05_relation_absolute/marginals_bandwidth_sensitivity', plot = p,
          size = 'full', height = 150)
