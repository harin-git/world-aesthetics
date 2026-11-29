#' Plot global taste spaces at half and twice the reference bandwidth.
#'
#' Method: Average the population surfaces of each modality (equal weight)
#' from the 0.5h and 2h 100 x 100 sensitivity sets, plot them as two rows
#' (a, 0.5h; b, 2h), and correlate each with the reference-bandwidth global map
#' on the same 100 x 100 grid.
#'
#' Inputs:
#'   - processed/02_taste_space/by_iso2_low/*.csv (reference bandwidth h)
#'   - processed/02_taste_space/by_iso2_low_0.5h/*.csv
#'   - processed/02_taste_space/by_iso2_low_2h/*.csv
#'   - analysis/02_taste_space/02_plot_space.R (global_2d() plotting helper)
#' Outputs:
#'   - results/02_taste_space/global_bandwidth_sensitivity.csv
#'   - figures/02_taste_space/global_taste_space_half_two.png

source('analysis/util/setup.R')
library(ggh4x)

RESULTS_DIR <- 'results/02_taste_space'
dir.create(RESULTS_DIR, recursive = TRUE, showWarnings = FALSE)

# Reuse the plotting helper without running the rest of 02_plot_space.R.
region_meta <- load_region_meta(path = 'data/public/meta/region.csv')
for (e in parse('analysis/02_taste_space/02_plot_space.R')) {
    if (is.call(e) && identical(e[[1]], as.name('<-')) &&
        identical(e[[2]], as.name('global_2d'))) eval(e)
}
stopifnot(exists('global_2d'))

global_mean <- function(dir) {
    load_from_folder(path = dir) %>%
        group_by(experiment, x, y) %>%
        summarise(value = mean(value), n_populations = n(), .groups = 'drop')
}
reference <- global_mean('processed/02_taste_space/by_iso2_low')
half <- global_mean('processed/02_taste_space/by_iso2_low_0.5h')
double <- global_mean('processed/02_taste_space/by_iso2_low_2h')

correlate <- function(sensitivity, label) {
    sensitivity %>%
        inner_join(reference, by = c('experiment', 'x', 'y'),
                   suffix = c('', '_ref')) %>%
        group_by(modality = experiment) %>%
        summarise(r = cor(value, value_ref), n_populations = first(n_populations),
                  .groups = 'drop') %>%
        mutate(bandwidth = label, .before = 1)
}
correlations <- bind_rows(correlate(half, '0.5h'), correlate(double, '2h')) %>%
    arrange(bandwidth, match(modality, MODALITIES))
stopifnot(all(table(correlations$bandwidth) == length(MODALITIES)))
save_table(correlations, file.path(RESULTS_DIR, 'global_bandwidth_sensitivity.csv'))
print(correlations)

row_plots <- function(data, tag) {
    plots <- map(MODALITIES, \(m) global_2d(data, m) +
                     labs(title = str_to_title(m)) +
                     theme(plot.title = element_text(size = 8, hjust = 0.5), aspect.ratio = 1))
    plots[[1]] <- plots[[1]] + labs(tag = tag)
    plots
}
p <- wrap_plots(c(row_plots(half, 'a'), row_plots(double, 'b')), nrow = 2)
save_plot('02_taste_space/global_taste_space_half_two', plot = p,
          size = 'full', height = 88)
