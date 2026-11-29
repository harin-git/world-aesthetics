#' Supplementary figure for region-of-interest sensitivity.
#'
#' Inputs:
#'   - results/06_universality/roi_sensitivity_summary.csv
#'   - results/06_universality/curvature_sag_sensitivity_summary.csv
#' Outputs:
#'   - figures/06_universality/roi_sensitivity.png

source('analysis/util/setup.R')

width <- read_csv('results/06_universality/roi_sensitivity_summary.csv',
                  show_col_types = FALSE)
sag <- read_csv('results/06_universality/curvature_sag_sensitivity_summary.csv',
                show_col_types = FALSE)
labels <- width %>% distinct(hypothesis_id, no, candidate)

exact_ci <- function(k, n) {
    ci <- map2(k, n, \(x, m) binom.test(x, m)$conf.int)
    tibble(ci_lower = map_dbl(ci, 1), ci_upper = map_dbl(ci, 2))
}

tidy_rates <- function(df, settings, setting_labels) {
    df %>%
        bind_cols(exact_ci(df$raw_n_sig, df$n_online)) %>%
        transmute(
            hypothesis_id, setting = factor(setting, settings, setting_labels),
            raw = raw_n_sig / n_online, fdr = fdr_n_sig / n_online,
            ci_lower, ci_upper
        ) %>%
        left_join(labels, by = 'hypothesis_id') %>%
        mutate(candidate = fct_reorder(sprintf('H%s %s', no, candidate), no))
}

width_rates <- tidy_rates(width, c('restricted', 'primary', 'relaxed'),
                          c('Restricted', 'Primary', 'Relaxed'))
sag_rates <- tidy_rates(sag, c('restricted', 'central', 'relaxed'),
                        c('Restricted', 'Central', 'Relaxed'))
stopifnot(!anyNA(width_rates$candidate), !anyNA(sag_rates$candidate))

rate_panel <- function(df, ncol) {
    long <- df %>%
        pivot_longer(c(raw, fdr), names_to = 'criterion', values_to = 'rate') %>%
        mutate(criterion = factor(criterion, c('raw', 'fdr'),
                                  c('Raw P < 0.05', 'BH q < 0.05')))
    ggplot(long, aes(setting, rate, group = criterion, shape = criterion,
                     linetype = criterion)) +
        geom_errorbar(data = df, aes(setting, ymin = ci_lower, ymax = ci_upper),
                      inherit.aes = FALSE, width = 0.12, linewidth = 0.3) +
        geom_line(linewidth = 0.35) +
        geom_point(size = 1.4) +
        facet_wrap(~ candidate, ncol = ncol, labeller = label_wrap_gen(24)) +
        scale_shape_manual(values = c(16, 2), name = NULL) +
        scale_linetype_manual(values = c('solid', 'dashed'), name = NULL) +
        scale_y_continuous(labels = scales::label_percent(accuracy = 1),
                           limits = c(0, 1)) +
        labs(x = NULL, y = 'Online societies') +
        theme(axis.text.x = element_text(angle = 35, hjust = 1),
              strip.text = element_text(size = 6.5),
              legend.position = 'bottom')
}

# The spacer keeps panel b facets the same width as panel a.
p <- (rate_panel(width_rates, 5) + labs(tag = 'a') + theme(legend.position = 'none')) /
    wrap_plots(rate_panel(sag_rates, 3) + labs(tag = 'b'), plot_spacer(),
               widths = c(3, 2)) +
    plot_layout(heights = c(2, 1.15))

save_plot('06_universality/roi_sensitivity', plot = p, size = 'full', height = 165)
