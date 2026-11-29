#' Compare predictors of society-level universality contrasts.
#'
#' For each universality hypothesis, Pearson correlations relate the
#' society-level z-liking contrast to selected country-level predictors.
#' Tsimane is excluded because the predictors describe online societies.
#'
#' Inputs:
#'   - results/06_universality/*_society_results.csv
#'   - data/public/meta/national_indicators.csv
#'
#' Outputs:
#'   - results/06_universality/predictor_correlations.csv
#'   - results/06_universality/predictor_significance_summary.csv
#'   - figures/06_universality/predictors.png
#'   - source_data/ED_Fig_8.csv (correlations, CIs and stars as plotted)

source('analysis/util/setup.R')


########################################################
# SETUP
########################################################
PREDICTORS <- c(
    'glo',
    'hdi',
    'urb',
    'edu',
    'gdp',
    'web'
)

PREDICTOR_SHORT_LABELS <- c(
    glo = 'KOFGI',
    hdi = 'HDI',
    urb = 'Urbanisation',
    edu = 'Education',
    gdp = 'GDP',
    web = 'Internet'
)

PREDICTORS_PATH <- 'data/public/meta/national_indicators.csv'
RESULTS_DIR <- 'results/06_universality'
FIGURE_PATH <- '06_universality/predictors'


########################################################
# DATA
########################################################
predictor_data <- load_predictors(PREDICTORS_PATH)

predictor_plot_labels <- function(predictors) {
    short_labels <- unname(PREDICTOR_SHORT_LABELS[predictors])
    full_labels <- unname(PREDICTOR_LABELS[predictors])
    coalesce(short_labels, full_labels, predictors)
}

society_results <- map_dfr(
    UNIVERSALITY_HYPOTHESES$hypothesis_id,
    function(hypothesis_id) {
        read_csv(
            file.path(
                RESULTS_DIR,
                sprintf('%s_society_results.csv', hypothesis_id)
            ),
            show_col_types = FALSE
        )
    }
)


########################################################
# PREDICTOR CORRELATIONS
########################################################
predictor_correlations <- society_results %>%
    group_split(hypothesis_id) %>%
    map_dfr(function(hypothesis_results) {
        hypothesis_id <- unique(hypothesis_results$hypothesis_id)

        hypothesis_results %>%
            left_join(predictor_data, by = 'iso2') %>%
            correlate_effect_with_predictors(predictors = PREDICTORS) %>%
            mutate(
                hypothesis_id = hypothesis_id,
                .before = predictor
            )
    }) %>%
    left_join(
        UNIVERSALITY_HYPOTHESES %>%
            select(hypothesis_id, no, modality, candidate),
        by = 'hypothesis_id'
    ) %>%
    group_by(hypothesis_id) %>%
    mutate(
        n_predictors_tested = sum(is.finite(p_value)),
        p_fdr = {
            valid <- is.finite(p_value)
            adjusted <- rep(NA_real_, n())
            adjusted[valid] <- p.adjust(
                p_value[valid],
                method = 'BH'
            )
            adjusted
        },
        significance = case_when(
            p_fdr < 0.001 ~ '***',
            p_fdr < 0.01 ~ '**',
            p_fdr < 0.05 ~ '*',
            TRUE ~ ''
        ),
        label_y = pmin(ci_upper + 0.07, 0.95)
    ) %>%
    ungroup() %>%
    mutate(
        predictor = factor(predictor, levels = PREDICTORS),
        predictor_label = factor(
            predictor_label,
            levels = unname(PREDICTOR_LABELS[PREDICTORS])
        ),
        predictor_plot_label = factor(
            predictor_plot_labels(as.character(predictor)),
            levels = predictor_plot_labels(PREDICTORS)
        ),
        panel_label = factor(
            sprintf('H%d: %s', no, candidate),
            levels = UNIVERSALITY_HYPOTHESES %>%
                arrange(no) %>%
                transmute(label = sprintf('H%d: %s', no, candidate)) %>%
                pull(label)
        )
    ) %>%
    arrange(no, predictor)

save_table(
    predictor_correlations %>%
        mutate(across(where(is.factor), as.character)),
    file.path(RESULTS_DIR, 'predictor_correlations.csv')
)

predictor_significance_summary <- predictor_correlations %>%
    group_by(predictor, predictor_label) %>%
    summarise(
        n_hypotheses_tested = sum(is.finite(p_fdr)),
        n_significant = sum(p_fdr < 0.05, na.rm = TRUE),
        proportion_significant = if_else(
            n_hypotheses_tested > 0,
            n_significant / n_hypotheses_tested,
            NA_real_
        ),
        .groups = 'drop'
    ) %>%
    arrange(predictor)

save_table(
    predictor_significance_summary %>%
        mutate(across(where(is.factor), as.character)),
    file.path(RESULTS_DIR, 'predictor_significance_summary.csv')
)


########################################################
# FIGURE
########################################################
predictor_plot <- ggplot(
    predictor_correlations,
    aes(x = predictor, y = r, fill = predictor)
) +
    geom_hline(
        yintercept = 0,
        colour = 'grey60',
        linewidth = 0.25
    ) +
    geom_col(
        width = 0.65,
        colour = 'black',
        linewidth = 0.25
    ) +
    geom_errorbar(
        aes(ymin = ci_lower, ymax = ci_upper),
        width = 0.15,
        linewidth = 0.3
    ) +
    geom_text(
        aes(
            y = label_y,
            label = significance
        ),
        size = 2.5,
        fontface = 'bold',
        vjust = 0
    ) +
    facet_wrap(
        ~ panel_label,
        ncol = 4
    ) +
    scale_fill_manual(
        values = setNames(
            COLOUR_PALETTE[seq_along(PREDICTORS)],
            PREDICTORS
        ),
        breaks = PREDICTORS,
        labels = predictor_plot_labels(PREDICTORS),
        name = NULL
    ) +
    scale_y_continuous(
        limits = c(-1, 1),
        breaks = seq(-1, 1, by = 0.5)
    ) +
    labs(
        x = NULL,
        y = 'Pearson correlation with support-oriented society contrast'
    ) +
    theme(
        axis.text.x = element_blank(),
        axis.ticks.x = element_blank(),
        legend.position = 'inside',
        legend.position.inside = c(0.875, 0.13),
        legend.justification = c(0.5, 0.5),
        panel.spacing = unit(2, 'mm')
    ) +
    guides(
        fill = guide_legend(
            ncol = 1,
            byrow = TRUE
        )
    )

save_source_data(
    predictor_plot$data %>%
        select(no, hypothesis_id, candidate, modality, panel_label, predictor,
               predictor_plot_label, r, ci_lower, ci_upper, n_countries,
               p_value, p_fdr, significance, label_y),
    'ED_Fig_8'
)

save_plot(
    FIGURE_PATH,
    plot = predictor_plot,
    size = 'full',
    height = 185
)
