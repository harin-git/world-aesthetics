#' Relate aesthetic similarity to country-level predictors.
#'
#' Mantel tests compare each modality- or sense-specific aesthetic similarity
#' matrix with globalisation (KOF Globalisation Index, as in Fig. 5),
#' education, geographic, linguistic, and religious matrices. The per-modality results
#' form Fig. 3c; the sense-pooled results are kept for reference.
#' Country permutations and paired bootstraps account for dyadic dependence.
#'
#' Inputs:
#' - `processed/04_taste_similarity/aesthetic/`
#' - `data/public/meta/country_pairs/`
#'
#' Outputs:
#' - Correlation tables in `results/04_taste_similarity/`
#' - Correlation plots in `figures/04_taste_similarity/`
#' - Source data `source_data/Fig_3c.csv` (modality x factor Mantel matrix)

source('analysis/util/setup.R')

########################################################
# SETUP
########################################################
N_PERM <- 10000
N_BOOT <- 10000
AESTHETIC_DIR <- 'processed/04_taste_similarity/aesthetic'
OTHER_DIR <- 'data/public/meta/country_pairs'
RESULTS_DIR <- 'results/04_taste_similarity'
FIGURE_DIR <- '04_taste_similarity'
PREDICTORS <- c('glo', 'geo', 'lang', 'rel', 'edu')
# Globalisation is the KOF Globalisation Index, as in Fig. 5; education is
# learning-adjusted years of schooling (Our World in Data).
FIG_PREDICTOR_LABELS <- c(
    glo  = 'Globalisation',
    geo  = 'Geography',
    lang = 'Language',
    rel  = 'Religion',
    edu  = 'Education'
)
# Top-to-bottom order of the factors in the figures (globalisation last).
PLOT_ORDER <- c('geo', 'lang', 'rel', 'edu', 'glo')

modality_labels <- c(
    shape = 'Shape',
    curvature = 'Curvature',
    colour = 'Colour',
    chord = 'Chord',
    melody = 'Melody'
)


########################################################
# MANTEL CORRELATION FUNCTION
########################################################
correlate_aesthetic_group <- function(group, predictors, grouping,
                                      n_perm = N_PERM,
                                      n_boot = N_BOOT,
                                      n_cores = detect_cores()) {
    target <- load_similarity_square(
        group,
        dir = AESTHETIC_DIR,
        suffix = '_sim.csv'
    )

    # Correlate each predictor using mantel test
    map_dfr(predictors, function(variable) {
        message(sprintf('  %s × %s', group, variable))
        predictor <- load_similarity_square(
            variable,
            dir = OTHER_DIR,
            suffix = '_sim.csv'
        )
        mantel_test(
            target, predictor,
            n_perm = n_perm,
            n_boot = n_boot,
            n_cores = n_cores
        ) %>%
            mutate(
                !!grouping := group,
                variable = variable,
                variable_clean = unname(FIG_PREDICTOR_LABELS[variable]),
                .before = r
            )
    }) %>%
        mutate(p_fdr = p.adjust(p_mantel, method = 'BH'))
}

correlate_modality <- function(modality, predictors, ...) {
    correlate_aesthetic_group(
        modality, predictors, grouping = 'modality', ...
    )
}

correlate_sense <- function(sense, predictors, ...) {
    correlate_aesthetic_group(
        sense, predictors, grouping = 'sense', ...
    )
}


########################################################
# PLOTTING FUNCTION
########################################################
plot_aesthetic_correlations <- function(results,
                                        grouping = c('modality', 'sense')) {
    grouping <- match.arg(grouping)
    dodge <- position_dodge(width = 0.8, reverse = TRUE)

    plot_df <- results %>%
        mutate(
            sense = if (grouping == 'modality') {
                if_else(
                    modality %in% c('shape', 'curvature', 'colour'),
                    'Visual',
                    'Auditory'
                )
            } else {
                str_to_title(sense)
            },
            sense = factor(sense, levels = c('Visual', 'Auditory')),
            variable_clean = factor(
                variable_clean,
                levels = rev(unname(FIG_PREDICTOR_LABELS[PLOT_ORDER]))
            )
        )

    if (grouping == 'modality') {
        plot_df <- plot_df %>%
            mutate(modality = factor(
                modality,
                levels = MODALITIES,
                labels = unname(modality_labels[MODALITIES])
            ))
    }

    ggplot(
        plot_df,
        aes(variable_clean, r, group = .data[[grouping]])
    ) +
        geom_hline(yintercept = 0, linewidth = 0.2, linetype = 'dashed') +
        geom_point(
            position = dodge,
            size = 0.5
        ) +
        geom_errorbar(
            aes(ymin = lower, ymax = upper),
            position = dodge,
            colour = 'grey50',
            linewidth = 0.1,
            width = 0
        ) +
        scale_colour_manual(
            values = c(Visual = '#0072B2', Auditory = '#D55E00')
        ) +
        labs(
            x = NULL,
            y = 'Mantel r'
        ) +
        theme(
            legend.position = 'none'
        ) +
        coord_flip()
}

plot_modality_correlations <- function(results) {
    # Fig. 3c: heatmap in the style of the Fig. 3b cross-modal matrix. Columns
    # are modalities, rows the societal factors (globalisation last); each cell
    # shows the Mantel r with permutation BH stars (within each modality).
    plot_df <- results %>%
        mutate(
            modality = factor(
                modality,
                levels = MODALITIES,
                labels = unname(modality_labels[MODALITIES])
            ),
            variable_clean = factor(
                variable_clean,
                levels = unname(FIG_PREDICTOR_LABELS[PLOT_ORDER])
            ),
            stars = case_when(
                p_fdr < 0.001 ~ '***',
                p_fdr < 0.01 ~ '**',
                p_fdr < 0.05 ~ '*',
                TRUE ~ ''
            ),
            label = sprintf('%.2f%s', round(r, 2) + 0, stars)
        )

    ggplot(plot_df, aes(modality, variable_clean, fill = r)) +
        geom_tile(colour = 'white', linewidth = 0.4) +
        geom_text(aes(label = label), size = 2.5, family = 'Helvetica') +
        scale_fill_gradient2(
            low = COLOUR_PALETTE[2],
            mid = 'white',
            high = COLOUR_PALETTE[1],
            midpoint = 0,
            limits = c(-0.4, 0.4),
            breaks = c(-0.4, -0.2, 0, 0.2, 0.4),
            oob = scales::squish,
            name = 'Mantel r'
        ) +
        scale_x_discrete(position = 'top') +
        scale_y_discrete(limits = rev) +
        # Same grid size as the Fig. 3b matrix (also 5 x 5), so the two panels
        # match despite different axis-label widths.
        ggh4x::force_panelsizes(rows = unit(42.4, 'mm'), cols = unit(42.4, 'mm')) +
        labs(x = NULL, y = NULL) +
        theme(
            axis.ticks = element_blank(),
            axis.line = element_blank(),
            axis.text.x = element_text(angle = 45, hjust = 0, vjust = 0),
            panel.border = element_blank(),
            legend.position = 'right',
            plot.margin = margin(18, 8, 8, 8)
        )
}

plot_sense_correlations <- function(results) {
    plot_aesthetic_correlations(results, grouping = 'sense')
}


########################################################
# CORRELATION BY MODALITY AND SENSE
########################################################
n_cores <- 4

# Modality x factors
modality_results <- map_dfr(MODALITIES, function(modality) {
    message(sprintf('Modality: %s', modality))
    correlate_modality(
        modality,
        PREDICTORS,
        n_cores = n_cores
    )
})

save_table(
    modality_results,
    file.path(RESULTS_DIR, 'correlation_by_modality.csv')
)

p_modality <- plot_modality_correlations(modality_results)
save_source_data(
    p_modality$data %>%
        select(modality, variable, variable_clean, r, lower, upper,
               p_mantel, p_fdr, n_countries, stars, label),
    'Fig_3c'
)
save_plot(
    file.path(FIGURE_DIR, 'correlation_by_modality'),
    plot = p_modality,
    size = 'single',
    height = 60,
    pdf = TRUE
)

# Sense x factors
sense_results <- map_dfr(names(SENSE_MODALITIES), function(sense) {
    message(sprintf('Sense: %s', sense))
    correlate_sense(
        sense,
        PREDICTORS,
        n_cores = n_cores
    )
})

save_table(
    sense_results,
    file.path(RESULTS_DIR, 'correlation_by_sense.csv')
)

p_sense <- plot_sense_correlations(sense_results)
save_plot(
    file.path(FIGURE_DIR, 'correlation_by_sense'),
    plot = p_sense,
    size = 'single',
    height = 50
)
