#' Supplementary figure: modality-level Mantel correlations with predictors.
#'
#' Inputs:
#' - results/04_taste_similarity/correlation_by_modality.csv
#' - results/04_taste_similarity/correlation_by_sense.csv
#' Outputs:
#' - figures/04_taste_similarity/si_modality_predictors.{png,pdf}

source('analysis/util/setup.R')

modality_levels <- c('shape', 'curvature', 'colour', 'chord', 'melody')
sense_levels <- c('visual', 'auditory')
row_labels <- c(
    visual = 'Visual (all)', shape = 'Shape', curvature = 'Curvature',
    colour = 'Colour', auditory = 'Auditory (all)', chord = 'Chord',
    melody = 'Melody'
)
row_order <- c('visual', 'shape', 'curvature', 'colour',
               'auditory', 'chord', 'melody')
sense_of <- c(visual = 'Visual', shape = 'Visual', curvature = 'Visual',
              colour = 'Visual', auditory = 'Auditory', chord = 'Auditory',
              melody = 'Auditory')

modality <- read_csv('results/04_taste_similarity/correlation_by_modality.csv',
                     show_col_types = FALSE) %>%
    rename(group = modality)
sense <- read_csv('results/04_taste_similarity/correlation_by_sense.csv',
                  show_col_types = FALSE) %>%
    rename(group = sense)
stopifnot(setequal(unique(modality$group), modality_levels),
          setequal(unique(sense$group), sense_levels))

plot_df <- bind_rows(modality, sense) %>%
    mutate(
        row = factor(row_labels[group], levels = rev(row_labels[row_order])),
        sense = factor(sense_of[group], levels = c('Visual', 'Auditory')),
        pooled = group %in% sense_levels,
        significant = p_fdr < 0.05,
        variable_clean = factor(variable_clean,
                                levels = c('HDI', 'Language', 'Religion',
                                           'Geography'))
    )

p <- ggplot(plot_df, aes(r, row, colour = sense)) +
    geom_vline(xintercept = 0, linewidth = 0.25, colour = 'grey60') +
    geom_errorbar(aes(xmin = lower, xmax = upper), width = 0, orientation = 'y',
                   linewidth = 0.4) +
    geom_point(aes(shape = significant, size = pooled), fill = 'white',
               stroke = 0.5) +
    facet_wrap(~ variable_clean, nrow = 1) +
    scale_colour_manual(values = c(Visual = COLOUR_PALETTE[2],
                                   Auditory = COLOUR_PALETTE[1]),
                        name = NULL) +
    scale_shape_manual(values = c(`TRUE` = 16, `FALSE` = 21),
                       labels = c(`TRUE` = 'BH q < 0.05',
                                  `FALSE` = 'n.s.'),
                       name = NULL) +
    scale_size_manual(values = c(`TRUE` = 2, `FALSE` = 1.3), guide = 'none') +
    scale_x_continuous(breaks = c(-0.2, 0, 0.2, 0.4, 0.6)) +
    labs(x = 'Mantel r', y = NULL) +
    theme(legend.position = 'bottom',
          panel.spacing = unit(3, 'mm'))

save_plot('04_taste_similarity/si_modality_predictors', plot = p,
          size = 'full', height = 70, pdf = TRUE)
