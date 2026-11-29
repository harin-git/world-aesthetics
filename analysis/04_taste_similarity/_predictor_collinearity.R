#' Collinearity among predictor similarity matrices.
#'
#' Each cell is the Mantel r (Pearson on aligned upper triangles) between two
#' country–country similarity matrices. That is the collinearity that enters
#' multiple Mantel, not the country-level correlation of the raw variables.
#' Each pair uses its own country intersection.
#'
#' Inputs:
#' - `data/public/meta/country_pairs/`
#'
#' Outputs:
#' - `results/04_taste_similarity/predictor_mantel_collinearity.csv`
#' - `figures/04_taste_similarity/si_predictor_collinearity.png`

source('analysis/util/setup.R')

########################################################
# SETUP
########################################################
OTHER_DIR <- 'data/public/meta/country_pairs'
RESULTS_DIR <- 'results/04_taste_similarity'
FIGURE_DIR <- '04_taste_similarity'
# The five country-pair factors of Fig. 3c (Supplementary Fig. 12b).
PREDICTORS <- c('glo', 'edu', 'lang', 'rel', 'geo')

pair_cor <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)
    if (sum(ok) < 3) {
        return(NA_real_)
    }
    suppressWarnings(stats::cor(x[ok], y[ok]))
}

mantel_r_pair <- function(a, b) {
    countries <- Reduce(
        intersect,
        list(rownames(a), colnames(a), rownames(b), colnames(b))
    )
    if (length(countries) < 4) {
        return(tibble(r = NA_real_, n_countries = length(countries)))
    }
    a <- a[countries, countries]
    b <- b[countries, countries]
    upper <- upper.tri(a)
    tibble(r = pair_cor(a[upper], b[upper]), n_countries = length(countries))
}

########################################################
# COMPUTE MATRIX CORRELATIONS
########################################################
mats <- setNames(
    lapply(
        PREDICTORS,
        load_similarity_square,
        dir = OTHER_DIR,
        suffix = '_sim.csv'
    ),
    PREDICTORS
)

pairs <- as_tibble(
    t(combn(PREDICTORS, 2)),
    .name_repair = ~ c('var1', 'var2')
)

off_diag <- pmap_dfr(pairs, function(var1, var2) {
    mantel_r_pair(mats[[var1]], mats[[var2]]) %>%
        mutate(var1 = var1, var2 = var2, .before = 1)
})

diag_rows <- tibble(
    var1 = PREDICTORS,
    var2 = PREDICTORS,
    r = 1,
    n_countries = NA_integer_
)

results <- bind_rows(
    off_diag,
    off_diag %>%
        mutate(tmp = var1, var1 = var2, var2 = tmp) %>%
        select(-tmp),
    diag_rows
)

# Cluster by correlation profile so collinear blocks sit together.
r_wide <- results %>%
    mutate(var1 = factor(var1, levels = PREDICTORS),
           var2 = factor(var2, levels = PREDICTORS)) %>%
    arrange(var1, var2) %>%
    pivot_wider(id_cols = var1, names_from = var2, values_from = r) %>%
    column_to_rownames('var1') %>%
    as.matrix()
r_wide <- r_wide[PREDICTORS, PREDICTORS]
ord <- PREDICTORS[hclust(dist(r_wide), method = 'average')$order]
lab_ord <- unname(PREDICTOR_LABELS[ord])

plot_df <- results %>%
    mutate(
        var1_lab = factor(unname(PREDICTOR_LABELS[var1]), levels = lab_ord),
        var2_lab = factor(unname(PREDICTOR_LABELS[var2]), levels = lab_ord),
        label = if_else(var1 == var2, '', sprintf('%.2f', r))
    )

save_table(
    results %>%
        filter(match(var1, PREDICTORS) <= match(var2, PREDICTORS)) %>%
        mutate(
            var1_lab = unname(PREDICTOR_LABELS[var1]),
            var2_lab = unname(PREDICTOR_LABELS[var2])
        ) %>%
        select(var1, var2, var1_lab, var2_lab, r, n_countries),
    file.path(RESULTS_DIR, 'predictor_mantel_collinearity.csv')
)

print(off_diag %>%
          mutate(var1_lab = unname(PREDICTOR_LABELS[var1]),
                 var2_lab = unname(PREDICTOR_LABELS[var2])) %>%
          arrange(desc(abs(r))) %>%
          select(var1_lab, var2_lab, r, n_countries) %>%
          head(20))


########################################################
# PLOT CORRELATION HEATMAP
########################################################
p_collinearity <- ggplot(plot_df, aes(var2_lab, var1_lab, fill = r)) +
    geom_tile(colour = 'white', linewidth = 0.25) +
    geom_text(aes(label = label), size = 1.6, family = 'Helvetica') +
    scale_fill_gradient2(
        low = '#B2182B', mid = 'white', high = '#2166AC',
        midpoint = 0, limits = c(-1, 1), breaks = seq(-1, 1, by = 0.5),
        name = 'Mantel r'
    ) +
    scale_x_discrete(position = 'top') +
    scale_y_discrete(limits = rev) +
    labs(x = NULL, y = NULL) +
    theme(
        aspect.ratio = 1,
        axis.ticks = element_blank(),
        axis.line = element_blank(),
        axis.text.x = element_text(
            angle = 45,
            hjust = 0,
            vjust = 0,
            size = 6
        ),
        axis.text.y = element_text(size = 6),
        panel.border = element_blank(),
        legend.position = 'right',
        plot.margin = margin(18, 8, 8, 8)
    )

save_plot(
    file.path(FIGURE_DIR, 'si_predictor_collinearity'),
    plot = p_collinearity,
    size = 'custom',
    width = 140,
    height = 140
)
