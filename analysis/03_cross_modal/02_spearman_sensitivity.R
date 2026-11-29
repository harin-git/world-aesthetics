#' Cross-modal associations with Spearman taste similarity (sensitivity).
#'
#' Method: Repeat the primary pairwise Mantel tests after replacing the
#' Pearson taste-similarity matrices with Spearman ones (same 300 x 300 maps,
#' same online populations (Tsimane excluded), 10,000 country-label permutations and 10,000 paired
#' country bootstraps, BH across the ten modality pairs). Helper functions
#' and constants are taken from 01_cross-modal_similarity.R without running it.
#'
#' Inputs:
#' - `processed/04_taste_similarity/aesthetic/*_spearman_sim.csv`
#' - `analysis/03_cross_modal/01_cross-modal_similarity.R` (helpers)
#'
#' Outputs:
#' - `results/03_cross_modal/cross_modality_spearman_sensitivity.csv`

source('analysis/util/setup.R')

HELPERS <- c('N_PERM', 'N_BOOT', 'SEED', 'AESTHETIC_DIR', 'RESULTS_DIR',
             'FIGURE_DIR', 'modality_labels', 'pairs',
             'run_cross_modality_tests', 'symmetrise_cross_modality',
             'plot_cross_modality_heatmap', 'TSIMANE', 'drop_tsimane')
for (e in parse('analysis/03_cross_modal/01_cross-modal_similarity.R')) {
    if (is.call(e) && identical(e[[1]], as.name('<-')) &&
        is.name(e[[2]]) && as.character(e[[2]]) %in% HELPERS) eval(e)
}
stopifnot(all(map_lgl(HELPERS, exists)))

spearman_mats <- setNames(
    lapply(MODALITIES, \(m) load_similarity_square(
        m, dir = AESTHETIC_DIR, suffix = '_spearman_sim.csv') %>%
            drop_tsimane()),
    MODALITIES
)

spearman <- run_cross_modality_tests(spearman_mats, seed = SEED + 10L)

save_table(
    spearman %>%
        select(modality1, modality2, r, lower, upper, p_mantel, p_fdr,
               n_countries, n_perm, n_boot),
    file.path(RESULTS_DIR, 'cross_modality_spearman_sensitivity.csv')
)
print(spearman %>% select(modality1, modality2, r, p_fdr, n_countries))
