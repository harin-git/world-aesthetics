#' Test cross-modal correspondence in country-level aesthetic similarity.
#'
#' Pairwise Mantel correlations compare modality-specific similarity matrices
#' of the online societies (the Tsimane are excluded; see drop_tsimane()).
#' Inference uses country-label permutations and paired country bootstraps;
#' supplementary analyses repeat the tests on the full sample including the
#' Tsimane and assess KDE bandwidth and reliability correction.
#'
#' Inputs:
#' - `processed/02_taste_space/by_iso2_low_0.5h/`
#' - `processed/02_taste_space/by_iso2_low_2h/`
#' - `processed/04_taste_similarity/aesthetic/`
#' - `data/public/meta/region.csv`
#'
#' Outputs:
#' - Tables in `results/03_cross_modal/`
#' - Plots in `figures/03_cross_modal/`
#' - Source data `source_data/Fig_3b.csv` (cross-modal Mantel matrix) and
#'   `source_data/ED_Fig_7.csv` (country-specific concordance heatmap)

source('analysis/util/setup.R')

########################################################
# SETUP
########################################################
N_PERM <- 10000
N_BOOT <- 10000
SEED <- 20260907L
TASTE_SPACE_HALF_DIR <- 'processed/02_taste_space/by_iso2_low_0.5h'
TASTE_SPACE_DOUBLE_DIR <- 'processed/02_taste_space/by_iso2_low_2h'
AESTHETIC_DIR <- 'processed/04_taste_similarity/aesthetic'
REGION_PATH <- 'data/public/meta/region.csv'
RESULTS_DIR <- 'results/03_cross_modal'
FIGURE_DIR <- '03_cross_modal'

modality_labels <- c(
    shape     = 'Shape',
    curvature = 'Curvature',
    colour    = 'Colour',
    chord     = 'Chord',
    melody    = 'Melody'
)


TSIMANE <- 'Tsimane'

# The Tsimane are dissimilar to every online society in both curvature and
# colour taste, so their 60 pairs alone create visual cross-modal correlations
# (most of the curvature-colour covariance). The main analysis therefore uses
# the online societies only

drop_tsimane <- function(mat) {
    keep <- setdiff(rownames(mat), TSIMANE)
    mat[keep, keep]
}

mats_all <- setNames(
    lapply(
        MODALITIES,
        load_similarity_square,
        dir = AESTHETIC_DIR,
        suffix = '_sim.csv'
    ),
    MODALITIES
)
stopifnot(all(map_lgl(mats_all, \(m) TSIMANE %in% rownames(m))))
mats <- map(mats_all, drop_tsimane)
stopifnot(!any(map_lgl(mats, \(m) TSIMANE %in% rownames(m))))

########################################################
# MANTEL TESTS
########################################################
# Pairwise Mantel tests (upper triangle only)
pairs <- as_tibble(
    t(combn(MODALITIES, 2)),
    .name_repair = ~ c('modality1', 'modality2')
)

run_cross_modality_tests <- function(matrices, seed = SEED) {
    test_pairs <- pairs %>%
        mutate(test_id = row_number())

    purrr::pmap_dfr(test_pairs, function(modality1, modality2, test_id) {
        message(sprintf('  %s × %s', modality1, modality2))
        mantel_test(
            matrices[[modality1]],
            matrices[[modality2]],
            n_perm = N_PERM,
            n_boot = N_BOOT,
            seed = seed + test_id - 1L,
            n_cores = 1
        ) %>%
            mutate(modality1 = modality1, modality2 = modality2, .before = r)
    }) %>%
        mutate(p_fdr = p.adjust(p_mantel, method = 'BH'))
}


symmetrise_cross_modality <- function(off_diagonal) {
    diagonal <- tibble(
        modality1   = MODALITIES,
        modality2   = MODALITIES,
        r           = 1,
        lower       = 1,
        upper       = 1,
        p_mantel    = NA_real_,
        p_fdr       = NA_real_,
        n_perm      = 0L,
        n_boot      = 0L,
        n_countries = NA_integer_
    )

    bind_rows(
        off_diagonal,
        off_diagonal %>%
            rename(original_modality1 = modality1) %>%
            mutate(
                modality1 = modality2,
                modality2 = original_modality1
            ) %>%
            select(-original_modality1),
        diagonal
    ) %>%
        mutate(
            modality1 = factor(modality1, levels = MODALITIES),
            modality2 = factor(modality2, levels = MODALITIES),
            stars = case_when(
                is.na(p_fdr)  ~ '',
                p_fdr < 0.001 ~ '***',
                p_fdr < 0.01  ~ '**',
                p_fdr < 0.05  ~ '*',
                TRUE          ~ ''
            ),
            label = if_else(
                modality1 == modality2,
                '1.00',
                sprintf('%.2f%s', round(r, 2) + 0, stars)
            )
        ) %>%
        arrange(modality1, modality2)
}


plot_cross_modality_heatmap <- function(results, title = NULL) {
    plot_df <- results %>%
        mutate(
            modality1_lab = factor(
                unname(modality_labels[as.character(modality1)]),
                levels = unname(modality_labels)
            ),
            modality2_lab = factor(
                unname(modality_labels[as.character(modality2)]),
                levels = unname(modality_labels)
            )
        )

    ggplot(plot_df, aes(modality2_lab, modality1_lab, fill = r)) +
        geom_tile(colour = 'white', linewidth = 0.4) +
        geom_text(aes(label = label), size = 2.5, family = 'Helvetica') +
        scale_fill_gradient2(
            low = COLOUR_PALETTE[2],
            mid = 'white',
            high = COLOUR_PALETTE[1],
            midpoint = 0,
            limits = c(-1, 1),
            breaks = seq(-1, 1, by = 0.5),
            name = 'Mantel r'
        ) +
        scale_x_discrete(position = 'top') +
        scale_y_discrete(limits = rev) +
        labs(title = title, x = NULL, y = NULL) +
        theme(
            aspect.ratio = 1,
            axis.ticks = element_blank(),
            axis.line = element_blank(),
            axis.text.x = element_text(
                angle = 45,
                hjust = 0,
                vjust = 0
            ),
            panel.border = element_blank(),
            legend.position = 'right',
            plot.margin = margin(18, 8, 8, 8)
        )
}


off_diag <- run_cross_modality_tests(mats)
results <- symmetrise_cross_modality(off_diag)


########################################################
# MAIN OUTPUTS
########################################################

# Unique off-diagonal + diagonal for the numerical table
save_table(
    results %>%
        filter(as.integer(modality1) <= as.integer(modality2)) %>%
        select(modality1, modality2, r, lower, upper,
               p_mantel, p_fdr, n_countries, n_perm, n_boot),
    file.path(RESULTS_DIR, 'cross_modality_mantel.csv')
)

p <- plot_cross_modality_heatmap(results)
save_source_data(
    p$data %>%
        select(modality1, modality2, modality1_lab, modality2_lab, r, lower,
               upper, p_mantel, p_fdr, n_countries, stars, label),
    'Fig_3b'
)

save_plot(
    file.path(FIGURE_DIR, 'cross_modality_similarity'),
    plot = p,
    size = 'single',
    height = 60
)


########################################################
# SUPPLEMENTARY
########################################################
# Full sample including the Tsimane -------------------------------------------
off_diag_all <- run_cross_modality_tests(mats_all, seed = SEED + 3L)
results_all <- symmetrise_cross_modality(off_diag_all)

save_table(
    results_all %>%
        filter(as.integer(modality1) <= as.integer(modality2)) %>%
        select(modality1, modality2, r, lower, upper,
               p_mantel, p_fdr, n_countries, n_perm, n_boot),
    file.path(RESULTS_DIR, 'cross_modality_mantel_with_tsimane.csv')
)

save_plot(
    file.path(FIGURE_DIR, 'cross_modality_similarity_with_tsimane'),
    plot = plot_cross_modality_heatmap(results_all),
    size = 'single',
    height = 60
)


# Bandwidth sensitivity -------------------------------------------------------
compute_bandwidth_similarity_matrices <- function(taste_space_dir) {
    taste_spaces <- load_taste_space(dir = taste_space_dir) %>%
        rename(iso2 = country) %>%
        group_by(experiment) %>%
        mutate(value = as.numeric(scale(value))) %>%
        ungroup()

    setNames(
        map(
            MODALITIES,
            \(modality) {
                compute_aesthetic_similarity(
                    taste_spaces,
                    experiments = modality,
                    method = 'pearson',
                    use = 'pairwise.complete.obs'
                )$sim_mat %>%
                    drop_tsimane()
            }
        ),
        MODALITIES
    )
}


bandwidth_specs <- tribble(
    ~bandwidth, ~title,             ~directory,             ~seed,
    '0.5h', 'Bandwidth = 0.5h', TASTE_SPACE_HALF_DIR, SEED + 1L,
    '2h', 'Bandwidth = 2h', TASTE_SPACE_DOUBLE_DIR, SEED + 2L
)

bandwidth_sensitivity <- pmap_dfr(
    bandwidth_specs,
    function(bandwidth, title, directory, seed) {
        message(sprintf('Bandwidth sensitivity: %s', bandwidth))
        bandwidth_mats <- compute_bandwidth_similarity_matrices(directory)

        run_cross_modality_tests(bandwidth_mats, seed = seed) %>%
            mutate(
                bandwidth = bandwidth,
                title = title,
                .before = 1
            )
    }
)

save_table(
    bandwidth_sensitivity %>%
        select(
            bandwidth,
            modality1,
            modality2,
            r,
            lower,
            upper,
            p_mantel,
            p_fdr,
            n_countries,
            n_perm,
            n_boot
        ),
    file.path(
        RESULTS_DIR,
        'cross_modality_bandwidth_sensitivity.csv'
    )
)

bandwidth_plots <- map2(
    bandwidth_specs$bandwidth,
    seq_len(nrow(bandwidth_specs)),
    \(bandwidth, index) {
        bandwidth_results <- bandwidth_sensitivity %>%
            filter(.data$bandwidth == .env$bandwidth)

        plot_cross_modality_heatmap(
            symmetrise_cross_modality(bandwidth_results),
            title = first(bandwidth_results$title)
        ) +
            theme(
                legend.position = if (index == 1L) 'none' else 'right'
            )
    }
)

p_bandwidth <- wrap_plots(
    bandwidth_plots,
    nrow = 1
) +
    plot_annotation(tag_levels = 'a')

save_plot(
    file.path(FIGURE_DIR, 'cross_modality_bandwidth_sensitivity'),
    plot = p_bandwidth,
    size = 'full',
    height = 75
)


# For each country and modality pair, correlate that country's similarity
# profile to all other countries across the two modalities. 

country_concordance <- pmap_dfr(
    pairs,
    function(modality1, modality2) {
        mat1 <- mats[[modality1]]
        mat2 <- mats[[modality2]]
        countries <- Reduce(
            intersect,
            list(rownames(mat1), colnames(mat1),
                 rownames(mat2), colnames(mat2))
        )

        map_dfr(countries, function(iso2) {
            partners <- setdiff(countries, iso2)
            profile1 <- mat1[iso2, partners]
            profile2 <- mat2[iso2, partners]
            complete <- is.finite(profile1) & is.finite(profile2)

            tibble(
                iso2 = iso2,
                modality1 = modality1,
                modality2 = modality2,
                n_partners = sum(complete),
                r = if (sum(complete) >= 3 &&
                        sd(profile1[complete]) > 0 &&
                        sd(profile2[complete]) > 0) {
                    cor(profile1[complete], profile2[complete])
                } else {
                    NA_real_
                }
            )
        })
    }
) %>%
    left_join(
        load_region_meta(REGION_PATH) %>%
            select(iso2, country_short, region, region_colour),
        by = 'iso2'
    ) %>%
    mutate(
        pair_type = case_when(
            modality1 %in% SENSE_MODALITIES$visual &
                modality2 %in% SENSE_MODALITIES$visual ~ 'Visual–visual',
            modality1 %in% SENSE_MODALITIES$auditory &
                modality2 %in% SENSE_MODALITIES$auditory ~
                'Auditory–auditory',
            TRUE ~ 'Cross-sense'
        ),
        pair = paste(
            unname(modality_labels[modality1]),
            unname(modality_labels[modality2]),
            sep = ' — '
        )
    ) %>%
    complete(
        nesting(iso2, country_short, region, region_colour),
        nesting(modality1, modality2, pair_type, pair)
    )

pair_order <- country_concordance %>%
    distinct(modality1, modality2, pair_type, pair) %>%
    mutate(
        pair_type = factor(
            pair_type,
            levels = c('Visual–visual', 'Auditory–auditory', 'Cross-sense')
        )
    ) %>%
    arrange(pair_type, match(modality1, MODALITIES),
            match(modality2, MODALITIES)) %>%
    pull(pair)

country_order <- country_concordance %>%
    distinct(iso2, country_short, region) %>%
    mutate(region = factor(region, levels = REGION_LEVELS)) %>%
    arrange(region, country_short) %>%
    pull(country_short)

country_concordance <- country_concordance %>%
    mutate(
        pair = factor(pair, levels = pair_order),
        country_short = factor(country_short, levels = rev(country_order)),
        region = factor(region, levels = REGION_LEVELS)
    )

save_table(
    country_concordance %>%
        select(iso2, country_short, region, modality1, modality2,
               pair_type, n_partners, r),
    file.path(RESULTS_DIR, 'cross_modality_country_concordance.csv')
)

p_country <- ggplot(
    country_concordance,
    aes(pair, country_short, fill = r)
) +
    geom_tile(colour = 'white', linewidth = 0.15) +
    facet_grid(
        rows = vars(region),
        scales = 'free_y',
        space = 'free_y',
        switch = 'y'
    ) +
    scale_fill_gradient2(
        low = COLOUR_PALETTE[2],
        mid = 'white',
        high = COLOUR_PALETTE[1],
        midpoint = 0,
        limits = c(-1, 1),
        oob = scales::squish,
        na.value = 'grey80',
        name = 'Profile r'
    ) +
    scale_x_discrete(position = 'top') +
    labs(x = NULL, y = NULL) +
    theme(
        axis.ticks = element_blank(),
        axis.line = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 0, vjust = 0),
        panel.spacing.y = unit(1.5, 'mm'),
        strip.placement = 'outside',
        strip.text.y.left = element_text(angle = 0, size = 5),
        panel.border = element_blank(),
        legend.position = 'right',
        plot.margin = margin(18, 8, 8, 8)
    )
save_source_data(
    p_country$data %>%
        select(iso2, country_short, region, region_colour, modality1,
               modality2, pair_type, pair, n_partners, r),
    'ED_Fig_7'
)

save_plot(
    file.path(FIGURE_DIR, 'cross_modality_country_concordance'),
    plot = p_country,
    size = 'full',
    height = 180
)