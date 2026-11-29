#' Compute aesthetic similarity between countries.
#'
#' Pearson correlations compare standardised KDE surfaces globally, by sense,
#' and by modality. Spearman, reliability-corrected, complete-country, MDS,
#' pair-coverage, and distance-to-mean outputs support sensitivity checks.
#'
#' Inputs:
#' - `processed/02_taste_space/by_iso2_high/`
#' - `results/02_taste_space/population_taste_space_split_half_summary.csv`
#' - `data/public/meta/region.csv`
#'
#' Outputs:
#' - Similarity, MDS, and distance tables in
#'   `processed/04_taste_similarity/aesthetic/`
#' - Diagnostics in `results/04_taste_similarity/`

source('analysis/util/setup.R')

########################################################
# SETUP
########################################################
TASTE_SPACE_DIR <- 'processed/02_taste_space/by_iso2_high'
REGION_PATH <- 'data/public/meta/region.csv'
AESTHETIC_TABLE_DIR <- 'processed/04_taste_similarity/aesthetic'
AESTHETIC_RESULTS_DIR <- 'results/04_taste_similarity'
RELIABILITY_PATH <- file.path(
    'results/02_taste_space',
    'population_taste_space_split_half_summary.csv'
)

reliability <- read_csv(
    RELIABILITY_PATH,
    show_col_types = FALSE
)

region_meta <- load_region_meta(REGION_PATH)
aes_df <- load_taste_space(TASTE_SPACE_DIR) %>%
    rename(iso2 = country) %>%
    group_by(experiment) %>%
    mutate(value = as.numeric(scale(value))) %>%
    ungroup()


########################################################
# COMPUTE SIMILARITY
########################################################
aesthetic_groups <- c('global_aesthetics', names(SENSE_MODALITIES), MODALITIES)
coverage_rows <- list()
diagnostic_rows <- list()
reliability_rows <- list()

for (modality in aesthetic_groups) {
    message(sprintf('Computing %s similarity', modality))

    experiments <- if (modality == 'global_aesthetics') {
        MODALITIES
    } else if (modality %in% names(SENSE_MODALITIES)) {
        SENSE_MODALITIES[[modality]]
    } else {
        modality
    }
    filter_df <- aes_df %>% filter(experiment %in% experiments)
    similarity <- compute_aesthetic_similarity(
        aes_df, experiments,
        method = 'pearson', use = 'pairwise.complete.obs'
    )
    cor_mat <- similarity$sim_mat
    countries <- colnames(cor_mat)
    coverage_rows[[modality]] <- similarity$coverage %>%
        mutate(variable = modality, .before = country1)


    # Save tables. Pearson is main while Spearman is sensitivity check.
    save_table(
        as.data.frame(cor_mat),
        file.path(AESTHETIC_TABLE_DIR, sprintf('%s_sim.csv', modality))
    )

    spearman <- compute_aesthetic_similarity(
        aes_df, experiments,
        method = 'spearman', use = 'pairwise.complete.obs'
    )
    save_table(
        as.data.frame(spearman$sim_mat),
        file.path(
            AESTHETIC_TABLE_DIR,
            sprintf('%s_spearman_sim.csv', modality)
        )
    )

    # Reliability-corrected matrix (per modality)
    if (modality %in% MODALITIES) {
        rel_lookup <- reliability %>%
            filter(experiment == modality) %>%
            { setNames(.$mean_r_sb, .$iso2) }
        corrected <- disattenuate_similarity_matrix(cor_mat, rel_lookup)

        corrected_ids <- colnames(corrected)
        corrected_rel <- pmin(1, rel_lookup[corrected_ids])
        raw_corrected <- cor_mat[corrected_ids, corrected_ids, drop = FALSE] /
            sqrt(outer(corrected_rel, corrected_rel))
        upper <- upper.tri(raw_corrected)

        save_table(
            as.data.frame(corrected),
            file.path(
                AESTHETIC_TABLE_DIR,
                sprintf('%s_reliability_corrected_sim.csv', modality)
            )
        )

        reliability_rows[[modality]] <- tibble(
            modality = modality,
            n_countries_observed = nrow(cor_mat),
            n_countries_corrected = nrow(corrected),
            n_countries_excluded = nrow(cor_mat) - nrow(corrected),
            mean_r_sb = mean(corrected_rel),
            n_pairs_capped = sum(abs(raw_corrected[upper]) > 1),
            proportion_pairs_capped = mean(abs(raw_corrected[upper]) > 1)
        )
    }


    # MDS using (1 - correlation) as distance
    mds_fit <- run_iso_mds(1 - cor_mat)
    mds_result <- mds_fit$points
    mds_df <- tibble(
        Dim.1 = mds_result[, 1],
        Dim.2 = mds_result[, 2],
        iso2 = countries
    ) %>%
        left_join(region_meta, by = 'iso2')

    save_table(
        cbind(variable = modality, mds_df),
        file.path(AESTHETIC_TABLE_DIR, sprintf('%s_mds.csv', modality))
    )

    diagnostic_rows[[modality]] <- tibble(
        variable = modality,
        method = 'Pearson correlation (pairwise complete)',
        n_countries = nrow(cor_mat),
        n_pairs = choose(nrow(cor_mat), 2),
        min_effective_rows = min(similarity$coverage$n_effective_rows),
        max_effective_rows = max(similarity$coverage$n_effective_rows),
        min_modalities = min(similarity$coverage$n_modalities),
        max_modalities = max(similarity$coverage$n_modalities),
        mds_stress = mds_fit$stress
    )


    # Distance from each country to the global mean (cosine distance)
    global_mean <- filter_df %>%
        group_by(experiment, x, y) %>%
        summarise(global_value = mean(value, na.rm = TRUE), .groups = 'drop')

    dist_to_mean <- filter_df %>%
        left_join(global_mean, by = c('experiment', 'x', 'y')) %>%
        group_by(iso2) %>%
        summarise(
            dist_to_mean = 1 - as.numeric(lsa::cosine(global_value, value)),
            .groups = 'drop'
        )

    save_table(
        cbind(variable = modality, dist_to_mean),
        file.path(
            AESTHETIC_TABLE_DIR,
            sprintf('%s_dist_to_mean.csv', modality)
        )
    )
}

########################################################
# COMPLETE-COUNTRY SENSITIVITY
########################################################
# Complete-country sensitivity for the pooled aesthetic profile 
complete_countries <- complete_aesthetic_countries(aes_df, MODALITIES)
complete_global <- compute_aesthetic_similarity(
    aes_df, MODALITIES,
    method = 'pearson', use = 'everything',
    countries = complete_countries
)
complete_label <- 'global_aesthetics_complete_country'
save_table(
    as.data.frame(complete_global$sim_mat),
    file.path(AESTHETIC_TABLE_DIR, sprintf('%s_sim.csv', complete_label))
)
complete_mds <- run_iso_mds(1 - complete_global$sim_mat)
complete_mds_df <- tibble(
    Dim.1 = complete_mds$points[, 1],
    Dim.2 = complete_mds$points[, 2],
    iso2 = colnames(complete_global$sim_mat)
) %>%
    left_join(region_meta, by = 'iso2') %>%
    mutate(variable = complete_label, .before = 1)
save_table(
    complete_mds_df,
    file.path(AESTHETIC_TABLE_DIR, sprintf('%s_mds.csv', complete_label))
)

save_table(
    bind_rows(coverage_rows),
    file.path(AESTHETIC_RESULTS_DIR, 'aesthetic_similarity_pair_coverage.csv')
)
save_table(
    bind_rows(diagnostic_rows),
    file.path(AESTHETIC_RESULTS_DIR, 'aesthetic_similarity_diagnostics.csv')
)
save_table(
    bind_rows(reliability_rows),
    file.path(
        AESTHETIC_RESULTS_DIR,
        'aesthetic_reliability_correction_diagnostics.csv'
    )
)
