#' Test whether taste similarity is organised by world region.
#
#' Inputs:
#'   - processed/04_taste_similarity/aesthetic/<group>_sim.csv
#'   - processed/04_taste_similarity/aesthetic/global_aesthetics_mds.csv (regions)
#' Outputs:
#'   - results/04_taste_similarity/region_clustering.csv

source('analysis/util/setup.R')

AESTHETIC_DIR <- 'processed/04_taste_similarity/aesthetic'
N_PERM <- 10000L
set.seed(20261012)

regions <- read_csv(file.path(AESTHETIC_DIR, 'global_aesthetics_mds.csv'),
                    show_col_types = FALSE) %>%
    distinct(iso2, region)

test_group <- function(group) {
    sim <- as.matrix(read_csv(file.path(AESTHETIC_DIR, sprintf('%s_sim.csv', group)),
                              show_col_types = FALSE))
    rownames(sim) <- colnames(sim)
    online <- setdiff(colnames(sim), 'Tsimane')
    d <- 1 - sim[online, online]
    lab <- regions$region[match(online, regions$iso2)]
    stopifnot(!anyNA(lab), !any(lab == 'Small-scale'))
    up <- upper.tri(d)
    dv <- d[up]
    within_mean <- function(l) {
        same <- outer(l, l, '==')[up]
        mean(dv[same])
    }
    obs <- within_mean(lab)
    null <- replicate(N_PERM, within_mean(sample(lab)))
    tibble(
        group = group, n_populations = length(online), n_regions = n_distinct(lab),
        within_observed = obs, within_null_mean = mean(null),
        between_observed = mean(dv[!outer(lab, lab, '==')[up]]),
        ratio_null_to_observed = mean(null) / obs,
        z = (mean(null) - obs) / sd(null),
        p_perm = (1 + sum(null <= obs)) / (1 + N_PERM),
        n_perm = N_PERM
    )
}

groups <- c('global_aesthetics', 'visual', 'auditory', MODALITIES)
out <- map_dfr(groups, test_group) %>%
    mutate(q_bh_modalities = if_else(group %in% MODALITIES,
                                     p.adjust(if_else(group %in% MODALITIES, p_perm, NA_real_),
                                              method = 'BH'), NA_real_))
dir.create('results/04_taste_similarity', showWarnings = FALSE, recursive = TRUE)
save_table(out, 'results/04_taste_similarity/region_clustering.csv')
print(out, width = Inf)
