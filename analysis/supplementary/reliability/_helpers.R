#' Shared helpers for split-half reliability analyses.
#'
#' Sourced by:
#'   analysis/supplementary/reliability/split_half.R     (per society x modality)
#'   analysis/supplementary/reliability/split_half_by_n.R  (reliability vs. sample size)

source('analysis/util/setup.R')

# Override the default 2D KDE grid for tractable bootstrap runtime; reliability
# values are empirically invariant to grid resolution above ~75 cells.
N_GRID_DEFAULT <- 75


#' Split-half reliability for one (country, modality) cell.
#'
#' Extends the simple `compute_split_half_reliability()` in stats.R by:
#'   (i)  supporting a target sample size `n_sample` (default NULL = every
#'        participant), which lets the same function drive both the
#'        full-sample and the power-curve analyses,
#'   (ii) scoring with Pearson instead of Spearman correlation, and
#'   (iii) projecting the half-sample correlation to the full-sample
#'        equivalent via the Spearman-Brown prophecy formula.
split_half_one_cell <- function(cell_df, modality,
                                n_boot = 10, n_sample = NULL,
                                n_grid = N_GRID_DEFAULT,
                                Dx = DX_DEFAULT, l = L_DEFAULT,
                                seed = NULL) {
    if (!is.null(seed)) set.seed(seed)

    rng       <- RANGES[[modality]]
    all_pids  <- unique(cell_df$participant_id)
    n_in_pool <- length(all_pids)

    target_n <- if (is.null(n_sample)) n_in_pool else n_sample
    if (n_in_pool < max(4L, target_n)) {
        return(tibble(r_raw = NA_real_, r_sb = NA_real_, r_sb_sd = NA_real_,
                      n_boot_valid = 0L, n_participants_used = target_n,
                      n_participants_available = n_in_pool))
    }

    rs <- replicate(n_boot, {
        drawn <- if (is.null(n_sample)) sample(all_pids) else sample(all_pids, n_sample)
        half  <- floor(length(drawn) / 2)
        h1    <- drawn[seq_len(half)]
        h2    <- drawn[(half + 1):(2 * half)]

        d1 <- cell_df %>% filter(participant_id %in% h1)
        d2 <- cell_df %>% filter(participant_id %in% h2)

        if (nrow(d1) < 5 || nrow(d2) < 5) return(NA_real_)

        k1 <- kernel_smooth(d1, range = rng, n_grid = n_grid, Dx = Dx, l = l)
        k2 <- kernel_smooth(d2, range = rng, n_grid = n_grid, Dx = Dx, l = l)
        suppressWarnings(cor(k1$value, k2$value, method = 'pearson'))
    })

    rs    <- rs[is.finite(rs)]
    rs_sb <- (2 * rs) / (1 + rs)

    tibble(
        r_raw                    = mean(rs),
        r_sb                     = mean(rs_sb),
        r_sb_sd                  = sd(rs_sb),
        n_boot_valid             = length(rs),
        n_participants_used      = target_n,
        n_participants_available = n_in_pool
    )
}
