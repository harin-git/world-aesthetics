#' Statistical helpers shared across analyses.
#'
#' Sourced via analysis/util/setup.R; do not source directly.

suppressPackageStartupMessages(library(gam))


#' 95% margin-of-error for a sample mean (uses t-distribution).
ci <- function(x, alpha = 0.05) {
    x <- x[!is.na(x)]
    if (length(x) < 2) return(NA_real_)
    n  <- length(x)
    se <- sd(x) / sqrt(n)
    qt(p = alpha / 2, df = n - 1, lower.tail = FALSE) * se
}

#' Mean and 95% t-interval for use inside dplyr::summarise().
#'
#' Returns a one-row data frame that dplyr unpacks into `m`, `lower_ci`,
#' and `upper_ci`. Example: `df %>% summarise(mean_ci(x))`.
mean_ci <- function(x, alpha = 0.05) {
    m   <- mean(x, na.rm = TRUE)
    moe <- ci(x, alpha)
    data.frame(m = m, lower_ci = m - moe, upper_ci = m + moe)
}


# -----------------------------------------------------------------------------
# 2D kernel smoother used for the published preference surfaces.
# -----------------------------------------------------------------------------

#' Weighted Nadaraya-Watson smoother on a 2D grid.
#'
#' Smaller `Dx` -> sharper peaks, less smoothing.
#' `l` controls kernel falloff: l = 2 is Gaussian, l < 2 has heavier tails.
#' Set `period` when both stimulus axes are circular, as for paired hues.
kernel_smooth <- function(data, range,
                          n_grid = N_GRID_DEFAULT,
                          Dx     = DX_DEFAULT,
                          l      = L_DEFAULT,
                          period = NULL) {
    stopifnot('z_answer' %in% colnames(data),
              'stim1'    %in% colnames(data),
              'stim2'    %in% colnames(data))

    grid_seq <- seq(range[1], range[2], length.out = n_grid)
    grid     <- expand.grid(x = grid_seq, y = grid_seq)
    points   <- data.frame(x = data$stim1, y = data$stim2)
    answers  <- data$z_answer

    D0        <- mean(dist(grid[1:min(1000, nrow(grid)), ]))

    # Grid points are normalised independently, so evaluating the grid in
    # blocks gives identical values while bounding memory (a 300 x 300 grid
    # against ~13k trials would otherwise need several ~9 GB matrices).
    smooth_block <- function(rows) {
        g <- grid[rows, , drop = FALSE]
        if (is.null(period)) {
            distances <- fields::rdist(g, points)
        } else {
            dx <- abs(outer(g$x, points$x, '-')) %% period
            dx <- pmin(dx, period - dx)
            dy <- abs(outer(g$y, points$y, '-')) %% period
            dy <- pmin(dy, period - dy)
            distances <- sqrt(dx ^ 2 + dy ^ 2)
        }
        weights <- exp(-(distances ^ l) / (D0 * Dx) ^ l)
        as.numeric((weights %*% answers) / rowSums(weights))
    }
    blocks <- split(seq_len(nrow(grid)), ceiling(seq_len(nrow(grid)) / 2000))
    grid$value <- unlist(lapply(blocks, smooth_block), use.names = FALSE)
    grid
}


# -----------------------------------------------------------------------------
# 1D smoothers
# -----------------------------------------------------------------------------

#' GAM smooth y ~ s(x, 15) used for 1D marginal preference curves.
gam_fit <- function(x, y, n_spline = 2) {
    boot_data <- data.frame(x = x, y = y)
    output    <- data.frame(x = x)
    model     <- gam::gam(y ~ s(x, 15), data = boot_data)
    output$y  <- predict(model, output, type = 'response')
    output
}


#' Nadaraya-Watson 1D smoother evaluated over a fixed grid.
#'
#' Set `period` for a circular predictor, such as hue in degrees. When
#' `bandwidth` is omitted, the legacy Silverman / 2 default is retained.
kde_fit <- function(x, y, range = NULL, bandwidth = NULL, n_grid = 512,
                    period = NULL) {
    valid <- is.finite(x) & is.finite(y)
    x <- x[valid]
    y <- y[valid]

    if (length(x) < 2L) {
        stop('kde_fit() requires at least two finite observations.')
    }
    if (is.null(bandwidth)) {
        bandwidth <- (1.06 * sd(x) * length(x) ^ (-1 / 5)) / 2
    }
    if (!is.finite(bandwidth) || bandwidth <= 0) {
        stop('kde_fit() bandwidth must be finite and positive.')
    }
    if (is.null(range)) range <- range(x)

    x_grid <- seq(range[1], range[2], length.out = n_grid)
    y_pred <- vapply(x_grid, function(x0) {
        distance <- abs(x - x0)
        if (!is.null(period)) {
            distance <- pmin(distance, period - distance)
        }
        w <- exp(-(distance ^ 2) / (2 * bandwidth ^ 2))
        weight_sum <- sum(w)
        if (weight_sum == 0) NA_real_ else sum(w * y) / weight_sum
    }, numeric(1))

    data.frame(x = x_grid, y = y_pred)
}


#' Standard `density()` evaluated on a fixed range, returned as a tibble.
get_density <- function(x, bw, rng, n_bin = 512) {
    dens <- density(x, bw = bw, kernel = 'gaussian',
                    from = min(rng) - 3 * bw,
                    to   = max(rng) + 3 * bw,
                    n    = n_bin)
    tibble(x = dens$x, y = dens$y)
}


#' Nadaraya-Watson 1D smoother evaluated at requested coordinates.
#'
#' Wraps `stats::ksmooth()` with three conveniences:
#'   - default Silverman / 2 bandwidth (matches kde_fit() above);
#'   - returns predictions in the order of `xout` (handles duplicates);
#'   - drops rows where the predictor or response is non-finite.
#'
#' Used by the relation/absolute decomposition to project a 2D surface or a
#' set of trial responses onto each axis (relation, x, y).
kde_predict <- function(x, y, xout, bandwidth = NULL) {
    ok <- is.finite(x) & is.finite(y)
    x  <- x[ok]
    y  <- y[ok]
    if (length(x) < 3) return(rep(NA_real_, length(xout)))

    if (is.null(bandwidth)) {
        bandwidth <- (1.06 * sd(x) * length(x) ^ (-1 / 5)) / 2
        if (!is.finite(bandwidth) || bandwidth <= 0) {
            bandwidth <- 0.1 * diff(range(x))
        }
    }

    unique_xout <- sort(unique(xout[is.finite(xout)]))
    pred <- tryCatch(
        stats::ksmooth(x = x, y = y, kernel = 'normal',
                       bandwidth = bandwidth,
                       x.points  = unique_xout)$y,
        error = function(e) rep(NA_real_, length(unique_xout))
    )

    out <- rep(NA_real_, length(xout))
    finite_xout <- is.finite(xout)
    out[finite_xout] <- pred[match(xout[finite_xout], unique_xout)]
    out
}


# -----------------------------------------------------------------------------
# Goodness-of-fit metrics. Hoisted from relation_absolute / preference_decomposition.
# -----------------------------------------------------------------------------

r2_score <- function(value, pred) {
    1 - sum((value - pred) ^ 2, na.rm = TRUE) /
        sum((value - mean(value, na.rm = TRUE)) ^ 2, na.rm = TRUE)
}


#' Pearson r, R^2 and RMSE between an observed and predicted vector.
#'
#' Returns NA for all three when there are fewer than 3 finite pairs or
#' when the observed vector has zero variance (so R^2 would be undefined).
score_surface <- function(observed, predicted) {
    valid <- is.finite(observed) & is.finite(predicted)
    obs   <- observed [valid]
    pred  <- predicted[valid]

    if (length(obs) < 3 || sd(obs) == 0) {
        return(tibble(r = NA_real_, r2 = NA_real_, rmse = NA_real_))
    }

    r    <- as.numeric(suppressWarnings(cor(obs, pred)))
    rmse <- sqrt(mean((obs - pred) ^ 2))
    tibble(r = r, r2 = r2_score(obs, pred), rmse = rmse)
}


# -----------------------------------------------------------------------------
# Reliability + dimensionality reduction (kept for backward compatibility).
# -----------------------------------------------------------------------------

#' Iterative split-half reliability of a 2D KDE for one (country, modality) cell.
#' Used by older diagnostics; the canonical implementation lives in
#' analysis/supplementary/reliability/_helpers.R as `split_half_one_cell`.
compute_split_half_reliability <- function(data, n, n_boot, range,
                                           n_grid = 100, Dx = 0.15, l = 2,
                                           period = NULL) {
    stopifnot('participant_id' %in% colnames(data))
    cors <- replicate(n_boot, {
        sampled <- sample(unique(data$participant_id), n)
        sub_df  <- data %>% filter(participant_id %in% sampled)
        halves  <- sample(sampled) %>% split(seq_along(.) <= length(.) / 2)

        d1 <- sub_df %>% filter(participant_id %in% halves[[1]])
        d2 <- sub_df %>% filter(participant_id %in% halves[[2]])
        k1 <- kernel_smooth(
            d1, range = range, n_grid = n_grid, Dx = Dx, l = l,
            period = period
        )
        k2 <- kernel_smooth(
            d2, range = range, n_grid = n_grid, Dx = Dx, l = l,
            period = period
        )
        cor(k1$value, k2$value, method = 'spearman')
    })
    list(mean = mean(cors), sd = sd(cors))
}


# -----------------------------------------------------------------------------
# Mantel test for pair-level correlations between two square matrices
# -----------------------------------------------------------------------------

#' Mantel permutation test with a paired-country bootstrap CI.
#'
#' Standard `cor.test` p-values are anti-conservative when both variables are
#' pairwise distances/similarities, because the n*(n-1)/2 pair observations
#' are not independent (every country appears in n-1 pairs). The Mantel test
#' addresses this by shuffling the country labels of one matrix and recomputing
#' r on each permutation; the resulting null distribution preserves the
#' dependence structure of pairwise data.
#'
#' Confidence intervals come from a paired-country bootstrap: resample
#' countries with replacement, rebuild both matrices on the same resampled
#' index, and mask cells where the same country appears in row and column
#' (which would otherwise inject artificial 1s into the similarity matrix).
#'
#' @param target_mat,pred_mat Square matrices with matching row/column names
#'   (countries that appear in both matrices are kept; the rest are dropped).
#' @param n_perm Number of label permutations for the Mantel p-value.
#' @param n_boot Number of bootstrap resamples for the CI.
#' @param ci_level Confidence-interval coverage (default 0.95).
#' @param seed Base RNG seed; the bootstrap uses `seed + 1`.
#' @param n_cores If > 1, `parallel::mclapply()` is used (forks; macOS/Linux).
#' @return A 1-row tibble with `r`, `lower`, `upper`, `p_mantel`, `n_perm`,
#'   `n_boot`, and `n_countries`.
mantel_test <- function(target_mat, pred_mat,
                        n_perm   = 9999,
                        n_boot   = 1999,
                        ci_level = 0.95,
                        seed     = 1L,
                        n_cores  = 1L) {
    countries <- intersect(rownames(target_mat), rownames(pred_mat))
    countries <- intersect(countries, colnames(target_mat))
    countries <- intersect(countries, colnames(pred_mat))
    if (length(countries) < 4) {
        return(tibble(r = NA_real_, lower = NA_real_, upper = NA_real_,
                      p_mantel = NA_real_, n_perm = 0L, n_boot = 0L,
                      n_countries = length(countries)))
    }

    A <- target_mat[countries, countries]
    B <- pred_mat  [countries, countries]
    n <- length(countries)
    upper <- upper.tri(A)
    a_vec <- A[upper]

    pair_cor <- function(x, y) {
        ok <- is.finite(x) & is.finite(y)
        if (sum(ok) < 3) return(NA_real_)
        suppressWarnings(stats::cor(x[ok], y[ok]))
    }

    r_obs <- pair_cor(a_vec, B[upper])

    perm_one <- function(idx) {
        pair_cor(a_vec, B[idx, idx][upper])
    }
    boot_one <- function(idx) {
        Ab   <- A[idx, idx]
        Bb   <- B[idx, idx]
        keep <- upper.tri(Ab) & !outer(idx, idx, '==')
        pair_cor(Ab[keep], Bb[keep])
    }

    run_many <- function(indices, fn) {
        if (n_cores > 1L) {
            unlist(parallel::mclapply(indices, fn, mc.cores = n_cores))
        } else {
            vapply(indices, fn, numeric(1))
        }
    }

    set.seed(seed)
    perm_indices <- replicate(n_perm, sample.int(n), simplify = FALSE)
    set.seed(seed + 1L)
    boot_indices <- replicate(
        n_boot,
        sample.int(n, n, replace = TRUE),
        simplify = FALSE
    )

    r_perm <- run_many(perm_indices, perm_one)
    r_boot <- run_many(boot_indices, boot_one)

    n_perm_eff <- sum(is.finite(r_perm))
    p_mantel   <- if (!is.finite(r_obs) || n_perm_eff == 0) NA_real_ else
        (1 + sum(abs(r_perm) >= abs(r_obs), na.rm = TRUE)) / (1 + n_perm_eff)

    alpha <- 1 - ci_level
    ci    <- stats::quantile(r_boot, c(alpha / 2, 1 - alpha / 2), na.rm = TRUE)

    tibble(r           = r_obs,
           lower       = unname(ci[1]),
           upper       = unname(ci[2]),
           p_mantel    = p_mantel,
           n_perm      = n_perm_eff,
           n_boot      = sum(is.finite(r_boot)),
           n_countries = n)
}


# -----------------------------------------------------------------------------
# Multiple Mantel regression on pair-level similarity data
# -----------------------------------------------------------------------------

#' Multivariate generalisation of `mantel_test()`.
#'
#' Fits an OLS regression of a target similarity matrix on a set of predictor
#' similarity matrices (one row per upper-triangle country pair) and gets a
#' permutation-based p-value for overall R² (and for each coefficient) by
#' shuffling country labels of the response matrix and refitting. This
#' addresses the same Galton's-problem non-independence as `mantel_test()`.
#'
#' Parametric `lm()` SEs / t-tests are kept in the coefficient table for
#' reference but are anti-conservative on pair-level data; trust `p_mantel`
#' instead. VIFs are reported to flag collinearity (HDI / GDP / edu / web
#' typically share most of their variance).
#'
#' @param target_mat Square similarity matrix for the response.
#' @param pred_mats Named list of square predictor similarity matrices.
#'   Country intersection across all matrices defines the analysis sample.
#' @param n_perm Number of label permutations.
#' @param seed RNG seed.
#' @param n_cores If > 1, `parallel::mclapply()` is used to run permutations.
#' @return A list with `fit`, `coefs` (tibble: estimate, std_error, t_value,
#'   p_parametric, p_mantel, vif), `r2`, `adj_r2`, `n_countries`, `n_pairs`,
#'   `p_r2_mantel`, and `countries` (the actual ISO2 codes used).
mantel_mlr <- function(target_mat, pred_mats,
                       n_perm  = 999L,
                       seed    = 1L,
                       n_cores = 1L) {
    stopifnot(is.list(pred_mats), !is.null(names(pred_mats)))

    countries <- Reduce(intersect,
                        c(list(rownames(target_mat), colnames(target_mat)),
                          lapply(pred_mats, rownames),
                          lapply(pred_mats, colnames)))
    if (length(countries) < length(pred_mats) + 4) {
        stop('Too few countries in the intersection of all matrices')
    }

    A     <- target_mat[countries, countries]
    Bs    <- lapply(pred_mats, function(m) m[countries, countries])
    upper <- upper.tri(A)
    n     <- length(countries)

    X_full <- do.call(cbind, lapply(Bs, function(B) B[upper]))
    colnames(X_full) <- names(pred_mats)
    y_full <- A[upper]

    # Complete-case mask: a few similarity matrices (e.g. glo, edu, web)
    # carry NA columns for countries with no OWID value, so rows where any
    # predictor or the response is NA are dropped. The mask is positional
    # in `upper`, so it stays valid under label permutation.
    keep    <- stats::complete.cases(cbind(y_full, X_full))
    X       <- X_full[keep, , drop = FALSE]
    y       <- y_full[keep]
    n_pairs <- length(y)
    df      <- as.data.frame(cbind(y = y, X))

    fit_obs  <- stats::lm(y ~ ., data = df)
    s_obs    <- summary(fit_obs)
    coef_obs <- coef(fit_obs)[-1]
    r2_obs   <- s_obs$r.squared

    # VIFs (manual: 1 / (1 - R^2) of each predictor regressed on the rest)
    vifs <- vapply(seq_len(ncol(X)), function(i) {
        if (ncol(X) < 2) return(1)
        1 / (1 - summary(stats::lm(X[, i] ~ X[, -i, drop = FALSE]))$r.squared)
    }, numeric(1))

    # Permutation null. X is fixed; we only resample country labels of A
    # (so y is rebuilt from the permuted upper triangle) and refit.
    perm_one <- function(idx) {
        y_p  <- A[idx, idx][upper][keep]
        f    <- stats::lm.fit(cbind(1, X), y_p)
        ss_tot <- sum((y_p - mean(y_p)) ^ 2)
        ss_res <- sum(f$residuals ^ 2)
        c(1 - ss_res / ss_tot, f$coefficients[-1])
    }

    set.seed(seed)
    perm_indices <- replicate(n_perm, sample.int(n), simplify = FALSE)
    if (n_cores > 1L) {
        perm_stats <- do.call(cbind,
            parallel::mclapply(perm_indices, perm_one, mc.cores = n_cores))
    } else {
        perm_stats <- vapply(perm_indices, perm_one,
                             numeric(1 + length(coef_obs)))
    }

    p_r2 <- (1 + sum(perm_stats[1, ] >= r2_obs, na.rm = TRUE)) /
            (1 + sum(is.finite(perm_stats[1, ])))
    p_coef <- vapply(seq_along(coef_obs), function(i) {
        null_i <- perm_stats[1 + i, ]
        (1 + sum(abs(null_i) >= abs(coef_obs[i]), na.rm = TRUE)) /
            (1 + sum(is.finite(null_i)))
    }, numeric(1))

    coefs <- tibble(
        variable     = names(coef_obs),
        estimate     = unname(coef_obs),
        std_error    = s_obs$coefficients[-1, 'Std. Error'],
        t_value      = s_obs$coefficients[-1, 't value'],
        p_parametric = s_obs$coefficients[-1, 'Pr(>|t|)'],
        p_mantel     = p_coef,
        vif          = vifs
    )

    list(
        fit         = fit_obs,
        coefs       = coefs,
        r2          = r2_obs,
        adj_r2      = s_obs$adj.r.squared,
        f_stat      = unname(s_obs$fstatistic[1]),
        n_countries = n,
        n_pairs     = n_pairs,
        p_r2_mantel = p_r2,
        countries   = countries
    )
}


compute_umap <- function(df, k,
                         distance_method = 'euclidean',
                         n_comp = 2,
                         m_dist = 0.01,
                         set_seed = FALSE,
                         ...) {
    if (set_seed) set.seed(42)
    message('calculating UMAP')
    df %>%
        uwot::umap(n_neighbors = k,
                   n_components = n_comp,
                   min_dist     = m_dist,
                   metric       = distance_method,
                   nn_method    = 'nndescent',
                   n_epochs     = 500) %>%
        as.data.frame() %>%
        setNames(c('Dim.1', 'Dim.2'))
}
