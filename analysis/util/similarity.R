#' Country-pair similarity pipeline.
#'
#' Sourced via analysis/util/setup.R; do not source directly.
#'
#' Each `analysis/04_taste_similarity/predictors/*.R` script does the same
#' five steps with a
#' different input source:
#'   1. Load source-specific data and reduce it to a long table of
#'      `(country1, country2, dist)` pairs (lower-is-more-similar).
#'   2. Pivot to a square distance matrix.
#'   3. Save a similarity matrix (max-normalised inversion).
#'   4. Run isoMDS and save coordinates plus an optional labelled plot.
#'   5. Compute and save distance-to-mean per country.
#'
#' `run_similarity_pipeline()` performs steps 2-5; each domain-specific script
#' only has to produce step 1 and call this helper. `run_correlation_similarity_pipeline()`
#' is the variant used by aesthetic_similarity.R, where similarity is computed
#' as a Spearman correlation on a wide grid of values rather than a custom
#' distance metric.


# -----------------------------------------------------------------------------
# Internal: validate and convert pairwise data
# -----------------------------------------------------------------------------

#' @param df Long table with `country1`, `country2`, and a numeric distance
#'   column (`dist` by default).
#' @param dist_col Name of the distance column.
#' @return A square matrix indexed by country (sorted ISO2 order).
pairs_to_dist_matrix <- function(df, dist_col = 'dist',
                                 tolerance = 1e-6) {
    required <- c('country1', 'country2', dist_col)
    missing_cols <- setdiff(required, names(df))
    if (length(missing_cols) > 0L) {
        stop(sprintf('Missing required pair columns: %s',
                     paste(missing_cols, collapse = ', ')))
    }

    pairs <- df %>%
        transmute(
            country1 = as.character(country1),
            country2 = as.character(country2),
            .dist = as.numeric(.data[[dist_col]])
        ) %>%
        filter(!is.na(country1), !is.na(country2), is.finite(.dist))

    if (nrow(pairs) == 0L) stop('No finite country-pair distances available.')
    if (any(pairs$.dist < 0)) stop('Distances must be non-negative.')

    canonical <- pairs %>%
        mutate(
            .country_lo = pmin(country1, country2),
            .country_hi = pmax(country1, country2)
        ) %>%
        group_by(.country_lo, .country_hi) %>%
        summarise(
            .range = max(.dist) - min(.dist),
            .dist = mean(.dist),
            .groups = 'drop'
        )

    conflicts <- canonical %>% filter(.range > tolerance)
    if (nrow(conflicts) > 0L) {
        first_conflict <- conflicts[1, ]
        stop(sprintf(
            paste0('Conflicting distances for %s-%s (range %.6g). ',
                   'Resolve duplicates before constructing the matrix.'),
            first_conflict$.country_lo, first_conflict$.country_hi,
            first_conflict$.range
        ))
    }

    countries <- sort(unique(c(canonical$.country_lo, canonical$.country_hi)))
    mat <- matrix(
        NA_real_,
        nrow = length(countries),
        ncol = length(countries),
        dimnames = list(countries, countries)
    )
    diag(mat) <- 0

    off_diag <- canonical %>% filter(.country_lo != .country_hi)
    mat[cbind(match(off_diag$.country_lo, countries),
              match(off_diag$.country_hi, countries))] <- off_diag$.dist
    mat[cbind(match(off_diag$.country_hi, countries),
              match(off_diag$.country_lo, countries))] <- off_diag$.dist

    n_missing <- sum(!is.finite(mat[upper.tri(mat)]))
    if (n_missing > 0L) {
        stop(sprintf(
            paste0('Distance matrix is incomplete: %d of %d country pairs ',
                   'are missing. Restrict the source data to a complete ',
                   'country set or justify an explicit missing-distance model.'),
            n_missing, choose(length(countries), 2)
        ))
    }
    mat
}


#' Max-normalised similarity from a distance matrix (1 = identical, 0 = farthest).
dist_matrix_to_similarity <- function(dist_mat) {
    max_d <- max(dist_mat, na.rm = TRUE)
    if (!is.finite(max_d) || max_d == 0) return(1 - dist_mat)
    (max_d - dist_mat) / max_d
}


#' Run reproducible non-metric MDS and retain Kruskal stress.
#'
#' `isoMDS()` uses a deterministic classical-MDS start when coordinates are
#' omitted, so no random seed is needed. Off-diagonal zero distances are
#' replaced by a negligible positive value because isoMDS requires strictly
#' positive dissimilarities.
run_iso_mds <- function(dist_mat, k = 2L) {
    if (!is.matrix(dist_mat) || nrow(dist_mat) != ncol(dist_mat)) {
        stop('MDS input must be a square matrix.')
    }
    if (any(!is.finite(dist_mat))) stop('MDS input contains missing distances.')
    if (!isTRUE(all.equal(dist_mat, t(dist_mat), tolerance = 1e-10))) {
        stop('MDS input must be symmetric.')
    }
    if (any(dist_mat < 0)) stop('MDS input contains negative distances.')

    input <- as.dist(dist_mat)
    input[input == 0] <- 1e-10
    fit <- MASS::isoMDS(input, k = k, trace = FALSE)
    list(points = fit$points, stress = unname(fit$stress))
}


#' Upsert one row in the consolidated similarity-matrix diagnostics table.
save_similarity_diagnostics <- function(label, sim_mat, mds_stress,
                                        method, path,
                                        n_effective_rows = NA_integer_,
                                        reference_countries = NULL) {
    upper <- upper.tri(sim_mat)
    n_pairs <- sum(upper)
    n_missing <- sum(!is.finite(sim_mat[upper]))
    row <- tibble(
        variable = label,
        method = method,
        n_countries = nrow(sim_mat),
        n_pairs = n_pairs,
        n_missing_pairs = n_missing,
        pct_missing_pairs = if (n_pairs == 0L) NA_real_ else n_missing / n_pairs,
        symmetric = isTRUE(all.equal(sim_mat, t(sim_mat), tolerance = 1e-10)),
        min_similarity = min(sim_mat[upper], na.rm = TRUE),
        max_similarity = max(sim_mat[upper], na.rm = TRUE),
        n_effective_rows = n_effective_rows,
        mds_stress = mds_stress,
        n_reference_countries = if (is.null(reference_countries)) {
            NA_integer_
        } else {
            length(reference_countries)
        },
        excluded_countries = if (is.null(reference_countries)) {
            NA_character_
        } else {
            paste(setdiff(reference_countries, rownames(sim_mat)), collapse = ';')
        }
    )

    existing <- if (file.exists(path)) {
        read_csv(path, show_col_types = FALSE) %>%
            filter(variable != label)
    } else {
        row[0, ]
    }
    save_table(
        bind_rows(existing, row) %>% arrange(variable),
        path
    )
    invisible(row)
}


#' Correlate country KDE profiles aligned by explicit modality and grid keys.
#'
#' Returns the similarity matrix, aligned wide data, and pairwise coverage.
#' The coverage table records how many grid rows and modalities inform each
#' country-pair correlation.
compute_aesthetic_similarity <- function(taste_space_df, experiments,
                                         method = 'pearson',
                                         use = 'pairwise.complete.obs',
                                         countries = NULL) {
    profile <- taste_space_df %>%
        filter(experiment %in% experiments) %>%
        { if (is.null(countries)) . else filter(., iso2 %in% countries) }

    wide <- profile %>%
        select(iso2, experiment, x, y, value) %>%
        pivot_wider(names_from = iso2, values_from = value) %>%
        arrange(factor(experiment, levels = experiments), x, y)

    value_mat <- wide %>% select(-experiment, -x, -y) %>% as.matrix()
    sim_mat <- cor(value_mat, method = method, use = use)

    observed <- is.finite(value_mat) * 1L
    n_rows_mat <- crossprod(observed)
    modality_mats <- lapply(experiments, function(experiment) {
        rows <- wide$experiment == experiment
        crossprod(observed[rows, , drop = FALSE]) > 0L
    })
    n_modalities_mat <- Reduce(`+`, modality_mats)
    upper <- upper.tri(sim_mat)
    coverage <- tibble(
        country1 = rownames(sim_mat)[row(sim_mat)[upper]],
        country2 = colnames(sim_mat)[col(sim_mat)[upper]],
        n_effective_rows = as.integer(n_rows_mat[upper]),
        n_modalities = as.integer(n_modalities_mat[upper])
    )

    list(sim_mat = sim_mat, wide = wide, coverage = coverage)
}


#' Countries with a complete KDE grid for every requested modality.
complete_aesthetic_countries <- function(kde_df, experiments) {
    expected <- kde_df %>%
        filter(experiment %in% experiments) %>%
        distinct(experiment, x, y) %>%
        count(experiment, name = 'n_expected')

    kde_df %>%
        filter(experiment %in% experiments, is.finite(value)) %>%
        distinct(iso2, experiment, x, y) %>%
        count(iso2, experiment, name = 'n_observed') %>%
        complete(iso2, experiment = experiments,
                 fill = list(n_observed = 0L)) %>%
        left_join(expected, by = 'experiment') %>%
        group_by(iso2) %>%
        summarise(complete = all(n_observed == n_expected), .groups = 'drop') %>%
        filter(complete) %>%
        pull(iso2)
}


#' Correct a country similarity matrix for split-half attenuation.
#'
#' Reliability values are bounded to (0, 1]; countries without a positive
#' finite estimate are excluded. Corrected correlations are clamped to the
#' valid [-1, 1] range.
disattenuate_similarity_matrix <- function(sim_mat, reliability) {
    ids <- intersect(rownames(sim_mat), names(reliability))
    rel <- reliability[ids]
    keep <- is.finite(rel) & rel > 0
    ids <- ids[keep]
    rel <- pmin(1, unname(rel[keep]))
    if (length(ids) < 3L) {
        stop('At least three countries with positive reliability are required.')
    }

    observed <- sim_mat[ids, ids, drop = FALSE]
    attenuation <- sqrt(outer(rel, rel))
    corrected <- observed / attenuation
    corrected[] <- pmax(-1, pmin(1, corrected))
    diag(corrected) <- 1
    dimnames(corrected) <- list(ids, ids)
    corrected
}


# -----------------------------------------------------------------------------
# Public pipeline: write similarity, MDS, dist-to-mean, plot.
# -----------------------------------------------------------------------------

#' Run the standard country-pair similarity pipeline.
#'
#' @param dist_df Long table with columns `country1`, `country2`, and a
#'   numeric distance column (`dist` by default).
#' @param label Slug used in output filenames (e.g. "geo", "lang").
#' @param plot_title Title for the MDS plot. Defaults to "<label> MDS".
#' @param dist_col Name of the distance column on `dist_df`.
#' @return Invisibly, a list with `sim_mat`, `mds_df`, and `dist_to_mean`.
run_similarity_pipeline <- function(dist_df, label,
                                    output_dir,
                                    region_path,
                                    diagnostics_path,
                                    figure_dir = '04_taste_similarity/mds',
                                    plot_title = NULL,
                                    dist_col = 'dist',
                                    save_dist_to_mean = TRUE,
                                    save_mds_plot = TRUE,
                                    save_mds_table = TRUE,
                                    method = NULL,
                                    reference_countries = NULL) {
    # 1. distance matrix + 2. similarity matrix
    dist_mat <- pairs_to_dist_matrix(dist_df, dist_col = dist_col)
    sim_mat  <- dist_matrix_to_similarity(dist_mat)

    sim_path <- file.path(output_dir, sprintf('%s_sim.csv', label))
    save_table(as.data.frame(sim_mat), sim_path)

    # 3. MDS
    mds_fit <- run_iso_mds(dist_mat)
    mds_result <- mds_fit$points

    region_meta <- load_region_meta(region_path)
    mds_df <- tibble(
        Dim.1 = mds_result[, 1],
        Dim.2 = mds_result[, 2],
        iso2  = colnames(dist_mat)
    ) %>%
        left_join(region_meta, by = 'iso2')

    if (save_mds_table) {
        save_table(mds_df, file.path(output_dir, sprintf('%s_mds.csv', label)))
    }
    if (is.null(method)) method <- sprintf('max-normalised %s distance', dist_col)
    save_similarity_diagnostics(
        label, sim_mat, mds_fit$stress,
        method = method,
        reference_countries = reference_countries,
        path = diagnostics_path
    )

    # 4. plot
    if (save_mds_plot) {
        if (is.null(plot_title)) plot_title <- sprintf('%s MDS', label)
        p <- mds_df %>%
            ggplot(aes(Dim.1, Dim.2, colour = region_colour)) +
            geom_point() +
            ggrepel::geom_label_repel(aes(label = country_short),
                                      size = 2, max.overlaps = 80) +
            scale_colour_identity() +
            theme(legend.position = 'none') +
            labs(title = plot_title)
        print(p)
        save_plot(file.path(figure_dir, sprintf('%s_mds', label)),
                  size = 'custom', width = 180, height = 100,
                  plot = p)
    }

    # 5. distance to global mean
    d2m <- NULL
    if (save_dist_to_mean) {
        d2m <- as.data.frame(as.table(dist_mat), stringsAsFactors = FALSE) %>%
            as_tibble() %>%
            rename(country1 = Var1, country2 = Var2, .dist = Freq) %>%
            filter(country1 != country2) %>%
            group_by(country1) %>%
            summarise(dist_to_mean = mean(.dist), .groups = 'drop') %>%
            rename(iso2 = country1) %>%
            mutate(variable = label, .before = iso2)

        d2m_path <- file.path(output_dir, sprintf('%s_dist_to_mean.csv', label))
        save_table(d2m, d2m_path)
    }

    invisible(list(sim_mat = sim_mat, mds_df = mds_df, dist_to_mean = d2m))
}


# -----------------------------------------------------------------------------
# Variant: similarity via correlation across a wide value matrix.
# -----------------------------------------------------------------------------

#' Country-pair similarity from a wide value matrix (one column per country).
#'
#' Used by aesthetic_similarity, which derives country similarity from
#' Spearman correlation between flattened 2D KDE surfaces.
#'
#' @param wide_df Wide tibble where each non-key column is a country's value
#'   vector (e.g. flattened KDE).
#' @param label Slug used in output filenames.
#' @param plot_title Title for the MDS plot.
#' @param method Correlation method passed to `cor()`.
#' @param key_cols Columns to drop before computing correlations.
run_correlation_similarity_pipeline <- function(wide_df, label,
                                                output_dir,
                                                region_path,
                                                diagnostics_path,
                                                figure_dir = '04_taste_similarity/mds',
                                                plot_title = NULL,
                                                method = 'spearman',
                                                use = 'pairwise.complete.obs',
                                                key_cols = c('experiment', 'x', 'y')) {
    value_mat <- wide_df %>% select(-any_of(key_cols))
    sim_mat <- cor(value_mat, use = use, method = method)

    save_table(
        as.data.frame(sim_mat),
        file.path(output_dir, sprintf('%s_similarity.csv', label))
    )

    dist_mat <- 1 - sim_mat
    mds_fit <- run_iso_mds(dist_mat)
    mds_result <- mds_fit$points

    region_meta <- load_region_meta(region_path)
    mds_df <- tibble(
        Dim.1 = mds_result[, 1],
        Dim.2 = mds_result[, 2],
        iso2  = colnames(sim_mat)
    ) %>%
        left_join(region_meta, by = 'iso2')

    save_table(mds_df, file.path(output_dir, sprintf('%s_mds.csv', label)))
    save_similarity_diagnostics(
        label, sim_mat, mds_fit$stress,
        method = sprintf('%s correlation (%s)', method, use),
        n_effective_rows = nrow(value_mat),
        path = diagnostics_path
    )

    if (is.null(plot_title)) plot_title <- sprintf('%s MDS', label)
    p <- mds_df %>%
        ggplot(aes(Dim.1, Dim.2, colour = region_colour)) +
        geom_point() +
        ggrepel::geom_label_repel(aes(label = country_short),
                                  size = 2, max.overlaps = 80) +
        scale_colour_identity() +
        theme(legend.position = 'none') +
        labs(title = plot_title)
    print(p)
    save_plot(
        file.path(figure_dir, sprintf('%s_mds', label)),
        size = 'custom', width = 180, height = 100, plot = p
    )

    long_dist <- as.data.frame(as.table(dist_mat)) %>%
        rename(country1 = Var1, country2 = Var2, dist = Freq) %>%
        as_tibble()
    d2m <- long_dist %>%
        filter(country1 != country2) %>%
        group_by(country1) %>%
        summarise(dist_to_mean = mean(dist, na.rm = TRUE), .groups = 'drop') %>%
        rename(iso2 = country1) %>%
        mutate(variable = label, .before = iso2)

    save_table(d2m, file.path(output_dir, sprintf('%s_dist_to_mean.csv', label)))

    invisible(list(sim_mat = sim_mat, mds_df = mds_df, dist_to_mean = d2m))
}


# -----------------------------------------------------------------------------
# Backward-compatible utility: convert a (country1, country2, similarity)
# table to a square distance matrix (1 - sim), used by mds_from_cor / plot_mds.
# -----------------------------------------------------------------------------

get_dist_mat <- function(pairwise_data) {
    countries <- sort(unique(c(pairwise_data$country1, pairwise_data$country2)))
    countries <- countries[!is.na(countries)]
    n <- length(countries)
    dist_matrix <- matrix(0, nrow = n, ncol = n,
                          dimnames = list(countries, countries))
    for (i in seq_len(nrow(pairwise_data))) {
        c1 <- pairwise_data$country1[i]
        c2 <- pairwise_data$country2[i]
        if (!is.na(c1) && !is.na(c2)) {
            d <- 1 - pairwise_data$similarity[i]
            dist_matrix[c1, c2] <- d
            dist_matrix[c2, c1] <- d
        }
    }
    dist_matrix
}
