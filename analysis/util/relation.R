#' Modality-specific relational coordinate.
#'
#' Sourced via analysis/util/setup.R; do not source directly.
#'
#' Given a tibble with two stimulus columns, append a single column that
#' captures the symmetry-respecting "relation" between them. This is the
#' coordinate along which the joint preference surface is invariant under
#' the natural symmetry of each modality:
#'
#'   shape     -> log(x / y)                            (W:H ratio)
#'   curvature -> y - x                                 (signed difference)
#'   colour    -> pmin(|x - y|, 360 - |x - y|)          (circular hue diff)
#'   chord     -> |x - y|                               (interval magnitude)
#'   melody    -> y - x                                 (signed pitch step)
#'
#' The sign convention for `curvature` and `melody` follows
#' preference_decomposition.R / invariance_test.R; downstream code uses the
#' coordinate either as a grouping variable or as input to a smoother that is
#' invariant to the sign, so it does not affect numerical results.

add_relation <- function(df,
                         modality,
                         x_col   = 'x',
                         y_col   = 'y',
                         out_col = 'relation') {
    stopifnot(x_col %in% colnames(df), y_col %in% colnames(df))

    x <- df[[x_col]]
    y <- df[[y_col]]

    rel <- switch(modality,
        shape     = log(x / y),
        curvature = y - x,
        colour    = pmin(abs(x - y), 360 - abs(x - y)),
        chord     = abs(x - y),
        melody    = y - x,
        stop(sprintf("Unsupported modality: %s", modality))
    )

    df[[out_col]] <- rel
    df
}


#' Apply `add_relation()` per row according to a `modality_col`.
#'
#' Use when a single tibble holds multiple modalities (typical for the merged
#' 2D KDE table) and you need the modality-specific relation as a single
#' new column.
#'
#' @param df Tibble with `x_col`, `y_col`, and `modality_col`.
#' @param modality_col Column whose values name the modality for each row.
#' @return The input tibble with `out_col` appended.
add_relation_by <- function(df,
                            modality_col = 'experiment',
                            x_col        = 'x',
                            y_col        = 'y',
                            out_col      = 'relation',
                            digits       = NULL) {
    stopifnot(modality_col %in% colnames(df))
    df %>%
        group_split(.data[[modality_col]]) %>%
        map_dfr(function(group) {
            mod <- unique(group[[modality_col]])
            stopifnot(length(mod) == 1L)
            out <- add_relation(group, modality = mod,
                                x_col = x_col, y_col = y_col,
                                out_col = out_col)
            if (!is.null(digits)) out[[out_col]] <- round(out[[out_col]], digits)
            out
        })
}
