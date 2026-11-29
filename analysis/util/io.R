#' Input / output helpers.
#'
#' Sourced via analysis/util/setup.R; do not source directly.
#'
#' Input paths are required so they remain visible in each analysis script.
#' Save helpers create their parent directory automatically.


# -----------------------------------------------------------------------------
# Generic loaders
# -----------------------------------------------------------------------------

#' Concatenate every CSV in a folder into one tibble.
load_from_folder <- function(path) {
    files <- list.files(path, pattern = '\\.csv$', full.names = TRUE)
    message(sprintf('Loading %d CSVs from %s', length(files), path))
    map(files, ~ read_csv(.x, show_col_types = FALSE),
        .progress = 'Loading CSVs') %>%
        list_rbind() %>%
        as_tibble()
}


# -----------------------------------------------------------------------------
# Cleaned experiment data + region metadata
# -----------------------------------------------------------------------------
#' Load cleaned experiment ratings.
#'
#' @param path Path to the analysis-ready experiment CSV.
#' @param exclude_failed If `TRUE`, remove rows explicitly marked as failed.
#'   Missing failure flags are retained.
load_experiment_data <- function(path,
                                 modalities = MODALITIES,
                                 columns = NULL,
                                 exclude_failed = FALSE) {
    data <- if (is.null(columns)) {
        read_csv(
            path,
            col_types = cols(failed_reason = col_character()),
            show_col_types = FALSE
        )
    } else {
        read_csv(
            path,
            col_select = all_of(columns),
            col_types = cols(failed_reason = col_character()),
            show_col_types = FALSE
        )
    }

    data <- data %>%
        as_tibble() %>%
        filter(type %in% modalities)

    if (exclude_failed) {
        if (!'failed' %in% colnames(data)) {
            stop('exclude_failed = TRUE requires the failed column.')
        }
        data <- data %>% filter(is.na(failed) | !failed)
    }

    data
}


load_participant_data <- function(path) {
    read_csv(path, show_col_types = FALSE) %>% as_tibble()
}


load_region_meta <- function(path) {
    read_csv(path, show_col_types = FALSE) %>% as_tibble()
}


#' Region metadata + a named palette + canonical region order.
#'
#' Returned as a list with `meta`, `palette`, and `levels` so downstream code
#' can use `regions$palette` directly with `scale_*_manual(values = ...)`.
load_region_palette <- function(path) {
    meta <- load_region_meta(path)

    palette <- meta %>%
        distinct(region, region_colour) %>%
        filter(!is.na(region)) %>%
        deframe()

    levels_in_data <- intersect(REGION_LEVELS, names(palette))
    extra_levels   <- setdiff(names(palette), levels_in_data)
    levels         <- c(levels_in_data, extra_levels)

    list(meta = meta, palette = palette[levels], levels = levels)
}


# -----------------------------------------------------------------------------
# Predictors / similarity matrices / KDE surfaces
# -----------------------------------------------------------------------------

load_predictors <- function(path) {
    read_csv(path, show_col_types = FALSE) %>% as_tibble()
}


load_demographic <- function(path) {
    # na = '' keeps Namibia's ISO2 code "NA" from being read as missing
    read_csv(path, show_col_types = FALSE, na = '') %>% as_tibble()
}


load_taste_space <- function(dir) {
    taste_space <- load_from_folder(dir)
    if ('iso2' %in% names(taste_space) && !'country' %in% names(taste_space)) {
        taste_space <- taste_space %>% rename(country = iso2)
    }
    taste_space
}


load_2d_kde_lab <- function(dir) {
    load_from_folder(dir)
}


#' Read a similarity matrix saved by a country-similarity pipeline.
load_similarity_matrix <- function(label, dir,
                                   suffix = '_similarity.csv') {
    read_csv(file.path(dir, paste0(label, suffix)),
             show_col_types = FALSE)
}


#' Same as `load_similarity_matrix()` but as a square base-R matrix with
#' iso2 codes on both row and column names. Required by `mantel_test()`,
#' which needs aligned dimnames to intersect countries between matrices.
load_similarity_square <- function(label, dir,
                                   suffix = '_similarity.csv') {
    sim       <- load_similarity_matrix(label, dir, suffix)
    countries <- colnames(sim)
    mat       <- as.matrix(sim)
    dimnames(mat) <- list(countries, countries)
    mat
}


#' Wide similarity matrix -> long (country1, country2, similarity, variable).
load_similarity_long <- function(label, dir,
                                 suffix = '_similarity.csv') {
    sim <- load_similarity_matrix(label, dir, suffix)
    countries <- colnames(sim)
    sim %>%
        as_tibble() %>%
        mutate(country1 = countries) %>%
        pivot_longer(cols = -country1,
                     names_to = 'country2',
                     values_to = 'similarity') %>%
        mutate(variable = label, .before = country1)
}


# -----------------------------------------------------------------------------
# Save helpers
# -----------------------------------------------------------------------------

#' Write a tibble to CSV, creating the parent directory if needed.
#' Uses empty string for missing values so Namibia's ISO2 code "NA" is preserved.
save_table <- function(df, path) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    write_csv(df, path, na = '')
    message(sprintf('Saved csv to %s', path))
}


#' Save the data plotted in one panel of a main or Extended Data figure, or one
#' Extended Data table, as source data.
#'
#' @param df The data frame exactly as plotted (one row per plotted element).
#' @param name Panel label, e.g. 'Fig_3b', 'ED_Fig_2c' or 'ED_Table_1'.
#'   Supplementary figures do not get source data.
save_source_data <- function(df, name) {
    stopifnot(grepl('^(Fig_[1-5]|ED_Fig_[1-9]|ED_Table_[0-9]+)[a-z]*$', name))
    save_table(df, file.path('source_data', paste0(name, '.csv')))
}


#' Number of cores to use for mclapply jobs (capped to leave headroom).
detect_cores <- function(reserve = 1L, cap = 8L) {
    n <- tryCatch(parallel::detectCores(logical = FALSE), error = function(e) 1L)
    if (!is.finite(n) || n < 1) n <- 1L
    max(1L, min(cap, n - reserve))
}


# -----------------------------------------------------------------------------
# Helper: extract the latest-year value of a variable from an OWID-style CSV
# -----------------------------------------------------------------------------

#' One row per country: most recent non-missing observation of `value_col`.
#'
#' Optional bounds are applied *before* choosing the latest year, so
#' `year_max` excludes projections and `year_min` drops stale early rows
#' without discarding a country that has a later valid observation.
#'
#' @param df Tibble with country code, year, and value columns.
#' @param var Output name for the value column.
#' @param year_min,year_max Inclusive year bounds (optional).
#' @param code_col,year_col,value_col Source column names, or a positional
#'   index for `value_col` (OWID's 4th column by default).
#' @return Tibble with `Code`, `Year`, and `<var>`.
latest_value <- function(df, var,
                         year_min  = NULL,
                         year_max  = NULL,
                         code_col  = 'Code',
                         year_col  = 'Year',
                         value_col = 4L) {
    df <- as_tibble(df) %>%
        rename(.code = !!sym(code_col), .year = !!sym(year_col)) %>%
        mutate(.value = .[[value_col]]) %>%
        filter(!is.na(.code), !is.na(.year), !is.na(.value))

    if (!is.null(year_min)) df <- df %>% filter(.year >= year_min)
    if (!is.null(year_max)) df <- df %>% filter(.year <= year_max)

    df %>%
        group_by(.code) %>%
        filter(.year == max(.year)) %>%
        slice(1) %>%
        ungroup() %>%
        select(Code = .code, Year = .year, !!var := .value)
}
