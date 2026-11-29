#' Estimate split-half reliability of two-dimensional taste spaces.
#'
#' Global: each iteration divides countries into disjoint halves, resamples
#' countries with replacement within each half, and correlates the two mean
#' taste spaces. Population: each iteration randomly splits a population's
#' participants into two disjoint halves (no resampling), smooths each half on
#' the same 100 × 100 grid, correlates the two surfaces and applies the
#' Spearman-Brown correction.
#'
#' Inputs:
#'   - processed/02_taste_space/by_iso2_low/*.csv
#'   - data/public/ratings/online_tsimane_ratings.csv (response timeouts excluded)
#'   - data/public/meta/region.csv
#'
#' Outputs:
#'   - results/02_taste_space/global_taste_space_split_half_summary.csv
#'   - results/02_taste_space/population_taste_space_split_half_summary.csv
#'   - figures/02_taste_space/reliability_split_half.png

source('analysis/util/setup.R')

N_BOOT <- 100           # population split-half iterations (expensive)
N_BOOT_GLOBAL <- 10000  # global split-half iterations (cheap)
SEED <- 42

set.seed(SEED)

all_taste_spaces <- load_from_folder(
    path = 'processed/02_taste_space/by_iso2_low'
)

########################################################
# GLOBAL TASTE SPACE SPLIT-HALF RELIABILITY
########################################################
split_half_global <- function(data, experiment, n_boot = N_BOOT_GLOBAL) {
    exp_df <- data %>%
        filter(experiment == !!experiment) %>%
        mutate(grid_id = paste(x, y, sep = '_')) %>%
        arrange(iso2, x, y)

    populations <- sort(unique(exp_df$iso2))
    n_half <- floor(length(populations) / 2)

    taste_space_mat <- exp_df %>%
        select(iso2, grid_id, value) %>%
        pivot_wider(
            names_from = grid_id,
            values_from = value
        ) %>%
        arrange(iso2)

    values <- as.matrix(
        taste_space_mat %>% select(-iso2)
    )

    map_dfr(seq_len(n_boot), function(i) {
        shuffled <- sample(seq_along(populations))
        half_1_pool <- shuffled[seq_len(n_half)]
        half_2_pool <- shuffled[(n_half + 1):(2 * n_half)]
        half_1 <- sample(half_1_pool, n_half, replace = TRUE)
        half_2 <- sample(half_2_pool, n_half, replace = TRUE)

        r <- cor(
            colMeans(values[half_1, , drop = FALSE]),
            colMeans(values[half_2, , drop = FALSE]),
            method = 'pearson'
        )

        tibble(
            boot = i,
            experiment = experiment,
            r_pearson = r,
            n_countries_half = n_half
        )
    })
}

boot_df <- map_dfr(MODALITIES, \(experiment) {
    message(sprintf('Bootstrapping %s', experiment))
    split_half_global(all_taste_spaces, experiment)
})

summary_df <- boot_df %>%
    group_by(experiment) %>%
    summarise(
        mean_r_pearson = mean(r_pearson, na.rm = TRUE),
        sd_r_pearson = sd(r_pearson, na.rm = TRUE),
        lower = quantile(r_pearson, 0.025, na.rm = TRUE),
        upper = quantile(r_pearson, 0.975, na.rm = TRUE),
        n_boot_valid = sum(is.finite(r_pearson)),
        n_countries_half = first(n_countries_half),
        .groups = 'drop'
    )

save_table(
    summary_df,
    'results/02_taste_space/global_taste_space_split_half_summary.csv'
)


########################################################
# PER COUNTRY/MODALITY SPLIT-HALF RELIABILITY
########################################################
# Randomly split participants into two disjoint halves, smooth each half
# (n_grid = 100), and Pearson-correlate the surfaces. Spearman-Brown correct
# for the halved sample:
# r_SB = 2r / (1 + r). Repeat N_BOOT times and save one summary row per cell.

N_GRID_SPLIT <- 100

# Same trial set as the taste spaces: response timeouts excluded.
ratings <- load_experiment_data(
    'data/public/ratings/online_tsimane_ratings.csv',
    columns = c('iso2', 'type', 'participant_id', 'stim1', 'stim2', 'z_answer',
                'failed', 'failed_reason'),
    exclude_failed = TRUE
) %>%
    select(-failed, -failed_reason) %>%
    filter(!is.na(z_answer))

region_meta <- load_region_meta(
    path = 'data/public/meta/region.csv'
)

cell_list <- ratings %>%
    group_by(iso2, type) %>%
    group_split() %>%
    setNames(
        map_chr(
            .,
            ~ paste(.x$iso2[1], .x$type[1], sep = '|')
        )
    )

jobs <- ratings %>%
    distinct(iso2, type) %>%
    mutate(
        type = factor(type, levels = MODALITIES),
        key = paste(iso2, type, sep = '|')
    ) %>%
    arrange(iso2, type)

rm(ratings)
invisible(gc(verbose = FALSE))

split_half_participants <- function(cell_df, modality, n_boot = N_BOOT,
                                    n_grid = N_GRID_SPLIT) {
    rng <- RANGES[[modality]]
    pids <- unique(cell_df$participant_id)
    n <- length(pids)
    n_half <- floor(n / 2)

    empty <- tibble(
        iso2 = cell_df$iso2[1],
        experiment = modality,
        mean_r_pearson = NA_real_,
        sd_r_pearson = NA_real_,
        mean_r_sb = NA_real_,
        sd_r_sb = NA_real_,
        lower_r_sb = NA_real_,
        upper_r_sb = NA_real_,
        n_boot_valid = 0L,
        n_participants = n,
        n_participants_half = n_half
    )

    if (n_half < 1L) {
        return(empty)
    }

    rs <- replicate(n_boot, {
        shuffled <- sample(pids)
        half_1 <- shuffled[seq_len(n_half)]
        half_2 <- shuffled[(n_half + 1):(2 * n_half)]
        d1 <- cell_df %>% filter(participant_id %in% half_1)
        d2 <- cell_df %>% filter(participant_id %in% half_2)
        period <- if (modality == 'colour') 360 else NULL

        k1 <- kernel_smooth(
            d1,
            range = rng,
            n_grid = n_grid,
            Dx = DX_DEFAULT,
            l = L_DEFAULT,
            period = period
        )
        k2 <- kernel_smooth(
            d2,
            range = rng,
            n_grid = n_grid,
            Dx = DX_DEFAULT,
            l = L_DEFAULT,
            period = period
        )
        suppressWarnings(
            cor(k1$value, k2$value, method = 'pearson')
        )
    })
    rs <- as.numeric(rs)
    rs_sb <- (2 * rs) / (1 + rs)

    tibble(
        iso2 = cell_df$iso2[1],
        experiment = modality,
        mean_r_pearson = mean(rs, na.rm = TRUE),
        sd_r_pearson = sd(rs, na.rm = TRUE),
        mean_r_sb = mean(rs_sb, na.rm = TRUE),
        sd_r_sb = sd(rs_sb, na.rm = TRUE),
        lower_r_sb = unname(
            quantile(rs_sb, 0.025, na.rm = TRUE)
        ),
        upper_r_sb = unname(
            quantile(rs_sb, 0.975, na.rm = TRUE)
        ),
        n_boot_valid = sum(is.finite(rs)),
        n_participants = n,
        n_participants_half = n_half
    )
}

n_cores <- as.integer(Sys.getenv('N_CORES', '4'))
message(sprintf(
    'Population x modality cells: %d | cores: %d | N_BOOT: %d',
    nrow(jobs),
    n_cores,
    N_BOOT
))

t_start <- Sys.time()
cell_summaries <- parallel::mclapply(seq_len(nrow(jobs)), function(i) {
    set.seed(SEED + i)
    result <- split_half_participants(
        cell_list[[jobs$key[i]]],
        as.character(jobs$type[i])
    )
    cat(
        sprintf(
            '[%3d/%3d]  %s  %s\n',
            i,
            nrow(jobs),
            jobs$iso2[i],
            jobs$type[i]
        ),
        file = stderr()
    )
    result
}, mc.cores = n_cores, mc.preschedule = FALSE)

message(sprintf(
    'Completed in %.1f min',
    as.numeric(Sys.time() - t_start, units = 'mins')
))

pop_summary_df <- bind_rows(cell_summaries) %>%
    left_join(
        region_meta %>% select(iso2, country),
        by = 'iso2'
    ) %>%
    relocate(country, .after = iso2) %>%
    mutate(
        experiment = factor(experiment, levels = MODALITIES)
    ) %>%
    arrange(iso2, experiment)

save_table(
    pop_summary_df,
    'results/02_taste_space/population_taste_space_split_half_summary.csv'
)

########################################################
# PLOT RELIABILITY BY COUNTRY & MODALITY
########################################################
# Intervals are 95% t-intervals across cells. Spearman-Brown reliability
# cannot exceed 1, so upper limits are capped at 1.
agg_iso2 <- pop_summary_df %>%
    filter(is.finite(mean_r_sb)) %>%
    group_by(iso2) %>%
    summarise(mean_ci(mean_r_sb), .groups = 'drop') %>%
    mutate(upper_ci = pmin(upper_ci, 1)) %>%
    left_join(
        region_meta %>%
            select(iso2, region, region_colour),
        by = 'iso2'
    ) %>%
    mutate(
        region = factor(region, levels = REGION_LEVELS),
        iso2 = fct_reorder(iso2, m)
    )

region_palette <- region_meta %>%
    distinct(region, region_colour) %>%
    filter(!is.na(region)) %>%
    deframe()

agg_modality <- pop_summary_df %>%
    filter(is.finite(mean_r_sb)) %>%
    group_by(experiment) %>%
    summarise(mean_ci(mean_r_sb), .groups = 'drop') %>%
    mutate(
        upper_ci = pmin(upper_ci, 1),
        experiment = factor(experiment, levels = MODALITIES)
    )

ylab_sb <- expression(
    'Split-half reliability (' * italic(r)[SB] * ')'
)

p_modality <- ggplot(agg_modality, aes(x = experiment, y = m)) +
    geom_bar(stat = 'identity', fill = 'grey50', width = 0.5) +
    geom_point() +
    geom_errorbar(
        aes(ymin = lower_ci, ymax = upper_ci),
        width = 0.2
    ) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(tag = 'a', x = NULL, y = ylab_sb)

p_iso2 <- ggplot(agg_iso2, aes(x = iso2, y = m, fill = region)) +
    geom_col(width = 0.75, colour = NA) +
    geom_errorbar(
        aes(ymin = lower_ci, ymax = upper_ci),
        width = 0.2
    ) +
    scale_fill_manual(values = region_palette, name = NULL) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(tag = 'b', x = NULL, y = ylab_sb) +
    theme(
        axis.text.x = element_text(
            angle = 90,
            hjust = 1,
            vjust = 0.5
        ),
        legend.position = 'bottom',
        legend.key.size = unit(3, 'mm')
    )

p_reliability <- wrap_plots(
    p_modality,
    p_iso2,
    ncol = 1,
    heights = c(1, 1)
)

save_plot(
    '02_taste_space/reliability_split_half',
    plot = p_reliability,
    size = 'full',
    height = 110
)
