#' Split-half reliability of the 2D KDE preference map as a function of the
#' sample size N (a post-hoc power analysis).
#'
#' For every modality, every country, and every target sample size N in
#' {10, 15, ..., 100} we:
#'   1. Draw N participants uniformly from the country's pool (when the pool
#'      has at least N).
#'   2. Split those N participants into two disjoint halves of size floor(N/2).
#'   3. Fit a 2D KDE on each half with the published kernel parameters, take
#'      the Pearson correlation between flattened surfaces, and apply the
#'      Spearman-Brown correction r_SB = 2r / (1 + r).
#'   4. Average over N_BOOT bootstrap redraws.
#'
#' The per-country r_SB(N) curves are then aggregated to a modality-level
#' trend with a cross-country 95% t-ribbon.

source('analysis/supplementary/reliability/_helpers.R')

# Hyperparameters --------------------------------------------------------------
N_VALUES <- seq(10, 100, by = 5)
N_BOOT   <- 1           # placeholder; raise for the final figure
SEED     <- 20261023

OUT_DIR_DATA <- PATHS$reliability
dir.create(OUT_DIR_DATA, showWarnings = FALSE, recursive = TRUE)

# Modality palette: viridis-style, colour-blind-safe, keeps the published
# order (shape, curvature, colour, chord, melody)
modality_palette <- c(
  shape     = '#440154',
  curvature = '#3B528B',
  colour    = '#21918C',
  chord     = '#5EC962',
  melody    = '#FDE725'
)

# Data -------------------------------------------------------------------------
exp_df <- load_experiment_data()

# Pre-split the full frame into a named list of per-cell tibbles ONCE so that
# the mclapply body does a cheap list lookup instead of filtering a 2.6M-row
# frame on every job.
cell_list <- exp_df %>%
  group_by(iso2, type) %>%
  group_split() %>%
  setNames(map_chr(., ~ paste(.x$iso2[1], .x$type[1], sep = '|')))

# Build a thin (country, modality) job list -- each job iterates over the 19
# target N values internally. Fewer / larger jobs means less mclapply overhead,
# and lets us print progress after each country x modality cell finishes.
country_modality_pool <- exp_df %>%
  group_by(iso2, type) %>%
  summarise(n_available = n_distinct(participant_id), .groups = 'drop') %>%
  rename(modality = type)

jobs <- expand_grid(
  iso2     = sort(unique(exp_df$iso2)),
  modality = MODALITIES
) %>%
  left_join(country_modality_pool, by = c('iso2', 'modality')) %>%
  filter(!is.na(n_available), n_available >= min(N_VALUES)) %>%
  mutate(key = paste(iso2, modality, sep = '|'))

message(sprintf('Jobs: %d (country x modality cells)', nrow(jobs)))

rm(exp_df); invisible(gc(verbose = FALSE))

n_cores <- detect_cores()
message(sprintf('Cores: %d | N_VALUES: %d | N_BOOT: %d',
                n_cores, length(N_VALUES), N_BOOT))

# Run --------------------------------------------------------------------------
t_start <- Sys.time()
progress_env <- new.env(parent = emptyenv()); progress_env$i <- 0L
progress_total <- nrow(jobs)

results <- mclapply(seq_len(nrow(jobs)), function(i) {
  cell_df <- cell_list[[jobs$key[i]]]
  mod_i   <- jobs$modality[i]
  n_avail <- jobs$n_available[i]

  # sweep target N values that the country's pool can support
  targets <- N_VALUES[N_VALUES <= n_avail]

  out <- map_dfr(targets, function(n_tgt) {
    res <- split_half_one_cell(cell_df, modality = mod_i,
                               n_boot = N_BOOT, n_sample = n_tgt,
                               seed = SEED + 1000L * i + n_tgt)
    bind_cols(tibble(n_target = n_tgt), res)
  })

  # stderr progress line (mclapply preserves child stderr interactively)
  cat(sprintf('[%3d/%3d]  %s  %s\n',
              i, progress_total, jobs$iso2[i], mod_i),
      file = stderr())

  bind_cols(tibble(iso2 = jobs$iso2[i], modality = mod_i), out)
}, mc.cores = n_cores, mc.preschedule = TRUE)

message(sprintf('Completed in %.1f min',
                as.numeric(Sys.time() - t_start, units = 'mins')))

per_cell_df <- bind_rows(results) %>%
  mutate(modality = factor(modality, levels = MODALITIES))

save_table(per_cell_df,
           file.path(OUT_DIR_DATA, 'reliability_by_n_per_country.csv'))

# Cross-country aggregate per (modality, N) ------------------------------------
trend_df <- per_cell_df %>%
  filter(is.finite(r_sb)) %>%
  group_by(modality, n_target) %>%
  summarise(mean_r_sb = mean(r_sb),
            ci95      = ci(r_sb),
            lower     = mean_r_sb - ci95,
            upper     = mean_r_sb + ci95,
            n_cells   = n(),
            .groups   = 'drop')

save_table(trend_df,
           file.path(OUT_DIR_DATA, 'reliability_by_n_trend.csv'))

# Figure -----------------------------------------------------------------------
fig <- ggplot(trend_df,
              aes(x = n_target, y = mean_r_sb,
                  colour = modality, fill = modality)) +
  geom_hline(yintercept = 0, linetype = 'dashed',
             colour = 'grey55', linewidth = 0.3) +
  geom_ribbon(aes(ymin = lower, ymax = upper),
              alpha = 0.18, colour = NA) +
  geom_line(linewidth = 0.55) +
  geom_point(size = 1.2) +
  scale_colour_manual(values = modality_palette, name = 'Modality') +
  scale_fill_manual(values = modality_palette, guide = 'none') +
  scale_x_continuous(breaks = seq(10, 100, 10),
                     expand = expansion(mult = c(0.02, 0.02))) +
  scale_y_continuous(limits = c(-0.05, 1), breaks = seq(0, 1, 0.2),
                     expand = expansion(mult = c(0.02, 0.02))) +
  labs(x = 'Number of participants (N)',
       y = expression(atop('Split-half reliability',
                           '(Spearman-Brown corrected, '*italic(r)[SB]*')'))) +
  theme(legend.position = 'right')

save_plot('SI/split_half_by_n', plot = fig,
          size = 'custom', width = 120, height = 80, pdf = TRUE)

message('Done.')
