#' Split-half reliability of the 2D KDE preference map for every society x modality.
#'
#' Procedure (per country x modality cell):
#'   1. Randomly split the unique participants into two disjoint halves.
#'   2. Fit a 2D KDE preference surface independently on each half using the
#'      same kernel parameters as the published 2D maps.
#'   3. Compute Pearson correlation between the two flattened surfaces and
#'      project to full-sample equivalent via Spearman-Brown: r_SB = 2r/(1+r).
#'   4. Average over N_BOOT replications.

source('analysis/supplementary/reliability/_helpers.R')

# Hyperparameters --------------------------------------------------------------
N_BOOT <- 10          # placeholder; switch to 100 for the final figure
SEED   <- 20261022

OUT_DIR_DATA <- PATHS$reliability
dir.create(OUT_DIR_DATA, showWarnings = FALSE, recursive = TRUE)

# Data + palette ---------------------------------------------------------------
exp_df  <- load_experiment_data()
regions <- load_region_palette()

# Parallel grid ----------------------------------------------------------------
jobs <- expand_grid(iso2 = sort(unique(exp_df$iso2)), modality = MODALITIES)

n_cores <- detect_cores()
message(sprintf('Cells: %d | cores: %d | N_BOOT: %d', nrow(jobs), n_cores, N_BOOT))

t_start <- Sys.time()
results <- mclapply(seq_len(nrow(jobs)), function(i) {
  cell_df <- exp_df %>% filter(iso2 == jobs$iso2[i], type == jobs$modality[i])
  res <- if (nrow(cell_df) == 0) {
    tibble(r_raw = NA_real_, r_sb = NA_real_, r_sb_sd = NA_real_,
           n_boot_valid = 0L,
           n_participants_used = 0L, n_participants_available = 0L)
  } else {
    split_half_one_cell(cell_df, modality = jobs$modality[i],
                        n_boot = N_BOOT, seed = SEED + 1000 * i)
  }
  bind_cols(tibble(iso2 = jobs$iso2[i], modality = jobs$modality[i]), res)
}, mc.cores = n_cores, mc.preschedule = FALSE)

message(sprintf('Completed in %.1f min',
                as.numeric(Sys.time() - t_start, units = 'mins')))

# Tidy + save ------------------------------------------------------------------
summary_df <- bind_rows(results) %>%
  left_join(regions$meta %>% select(iso2, country, country_short,
                                    region, global_region, region_colour),
            by = 'iso2') %>%
  mutate(modality = factor(modality, levels = MODALITIES),
         region   = factor(region, levels = regions$levels)) %>%
  arrange(modality, desc(r_sb))

save_table(summary_df, file.path(OUT_DIR_DATA, 'reliability_summary.csv'))

# Panel-level tibbles ----------------------------------------------------------
plot_df <- summary_df %>% filter(is.finite(r_sb))

global_df <- plot_df %>%
  group_by(modality) %>%
  summarise(mean_r_sb = mean(r_sb),
            ci95      = ci(r_sb),
            lower     = mean_r_sb - ci95,
            upper     = mean_r_sb + ci95,
            n_cells   = n(),
            .groups   = 'drop')

save_table(global_df, file.path(OUT_DIR_DATA, 'global_mean_by_modality.csv'))

country_df <- plot_df %>%
  group_by(iso2, country, country_short, region) %>%
  summarise(mean_r_sb = mean(r_sb), .groups = 'drop') %>%
  arrange(mean_r_sb) %>%
  mutate(country_label = coalesce(country_short, country),
         country_label = factor(country_label, levels = country_label))

save_table(country_df, file.path(OUT_DIR_DATA, 'country_mean_across_modalities.csv'))

# Figure -----------------------------------------------------------------------
region_scale_colour <- scale_colour_manual(values = regions$palette,
                                           name = 'Region', drop = FALSE)
region_scale_fill   <- scale_fill_manual(values = regions$palette,
                                         name = 'Region', drop = FALSE)

panel_A <- ggplot(plot_df, aes(x = modality, y = r_sb)) +
  geom_hline(yintercept = 0, linetype = 'dashed',
             colour = 'grey55', linewidth = 0.3) +
  geom_jitter(aes(colour = region),
              width = 0.18, height = 0, size = 1.0, alpha = 0.8) +
  geom_errorbar(data = global_df,
                aes(x = modality, ymin = lower, ymax = upper),
                width = 0.12, linewidth = 0.45, colour = 'black',
                inherit.aes = FALSE) +
  geom_point(data = global_df,
             aes(x = modality, y = mean_r_sb),
             shape = 23, fill = 'white', colour = 'black',
             size = 2.4, stroke = 0.6, inherit.aes = FALSE) +
  facet_wrap(~ modality, nrow = 1, scales = 'free_x') +
  region_scale_colour +
  scale_y_continuous(limits = c(min(-0.05, min(plot_df$r_sb) - 0.02), 1),
                     breaks = seq(0, 1, 0.2),
                     expand = expansion(mult = c(0.02, 0.02))) +
  labs(x = NULL,
       y = expression(atop('Split-half reliability',
                           '(Spearman-Brown corrected, '*italic(r)[SB]*')'))) +
  theme(axis.text.x     = element_blank(),
        axis.ticks.x    = element_blank(),
        panel.spacing   = unit(0.6, 'lines'),
        legend.position = 'none')

panel_B <- ggplot(country_df,
                  aes(x = country_label, y = mean_r_sb, fill = region)) +
  geom_hline(yintercept = 0, linetype = 'dashed',
             colour = 'grey55', linewidth = 0.3) +
  geom_col(width = 0.75, colour = NA) +
  region_scale_fill +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2),
                     expand = expansion(mult = c(0.01, 0.02))) +
  labs(x = NULL,
       y = expression(atop('Mean split-half',
                           'reliability ('*italic(r)[SB]*')'))) +
  theme(axis.text.x     = element_text(angle = 60, hjust = 1, vjust = 1, size = 5),
        axis.ticks.x    = element_line(linewidth = 0.2),
        legend.position = 'bottom',
        legend.key.size = unit(3, 'mm'))

fig <- panel_A / panel_B +
  plot_layout(heights = c(1.4, 1)) +
  plot_annotation(
    tag_levels = 'A',
    theme      = theme(plot.tag = element_text(size = 9, face = 'bold',
                                               family = 'Helvetica'))
  )

save_plot('SI/split_half_reliability', plot = fig,
          size = 'custom', width = 183, height = 140, pdf = TRUE)

message('Done.')
