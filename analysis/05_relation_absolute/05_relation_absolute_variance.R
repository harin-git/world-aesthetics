#' How much of each global taste space is relational versus absolute?
#' 
#' Two reduced surfaces are then fitted to the global surface:
#'   - relational: each grid point is replaced by the mean of all grid points
#'     with the same relational coordinate (log width/height for shape, bottom
#'     minus top control point for curvature, shortest-arc hue separation for
#'     colour, absolute interval for chords, signed interval for melodies),
#'     binned into 199 equal-width bins;
#'   - absolute: the additive surface of row and column means (each stimulus
#'     value's average liking, whatever its partner).
#' R^2 of each reduced surface against the global surface measures how much
#' of the map each account captures; their unique shares come from a joint
#' linear fit. Populations are resampled with replacement 10,000 times for 95%
#' percentile intervals on R^2 and on the relational - absolute difference.
#'
#' Inputs:  processed/02_taste_space/by_iso2_low/*.csv
#' Outputs:
#'   - processed/05_relation_absolute/global_relation_absolute_surfaces.csv
#'   - results/05_relation_absolute/relation_absolute_variance.csv
#'     (skipped when N_BOOT = 0, which only refreshes the surfaces)

source('analysis/util/setup.R')

N_BOOT <- as.integer(Sys.getenv("N_BOOT", "10000"))
N_BINS <- 199L
set.seed(20261012)

surfaces <- load_taste_space('processed/02_taste_space/by_iso2_low')

relation_coordinate <- function(x, y, modality) {
    switch(modality,
           shape = log(x / y),
           curvature = y - x,
           colour = { d <- abs(x - y) %% 360; pmin(d, 360 - d) },
           chord = abs(x - y),
           melody = y - x)
}

# Precompute per-modality grid geometry once.
geometry <- surfaces %>%
    distinct(experiment, x, y) %>%
    group_by(experiment) %>%
    group_modify(\(g, k) {
        rel <- relation_coordinate(g$x, g$y, k$experiment)
        g %>% mutate(rel_bin = cut(rel, N_BINS, labels = FALSE))
    }) %>%
    ungroup()

decompose <- function(global) {
    global %>%
        inner_join(geometry, by = c('experiment', 'x', 'y')) %>%
        group_by(experiment) %>%
        mutate(relational = ave(value, rel_bin),
               absolute = ave(value, x) + ave(value, y) - mean(value)) %>%
        ungroup() %>%
        select(experiment, x, y, observed = value, relational, absolute)
}

score <- function(global) {
    global %>%
        inner_join(geometry, by = c('experiment', 'x', 'y')) %>%
        group_by(experiment) %>%
        group_modify(\(g, k) {
            v <- g$value
            pred_rel <- ave(v, g$rel_bin)
            gm <- mean(v)
            pred_abs <- ave(v, g$x) + ave(v, g$y) - gm
            joint <- fitted(lm(v ~ pred_rel + pred_abs))
            tibble(r2_relational = r2_score(v, pred_rel),
                   r2_absolute = r2_score(v, pred_abs),
                   r2_joint = r2_score(v, joint))
        }) %>%
        ungroup() %>%
        mutate(unique_relational = r2_joint - r2_absolute,
               unique_absolute = r2_joint - r2_relational,
               difference = r2_relational - r2_absolute)
}

global_mean <- function(countries) {
    tibble(country = countries, w = 1) %>%
        count(country, name = 'w') %>%
        inner_join(surfaces, by = 'country', relationship = 'many-to-many') %>%
        group_by(experiment, x, y) %>%
        summarise(value = weighted.mean(value, w), .groups = 'drop')
}

countries <- unique(surfaces$country)
global <- global_mean(countries)
dir.create('processed/05_relation_absolute', showWarnings = FALSE, recursive = TRUE)
save_table(decompose(global), 'processed/05_relation_absolute/global_relation_absolute_surfaces.csv')
if (N_BOOT == 0) quit(save = 'no')
observed <- score(global)
boot <- map_dfr(seq_len(N_BOOT), \(b) {
    if (b %% 100 == 0) message(sprintf('Bootstrap %d of %d', b, N_BOOT))
    score(global_mean(sample(countries, replace = TRUE))) %>% mutate(boot = b)
})

ci <- boot %>%
    pivot_longer(-c(experiment, boot)) %>%
    group_by(experiment, name) %>%
    summarise(lower = quantile(value, 0.025), upper = quantile(value, 0.975),
              p_two_sided = if (first(name) == 'difference') {
                  min(1, 2 * min((1 + sum(value <= 0)) / (1 + n()), (1 + sum(value >= 0)) / (1 + n())))
              } else NA_real_, .groups = 'drop')

result <- observed %>%
    pivot_longer(-experiment, values_to = 'estimate') %>%
    left_join(ci, by = c('experiment', 'name')) %>%
    mutate(experiment = factor(experiment, MODALITIES)) %>%
    arrange(experiment, name)

dir.create('results/05_relation_absolute', showWarnings = FALSE, recursive = TRUE)
save_table(result, 'results/05_relation_absolute/relation_absolute_variance.csv')
print(result %>% filter(name %in% c('r2_relational', 'r2_absolute', 'difference', 'r2_joint')),
      n = Inf, width = Inf)
