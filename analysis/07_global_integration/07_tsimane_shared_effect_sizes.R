#' Report Tsimane Cohen's d for the preferences shared with the online pool.
#'
#' Inputs: data/public/ratings/online_tsimane_ratings.csv; H4, H11, H12 primary tables.
#' Output: results/07_global_integration/tsimane_shared_effect_sizes.csv

source('analysis/util/setup.R')
source('analysis/07_global_integration/_tsimane_reporting_helpers.R')

N_BOOT <- 10000L
SEED <- 20260707L
SHARED <- c('04_large_small', '11_consonance', '12_equal_temperament')
OUT_PATH <- 'results/07_global_integration/tsimane_shared_effect_sizes.csv'

definition_lines <- readLines(
    'analysis/07_global_integration/02_tsimane_river_universality.R'
)
stop_at <- grep('^# SUMMARIES AND PLOTS', definition_lines)
stopifnot(length(stop_at) == 1)
eval(parse(text = definition_lines[seq_len(stop_at - 2)]))

report <- purrr::map_dfr(claims, \(claim) {
    if (!claim$hypothesis_id %in% SHARED) return(NULL)
    primary <- read_csv(
        sprintf('results/06_universality/%s_society_results.csv',
                claim$hypothesis_id),
        show_col_types = FALSE
    ) %>% filter(iso2 == 'Tsimane')
    stopifnot(nrow(primary) == 1L)
    stats <- clustered_trial_equivalence(
        claim$data, claim$c1, claim$c2,
        margin_d = 0.2, n_boot = N_BOOT, seed = SEED
    )
    if (sign(stats$effect_z) != sign(primary$m_diff)) {
        stop(sprintf('Orientation differs for %s.', claim$hypothesis_id))
    }
    stats %>%
        mutate(hypothesis_id = claim$hypothesis_id,
               primary_effect_z = primary$m_diff,
               primary_directional_p = primary$p_value,
               .before = 1)
})

save_table(report, OUT_PATH)
print(report %>% select(hypothesis_id, primary_effect_z, primary_directional_p,
                        d_pooled, d_ci95_lower, d_ci95_upper),
      width = Inf)
