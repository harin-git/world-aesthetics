#' Check saved Tsimane reporting results against the primary hypotheses.
source('analysis/util/setup.R')

output <- read_csv('results/07_global_integration/tsimane_reporting.csv',
                   show_col_types = FALSE)
stopifnot(identical(sort(output$hypothesis_id),
                    c('01_square', '05_curve_straight',
                      '09_blue', '10_mud_colour')),
          all(output$margin_d == 0.2),
          all(output$n_participants > 2),
          all(output$n_trials > output$n_participants),
          all(output$p_equivalence >= 0 & output$p_equivalence <= 1),
          all(output$equivalent == (output$p_equivalence < 0.05)),
          all(output$equivalent ==
              (output$d_ci90_lower > -0.2 & output$d_ci90_upper < 0.2)))

for (id in output$hypothesis_id) {
    primary <- read_csv(file.path('results/06_universality',
                                  paste0(id, '_society_results.csv')),
                        show_col_types = FALSE) %>%
        filter(iso2 == 'Tsimane')
    reported <- output %>% filter(hypothesis_id == id)
    stopifnot(nrow(primary) == 1L,
              sign(primary$m_diff) == sign(reported$effect_z),
              abs(primary$m_diff - reported$effect_z) < 0.03)
}
stopifnot(output %>% filter(hypothesis_id == '05_curve_straight') %>%
              pull(d_pooled) < 0)
stopifnot(identical(output$hypothesis_id[output$equivalent],
                    c('01_square', '09_blue', '10_mud_colour')),
          all(output$n_participants == 90L),
          all(output$n_boot_valid == 5000L))
cat('Tsimane reporting integration checks passed.\n')
