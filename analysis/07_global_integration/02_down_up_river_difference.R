#' Compare Tsimane global-integration scores by river location.
#'
#' River groups come from the river_group column. The figure shows the
#' overall score distribution and group means with a two-sided Welch t-test.
#'
#' Inputs:
#'   - data/public/tsimane/registration_gi_cleaned.csv
#'
#' Outputs:
#'   - results/07_global_integration/gi_up_down_river.csv
#'   - figures/07_global_integration/gi_up_down_river.png
#'   - source_data/ED_Fig_2e.csv (per-participant scores for the histogram)
#'   - source_data/ED_Fig_2f.csv (river-group means with 95% CI)

source('analysis/util/setup.R')


########################################################
# DATA
########################################################
gi_scores <- read_csv(
    'data/public/tsimane/registration_gi_cleaned.csv',
    show_col_types = FALSE
) %>%
    mutate(
        down_up_river = factor(
            river_group,
            levels = c('Down River', 'Up River')
        )
    )


########################################################
# RIVER COMPARISON
########################################################
gi_agg <- gi_scores %>%
    group_by(down_up_river) %>%
    summarise(
        mean_ci(global_integration),
        n_participants = n(),
        .groups = 'drop'
    )

down_scores <- gi_scores %>%
    filter(down_up_river == 'Down River') %>%
    pull(global_integration)
up_scores <- gi_scores %>%
    filter(down_up_river == 'Up River') %>%
    pull(global_integration)

river_test <- t.test(
    down_scores,
    up_scores,
    alternative = 'two.sided'
)

format_p <- function(p) {
    case_when(
        p < 0.001 ~ 'P < 0.001',
        p < 0.05 ~ sprintf('P = %.3f', p),
        TRUE ~ 'n.s.'
    )
}

test_results <- tibble(
    comparison = 'Down River - Up River',
    mean_difference = mean(down_scores, na.rm = TRUE) -
        mean(up_scores, na.rm = TRUE),
    t = unname(river_test$statistic),
    df = unname(river_test$parameter),
    p_value = river_test$p.value,
    n_down_river = sum(is.finite(down_scores)),
    n_up_river = sum(is.finite(up_scores))
)

save_table(
    test_results,
    'results/07_global_integration/gi_up_down_river.csv'
)


########################################################
# FIGURE
########################################################
p_distribution <- ggplot(gi_scores, aes(x = global_integration)) +
    geom_histogram(binwidth = 0.05, fill = 'grey80') +
    geom_vline(
        xintercept = median(gi_scores$global_integration, na.rm = TRUE),
        colour = 'black',
        linetype = 'dashed',
        linewidth = 0.5
    ) +
    labs(x = 'Global integration score', y = 'Count')

annotation_y <- max(gi_agg$upper_ci) + 0.04

p_agg <- ggplot(
    gi_agg,
    aes(x = down_up_river, y = m, fill = down_up_river)
) +
    geom_col(width = 0.8) +
    geom_errorbar(
        aes(ymin = lower_ci, ymax = upper_ci),
        width = 0.3
    ) +
    annotate(
        'segment',
        x = 1,
        xend = 2,
        y = annotation_y,
        yend = annotation_y,
        linewidth = 0.25
    ) +
    annotate(
        'text',
        x = 1.5,
        y = annotation_y,
        label = format_p(river_test$p.value),
        size = 2.1,
        vjust = -0.5,
        family = 'Helvetica'
    ) +
    scale_fill_manual(values = RIVER_COLOURS, guide = 'none') +
    scale_x_discrete(labels = c('Down River' = 'Down-river', 'Up River' = 'Up-river')) +
    scale_y_continuous(
        expand = expansion(mult = c(0.05, 0.18))
    ) +
    labs(x = NULL, y = 'Global integration score')

p <- p_distribution + p_agg
save_source_data(
    gi_scores %>% select(participant_id = ID_clean, down_up_river, global_integration),
    'ED_Fig_2e'
)
save_source_data(gi_agg, 'ED_Fig_2f')

save_plot(
    '07_global_integration/gi_up_down_river',
    plot = p,
    size = 'custom',
    width = 80,
    height = 50
)
