#' Test down- minus up-river differences for all 15 universality candidates.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#' Outputs:
#'   - results/07_global_integration/tsimane_river_differences.csv

source('analysis/util/setup.R')

N_BOOT <- 10000
SEED <- 20260707
RES_PATH <- 'results/07_global_integration/tsimane_river_differences.csv'

# Candidate definitions: evaluate 02_tsimane_river_universality.R up to,
# but not including, its plotting and output section.
definition_lines <- readLines(
    'analysis/07_global_integration/02_tsimane_river_universality.R'
)
stop_at <- grep('^# SUMMARIES AND PLOTS', definition_lines)
stopifnot(length(stop_at) == 1)
eval(parse(text = definition_lines[seq_len(stop_at - 2)]))
stopifnot(length(claims) == 15)

ci95 <- function(x) unname(quantile(x, c(0.025, 0.975), na.rm = TRUE))
p_two <- function(x) {
    x <- x[is.finite(x)]
    min(1, 2 * (1 + min(sum(x <= 0), sum(x >= 0))) / (1 + length(x)))
}
p_dir <- function(x) {
    x <- x[is.finite(x)]
    (1 + sum(x <= 0)) / (1 + length(x))
}

river_difference <- function(claim, index) {
    contrasts <- claim$data %>%
        filter(category %in% c(claim$c1, claim$c2), !is.na(answer)) %>%
        group_by(down_up_river, participant_id, category) %>%
        summarise(m = mean(answer), .groups = 'drop') %>%
        pivot_wider(names_from = category, values_from = m) %>%
        filter(!is.na(.data[[claim$c1]]), !is.na(.data[[claim$c2]])) %>%
        mutate(diff = .data[[claim$c1]] - .data[[claim$c2]])
    down <- contrasts$diff[contrasts$down_up_river == 'Down River']
    up <- contrasts$diff[contrasts$down_up_river == 'Up River']
    set.seed(SEED + index)
    boot_down <- replicate(N_BOOT, mean(sample(down, length(down), replace = TRUE)))
    boot_up <- replicate(N_BOOT, mean(sample(up, length(up), replace = TRUE)))
    boot_diff <- boot_down - boot_up
    meta <- get_hypothesis_metadata(claim$hypothesis_id)
    tibble(
        hypothesis_id = claim$hypothesis_id,
        no = meta$no,
        candidate = meta$candidate,
        n_down = length(down),
        n_up = length(up),
        down_contrast = mean(down),
        down_ci_lower = ci95(boot_down)[1],
        down_ci_upper = ci95(boot_down)[2],
        down_p_directional = p_dir(boot_down),
        up_contrast = mean(up),
        up_ci_lower = ci95(boot_up)[1],
        up_ci_upper = ci95(boot_up)[2],
        up_p_directional = p_dir(boot_up),
        difference = mean(down) - mean(up),
        diff_ci_lower = ci95(boot_diff)[1],
        diff_ci_upper = ci95(boot_diff)[2],
        diff_p_two_sided = p_two(boot_diff)
    )
}

results <- imap_dfr(claims, river_difference) %>%
    mutate(diff_q = p.adjust(diff_p_two_sided, method = 'BH')) %>%
    arrange(no)

save_table(results, RES_PATH)

########################################################
# EXTENDED DATA FIG. 9
########################################################
fmt3 <- function(p) ifelse(p < 0.001, '< 0.001', sprintf('= %.3f', p))

plot_df <- results %>%
    mutate(label = sprintf('H%d %s', no, candidate),
           label = factor(label, levels = rev(label)))

group_df <- bind_rows(
    plot_df %>% transmute(label, river = 'Down River', est = down_contrast,
                          lo = down_ci_lower, hi = down_ci_upper),
    plot_df %>% transmute(label, river = 'Up River', est = up_contrast,
                          lo = up_ci_lower, hi = up_ci_upper)
)

panel_a <- ggplot(group_df, aes(est, label, colour = river)) +
    geom_vline(xintercept = 0, linewidth = 0.25, colour = 'grey60') +
    geom_pointrange(aes(xmin = lo, xmax = hi), size = 0.15, linewidth = 0.4,
                    position = position_dodge(width = 0.6)) +
    scale_colour_manual(values = RIVER_COLOURS, name = NULL,
                        breaks = c('Down River', 'Up River'),
                        labels = c('Down-river', 'Up-river')) +
    labs(x = 'Rating contrast (1-4 scale)', y = NULL, title = 'a') +
    theme(legend.position = 'bottom')

panel_b <- ggplot(plot_df, aes(difference, label)) +
    geom_vline(xintercept = 0, linewidth = 0.25, colour = 'grey60') +
    geom_pointrange(aes(xmin = diff_ci_lower, xmax = diff_ci_upper,
                        colour = diff_p_two_sided < 0.05),
                    size = 0.15, linewidth = 0.4) +
    geom_text(aes(x = max(diff_ci_upper) + 0.05,
                  label = sprintf('P %s, q %s', fmt3(diff_p_two_sided),
                                  fmt3(diff_q))),
              hjust = 0, size = 1.9, family = 'Helvetica', colour = 'black') +
    scale_colour_manual(values = c(`TRUE` = 'black', `FALSE` = 'grey60'),
                        guide = 'none') +
    scale_x_continuous(breaks = c(-0.5, 0, 0.5),
                       expand = expansion(mult = c(0.05, 0.6))) +
    labs(x = 'Down-river minus up-river', y = NULL, title = 'b') +
    theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())

save_plot(
    '07_global_integration/tsimane_river_differences',
    plot = panel_a + panel_b + plot_layout(widths = c(1, 1)) &
        theme(plot.title = element_text(face = 'bold', hjust = 0),
              plot.title.position = 'plot'),
    size = 'full',
    height = 110,
    pdf = TRUE
)

print(results %>% select(no, candidate, n_down, n_up, down_contrast,
                         up_contrast, difference, diff_ci_lower,
                         diff_ci_upper, diff_p_two_sided, diff_q),
      width = Inf)
