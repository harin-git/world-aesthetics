#' Summarise prescreens and repeat-trial consistency.
#'
#' Repeat-trial consistency is the mean absolute difference (MAD) between an
#' item's first and repeated rating. Online data use a seven-point scale and
#' Tsimane data use a four-point scale, so each is compared with its own chance
#' baseline. Tsimane sound and T-shirt checks are summarised separately.
#'
#' Inputs:
#'   - data/public/participant/online_tsimane_participants.csv
#'   - data/public/participant/participant_consistency.csv
#'   - data/public/participant/tsimane_sound_tshirt.csv
#'
#' Outputs:
#'   - figures/01_data_processing/repeat_trial_consistency.png
#'   - figures/01_data_processing/prescreen_accuracy.png (Ishihara colour-vision accuracy only)
#'   - figures/01_data_processing/baby_tshirts.png
#'   - source_data/ED_Fig_2c.csv (Tsimane laughter vs crying means)
#'   - source_data/ED_Fig_2d.csv (Tsimane T-shirt means)

source('analysis/util/setup.R')


########################################################
# LOAD DATA
########################################################
participants <- read_csv(
    'data/public/participant/online_tsimane_participants.csv',
    show_col_types = FALSE
)
consistency <- read_csv(
    'data/public/participant/participant_consistency.csv',
    show_col_types = FALSE
)
tsimane_sounds_tshirt <- read_csv(
    'data/public/participant/tsimane_sound_tshirt.csv',
    show_col_types = FALSE
)


########################################################
# REPEAT TRIAL CONSISTENCY
########################################################
# Chance baseline: if first and repeat ratings are independent Uniform{1,...,k},
# E[|X - Y|] = (k^2 - 1)/(3k). Lower MAD than this is more consistent than chance.
chance_mad <- function(k) {
    (k^2 - 1) / (3 * k)
}

consistency <- consistency %>%
    mutate(
        group = if_else(
            iso2 == 'Tsimane',
            'Tsimane (4-point)',
            'Online (7-point)'
        ),
        group = factor(
            group,
            levels = c('Online (7-point)', 'Tsimane (4-point)')
        ),
        n_scale = if_else(iso2 == 'Tsimane', 4L, 7L),
        chance = chance_mad(n_scale)
    )

agg_population <- consistency %>%
    group_by(group, iso2, chance) %>%
    summarise(mean_ci(mean_MAD), .groups = 'drop')

chance_lines <- consistency %>%
    distinct(group, chance)

panel_plot <- function(data, panel, x_var) {
    ggplot(
        data %>% filter(group == panel),
        aes(x = .data[[x_var]], y = m)
    ) +
        geom_hline(
            data = chance_lines %>% filter(group == panel),
            aes(yintercept = chance),
            linetype = 'dashed',
            colour = 'grey50'
        ) +
        geom_point() +
        geom_errorbar(
            aes(ymin = lower_ci, ymax = upper_ci),
            width = 0.2
        ) +
        labs(x = NULL, y = 'Mean absolute difference') +
        theme(
            axis.text.x = element_text(
                angle = 90,
                hjust = 1,
                vjust = 0.5
            )
        )
}

n_online <- n_distinct(
    agg_population$iso2[
        agg_population$group == 'Online (7-point)'
    ]
)

p_online_c <- panel_plot(
    agg_population,
    'Online (7-point)',
    'iso2'
) +
    labs(tag = 'a', title = 'Online\n(7-point)')
p_tsimane_c <- panel_plot(agg_population, 'Tsimane (4-point)', 'iso2') +
    labs(y = NULL, title = 'Tsimane\n(4-point)')

agg_modality <- consistency %>%
    mutate(type = factor(type, levels = MODALITIES)) %>%
    group_by(group, type, chance) %>%
    summarise(mean_ci(mean_MAD), .groups = 'drop')

p_online_m <- panel_plot(
    agg_modality,
    'Online (7-point)',
    'type'
) +
    labs(tag = 'b')
p_tsimane_m <- panel_plot(
    agg_modality,
    'Tsimane (4-point)',
    'type'
) +
    labs(y = NULL)

p_consistency <-
    ((p_online_c | p_tsimane_c) +
        plot_layout(widths = c(n_online, 5))) /
    ((p_online_m | p_tsimane_m) +
        plot_layout(widths = c(n_online, 5))) +
        plot_layout(heights = c(1.3, 1))

save_plot(
    '01_data_processing/repeat_trial_consistency',
    plot = p_consistency,
    size = 'full',
    height = 100
)


# Is each population x modality more consistent than chance? One-sided
# one-sample t-tests of participant MAD against the scale's chance MAD,
# BH-adjusted across all population x modality tests.
consistency_tests <- consistency %>%
    filter(is.finite(mean_MAD)) %>%
    group_by(group, iso2, type, chance) %>%
    summarise(
        n_participants = n(),
        mean_mad = mean(mean_MAD),
        t = unname(t.test(mean_MAD, mu = first(chance), alternative = 'less')$statistic),
        df = n() - 1L,
        p = t.test(mean_MAD, mu = first(chance), alternative = 'less')$p.value,
        .groups = 'drop'
    ) %>%
    mutate(q = p.adjust(p, method = 'BH'))
dir.create('results/01_data_processing', showWarnings = FALSE, recursive = TRUE)
save_table(consistency_tests,
           'results/01_data_processing/repeat_trial_consistency_tests.csv')
consistency_tests %>%
    mutate(is_ts_melody = iso2 == 'Tsimane' & type == 'melody') %>%
    group_by(is_ts_melody) %>%
    summarise(n_tests = n(), max_p = max(p), max_q = max(q), min_t = max(t),
              .groups = 'drop') %>%
    print()
print(consistency_tests %>% filter(iso2 == 'Tsimane'))


########################################################
# PRESCREEN TRIALS
########################################################
# Colour-vision (Ishihara) accuracy only. The headphone check is a pass/fail
# screen (four of six correct) applied before the chord and melody sessions,
# so it is not reported as an accuracy figure.
colour_prescreen <- participants %>%
    filter(iso2 != 'Tsimane', !is.na(colour_prescreen)) %>%
    group_by(iso2) %>%
    summarise(mean_ci(colour_prescreen), .groups = 'drop')

p_prescreen <- ggplot(
    colour_prescreen,
    aes(x = iso2, y = m)
) +
    geom_errorbar(
        aes(ymin = lower_ci, ymax = upper_ci),
        width = 0.25,
        colour = ggthemes::calc_pal()(1)
    ) +
    geom_point(size = 1.2, colour = ggthemes::calc_pal()(1)) +
    coord_cartesian(ylim = c(0, 1)) +
    labs(x = NULL, y = 'Proportion correct') +
    theme(
        axis.text.x = element_text(
            angle = 90,
            hjust = 1,
            vjust = 0.5
        )
    )

save_plot(
    '01_data_processing/prescreen_accuracy',
    plot = p_prescreen,
    size = 'full',
    height = 70
)


########################################################
# BABY SOUNDS & TSHIRTS (Tsimane)
########################################################
baby_laugh_cry <- tsimane_sounds_tshirt %>%
    filter(stim_type == 'baby_trials') %>%
    mutate(
        laugh_cry = if_else(
            substr(stim, 1, 3) == 'CRY',
            'Negative',
            'Positive'
        )
    )

agg_baby_laugh_cry <- baby_laugh_cry %>%
    group_by(participant_id, laugh_cry) %>%
    summarise(par_m = mean(answer))

group_agg_baby_laugh_cry <- agg_baby_laugh_cry %>%
    group_by(laugh_cry) %>%
    summarise(mean_ci(par_m), .groups = 'drop')

# Paired test of laughter over crying, with Cohen's d_z and its 95% interval
# from a participant bootstrap (10,000 draws).
laugh_cry_diff <- agg_baby_laugh_cry %>%
    ungroup() %>%
    pivot_wider(names_from = laugh_cry, values_from = par_m) %>%
    filter(!is.na(Positive), !is.na(Negative)) %>%
    mutate(diff = Positive - Negative) %>%
    pull(diff)
laugh_cry_t <- t.test(laugh_cry_diff, mu = 0)
set.seed(20260707)
laugh_cry_boot <- replicate(10000, {
    s <- sample(laugh_cry_diff, replace = TRUE)
    mean(s) / sd(s)
})
save_table(
    tibble(
        n_participants = length(laugh_cry_diff),
        mean_diff = mean(laugh_cry_diff),
        t = unname(laugh_cry_t$statistic),
        df = unname(laugh_cry_t$parameter),
        p_two_sided = laugh_cry_t$p.value,
        cohen_dz = mean(laugh_cry_diff) / sd(laugh_cry_diff),
        dz_ci_lower = unname(quantile(laugh_cry_boot, 0.025)),
        dz_ci_upper = unname(quantile(laugh_cry_boot, 0.975))
    ),
    'results/01_data_processing/tsimane_laugh_cry_test.csv'
)

# plot baby laughs and cries
p_baby <- group_agg_baby_laugh_cry %>%
    ggplot(aes(x = laugh_cry, y = m)) +
    geom_col(fill = c('Negative' = COLOUR_PALETTE[1], 'Positive' = COLOUR_PALETTE[2]), width = 0.8) +
    geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.2) +
    labs(x = NULL, y = 'Mean rating (4-point)', fill = NULL) +
    theme(legend.position = 'none')

save_source_data(group_agg_baby_laugh_cry, 'ED_Fig_2c')

save_plot(
    '01_data_processing/baby_laugh_cry',
    plot = p_baby,
    size = 'custom',
    width = 30,
    height = 45
)

# plot tshirts
tshirts <- tsimane_sounds_tshirt %>%
    filter(stim_type == 'tshirt')

agg_tshirts <- tshirts %>%
    group_by(stim) %>%
    summarise(mean_ci(answer))

# One-way repeated-measures ANOVA across the five T-shirts (participants who
# rated all five), with Greenhouse-Geisser correction and generalised eta^2.
tshirt_wide <- tshirts %>%
    group_by(participant_id, stim) %>%
    summarise(answer = mean(answer), .groups = 'drop') %>%
    group_by(participant_id) %>%
    filter(n() == 5) %>%
    ungroup()
tshirt_aov <- rstatix::anova_test(
    tshirt_wide,
    dv = answer, wid = participant_id, within = stim,
    effect.size = 'ges'
)
tshirt_gg <- rstatix::get_anova_table(tshirt_aov, correction = 'GG')
save_table(
    tibble(
        n_participants = n_distinct(tshirt_wide$participant_id),
        df1 = tshirt_aov$ANOVA$DFn,
        df2 = tshirt_aov$ANOVA$DFd,
        F = tshirt_aov$ANOVA$F,
        p = tshirt_aov$ANOVA$p,
        ges = tshirt_aov$ANOVA$ges,
        mauchly_p = tshirt_aov$`Mauchly's Test for Sphericity`$p,
        gg_epsilon = tshirt_aov$`Sphericity Corrections`$GGe,
        gg_df1 = tshirt_gg$DFn,
        gg_df2 = tshirt_gg$DFd,
        gg_p = tshirt_gg$p
    ),
    'results/01_data_processing/tsimane_tshirt_anova.csv'
)

p_tshirts <- agg_tshirts %>%
    ggplot(aes(x = stim, y = m)) +
    geom_col(fill = 'grey80') +
    geom_errorbar(aes(ymin = lower_ci, ymax = upper_ci), width = 0.2) +
    labs(x = NULL, y = 'Mean rating (4-point)', fill = NULL)

save_source_data(agg_tshirts, 'ED_Fig_2d')

save_plot(
    '01_data_processing/tshirts',
    plot = p_tshirts,
    size = 'custom',
    width = 50,
    height = 45
)
