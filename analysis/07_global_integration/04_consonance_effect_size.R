#' Derive reporting statistics for consonance effect sizes.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#'   - data/public/meta/national_indicators.csv
#'   - data/public/meta/region.csv
#'   - results/06_universality/11_consonance_society_results.csv
#' Outputs:
#'   - processed/07_global_integration/consonance_participant_contrasts.csv
#'   - results/07_global_integration/consonance_*.csv
#'   - source_data/Fig_5ainset.csv (Fig. 5a bars come from util/hypothesis.R)

source('analysis/util/setup.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
PREDICTORS_PATH <- 'data/public/meta/national_indicators.csv'
REGION_PATH <- 'data/public/meta/region.csv'
UNIVERSALITY_PATH <- file.path(
    'results/06_universality',
    '11_consonance_society_results.csv'
)
PROCESSED_DIR <- 'processed/07_global_integration'
RESULTS_DIR <- 'results/07_global_integration'
N_BOOT <- 10000
SEED <- 20260707

tol <- 0.25
consonance_interval <- c(3, 4, 5, 7, 8, 9, 12)
dissonance_interval <- c(1, 2, 6, 10, 11, 13)


########################################################
# EFFECT SIZE HELPERS
########################################################
cohen_dz <- function(x) {
    x <- x[is.finite(x)]
    if (length(x) < 2 || sd(x) == 0) {
        return(NA_real_)
    }
    mean(x) / sd(x)
}

ci95 <- function(x) {
    quantile(x, probs = c(0.025, 0.975), na.rm = TRUE, names = FALSE)
}

boot_country_d <- function(diff, n_boot = N_BOOT) {
    replicate(n_boot, cohen_dz(sample(diff, length(diff), replace = TRUE)))
}

fmt_p <- function(p) {
    case_when(
        is.na(p) ~ NA_character_,
        p < 0.001 ~ '< 0.001',
        TRUE ~ sprintf('%.3f', p)
    )
}

########################################################
# DATA
########################################################
chord <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    filter(type == 'chord') %>%
    add_relation(
        'chord',
        x_col = 'stim1',
        y_col = 'stim2',
        out_col = 'interval'
    ) %>%
    mutate(category = case_when(
        sapply(
            interval,
            function(i) any(abs(i - consonance_interval) <= tol)
        ) ~ 'Consonance',
        sapply(
            interval,
            function(i) any(abs(i - dissonance_interval) <= tol)
        ) ~ 'Dissonance'
    )) %>%
    filter(!is.na(category), !is.na(z_answer))

participant_contrasts <- chord %>%
    group_by(iso2, participant_id, category) %>%
    summarise(mean_z = mean(z_answer, na.rm = TRUE), .groups = 'drop') %>%
    pivot_wider(names_from = category, values_from = mean_z) %>%
    filter(!is.na(Consonance), !is.na(Dissonance)) %>%
    mutate(diff = Consonance - Dissonance)

raw_universality <- read_csv(
    UNIVERSALITY_PATH,
    show_col_types = FALSE
) %>%
    transmute(
        iso2,
        raw_mean_diff = m_diff,
        raw_ci_lower = ci_lower,
        raw_ci_upper = ci_upper,
        raw_p_value = p_value
    )

predictors <- load_predictors(PREDICTORS_PATH)
regions <- load_region_meta(REGION_PATH) %>%
    select(iso2, country, region, region_colour)

set.seed(SEED)
country_effects <- participant_contrasts %>%
    group_by(iso2) %>%
    group_modify(\(.x, .y) {
        boot_d <- boot_country_d(.x$diff)
        d_ci <- ci95(boot_d)
        test <- t.test(.x$diff, mu = 0, alternative = 'greater')

        tibble(
            cohen_d = cohen_dz(.x$diff),
            ci_lower = d_ci[1],
            ci_upper = d_ci[2],
            mean_diff = mean(.x$diff),
            p_value = test$p.value,
            n_participants = nrow(.x)
        )
    }) %>%
    ungroup() %>%
    left_join(raw_universality, by = 'iso2') %>%
    left_join(regions, by = 'iso2') %>%
    left_join(
        predictors %>% select(iso2, all_of(UNIVERSALITY_PREDICTORS)),
        by = 'iso2'
    )

predictor_correlations <- country_effects %>%
    filter(iso2 != 'Tsimane') %>%
    select(cohen_d, glo, hdi, urb, gdp, edu, web) %>%
    pivot_longer(cols = -cohen_d, names_to = 'predictor', values_to = 'value') %>%
    filter(!is.na(value), !is.na(cohen_d)) %>%
    group_by(predictor) %>%
    summarise(
        r = cor.test(cohen_d, value, method = 'pearson')$estimate[[1]],
        ci_lower = cor.test(cohen_d, value, method = 'pearson')$conf.int[[1]],
        ci_upper = cor.test(cohen_d, value, method = 'pearson')$conf.int[[2]],
        p_value = cor.test(cohen_d, value, method = 'pearson')$p.value,
        n = n(),
        .groups = 'drop'
    ) %>%
    mutate(
        predictor_label = coalesce(PREDICTOR_LABELS[predictor], predictor),
        p_text = fmt_p(p_value)
    )

raw_predictor_correlations <- country_effects %>%
    filter(iso2 != 'Tsimane') %>%
    select(raw_mean_diff, glo, hdi, urb, gdp, edu, web) %>%
    pivot_longer(
        cols = -raw_mean_diff,
        names_to = 'predictor',
        values_to = 'value'
    ) %>%
    filter(!is.na(value), !is.na(raw_mean_diff)) %>%
    group_by(predictor) %>%
    summarise(
        r = cor.test(raw_mean_diff, value, method = 'pearson')$estimate[[1]],
        ci_lower = cor.test(raw_mean_diff, value, method = 'pearson')$conf.int[[1]],
        ci_upper = cor.test(raw_mean_diff, value, method = 'pearson')$conf.int[[2]],
        p_value = cor.test(raw_mean_diff, value, method = 'pearson')$p.value,
        n = n(),
        .groups = 'drop'
    ) %>%
    mutate(
        predictor_label = coalesce(PREDICTOR_LABELS[predictor], predictor),
        p_text = fmt_p(p_value)
    )

# Fig. 5a inset source data: the contrast-vs-KOF Globalisation Index
# association (the bars are written by plot_comparison() in util/hypothesis.R).
save_source_data(
    country_effects %>%
        filter(iso2 != 'Tsimane', !is.na(glo), !is.na(raw_mean_diff)) %>%
        transmute(
            iso2, country, region, region_colour,
            contrast_z = raw_mean_diff,
            kof_globalisation_index = glo
        ) %>%
        bind_cols(
            raw_predictor_correlations %>%
                mutate(q_value = p.adjust(p_value, method = 'BH')) %>%
                filter(predictor == 'glo') %>%
                transmute(r, r_ci_lower = ci_lower, r_ci_upper = ci_upper,
                          df = n - 2, p_value, q_value)
        ),
    'Fig_5ainset'
)

region_effects <- country_effects %>%
    filter(iso2 != 'Tsimane', !is.na(region)) %>%
    group_by(region) %>%
    summarise(
        mean_cohen_d = mean(cohen_d, na.rm = TRUE),
        ci_lower = mean_cohen_d - ci(cohen_d),
        ci_upper = mean_cohen_d + ci(cohen_d),
        p_value = t.test(cohen_d, mu = 0, alternative = 'greater')$p.value,
        n_countries = n(),
        .groups = 'drop'
    ) %>%
    arrange(desc(mean_cohen_d))

online_summary <- country_effects %>%
    filter(iso2 != 'Tsimane') %>%
    summarise(
        n_online = n(),
        n_positive = sum(cohen_d > 0, na.rm = TRUE),
        n_significant_positive = sum(cohen_d > 0 & p_value < 0.05, na.rm = TRUE),
        n_p001 = sum(cohen_d > 0 & p_value < 0.001, na.rm = TRUE),
        non_positive = paste(iso2[cohen_d <= 0], collapse = '; '),
        nonsignificant_positive = paste(
            iso2[cohen_d > 0 & p_value >= 0.05],
            collapse = '; '
        )
    )

########################################################
# REPORTING SUMMARIES
########################################################
south_asia_vs_tsimane <- {
    tsimane_boot <- participant_contrasts %>%
        filter(iso2 == 'Tsimane') %>%
        pull(diff) %>%
        boot_country_d()

    south_asia_boot <- map_dfr(c('IN', 'PK'), function(country_id) {
        country_boot <- participant_contrasts %>%
            filter(iso2 == country_id) %>%
            pull(diff) %>%
            boot_country_d()

        tibble(
            iso2 = country_id,
            p_less_than_tsimane =
                (1 + sum(country_boot >= tsimane_boot)) /
                (1 + length(country_boot)),
            mean_difference_vs_tsimane = mean(
                country_boot - tsimane_boot,
                na.rm = TRUE
            )
        )
    })

    south_asia_boot %>%
        left_join(
            country_effects %>%
                select(iso2, country, cohen_d, ci_lower, ci_upper, p_value),
            by = 'iso2'
        )
}

# River-group consonance contrasts use the original 1-4 ratings (Tsimane
# participants rated on a four-point scale), averaged within participant
# and category. Participants are resampled within each river group.
tsimane_raw_contrasts <- chord %>%
    filter(iso2 == 'Tsimane') %>%
    group_by(participant_id, river_group, category) %>%
    summarise(m = mean(answer, na.rm = TRUE), .groups = 'drop') %>%
    pivot_wider(names_from = category, values_from = m) %>%
    filter(!is.na(Consonance), !is.na(Dissonance)) %>%
    mutate(
        diff = Consonance - Dissonance,
        down_up_river = river_group
    )

set.seed(SEED + 1)
river_boot <- tsimane_raw_contrasts %>%
    group_by(down_up_river) %>%
    group_map(\(.x, .y) {
        list(
            group = .y$down_up_river,
            diff = .x$diff,
            boot_mean = replicate(
                N_BOOT,
                mean(sample(.x$diff, nrow(.x), replace = TRUE))
            ),
            boot_d = boot_country_d(.x$diff)
        )
    })
names(river_boot) <- map_chr(river_boot, 'group')

tsimane_river_effects <- map_dfr(river_boot, function(g) {
    mean_ci <- ci95(g$boot_mean)
    d_ci <- ci95(g$boot_d)
    tibble(
        comparison = g$group,
        n_participants = length(g$diff),
        raw_contrast = mean(g$diff),
        raw_ci_lower = mean_ci[1],
        raw_ci_upper = mean_ci[2],
        p_directional = (1 + sum(g$boot_mean <= 0, na.rm = TRUE)) /
            (1 + sum(is.finite(g$boot_mean))),
        p_two_sided = NA_real_,
        cohen_d = cohen_dz(g$diff),
        cohen_d_lower = d_ci[1],
        cohen_d_upper = d_ci[2]
    )
})

# Direct test of the group difference (down minus up river).
boot_diff <- river_boot[['Down River']]$boot_mean -
    river_boot[['Up River']]$boot_mean
diff_ci <- ci95(boot_diff)
n_valid <- sum(is.finite(boot_diff))
tsimane_river_effects <- bind_rows(
    tsimane_river_effects,
    tibble(
        comparison = 'Down minus Up River',
        n_participants = nrow(tsimane_raw_contrasts),
        raw_contrast = mean(river_boot[['Down River']]$diff) -
            mean(river_boot[['Up River']]$diff),
        raw_ci_lower = diff_ci[1],
        raw_ci_upper = diff_ci[2],
        p_directional = (1 + sum(boot_diff <= 0, na.rm = TRUE)) /
            (1 + n_valid),
        p_two_sided = min(
            1,
            2 * (1 + min(sum(boot_diff <= 0), sum(boot_diff >= 0))) /
                (1 + n_valid)
        ),
        cohen_d = NA_real_,
        cohen_d_lower = NA_real_,
        cohen_d_upper = NA_real_
    )
)

########################################################
# OUTPUTS
########################################################
save_table(
    participant_contrasts,
    file.path(PROCESSED_DIR, 'consonance_participant_contrasts.csv')
)
save_table(
    country_effects,
    file.path(RESULTS_DIR, 'consonance_country_effect_sizes.csv')
)
save_table(
    predictor_correlations,
    file.path(RESULTS_DIR, 'consonance_predictor_correlations.csv')
)
save_table(
    raw_predictor_correlations,
    file.path(RESULTS_DIR, 'consonance_raw_predictor_correlations.csv')
)
save_table(
    region_effects,
    file.path(RESULTS_DIR, 'consonance_region_effect_sizes.csv')
)
save_table(
    online_summary,
    file.path(RESULTS_DIR, 'consonance_online_summary.csv')
)
save_table(
    south_asia_vs_tsimane,
    file.path(RESULTS_DIR, 'consonance_south_asia_vs_tsimane.csv')
)
save_table(
    tsimane_river_effects,
    file.path(RESULTS_DIR, 'consonance_tsimane_river_effect_sizes.csv')
)

print(online_summary)
print(
    country_effects %>%
        filter(iso2 %in% c('Tsimane', 'US', 'JP', 'IN', 'PK')) %>%
        select(
            iso2,
            country,
            cohen_d,
            ci_lower,
            ci_upper,
            p_value,
            n_participants
        )
)
print(
    predictor_correlations %>%
        filter(predictor %in% c('glo', 'hdi', 'urb')) %>%
        select(predictor, r, ci_lower, ci_upper, p_value, n)
)
print(
    raw_predictor_correlations %>%
        filter(predictor %in% c('glo', 'hdi', 'urb')) %>%
        select(predictor, r, ci_lower, ci_upper, p_value, n)
)
print(region_effects)
print(south_asia_vs_tsimane)
print(tsimane_river_effects)
