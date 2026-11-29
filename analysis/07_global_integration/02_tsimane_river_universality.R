#' Test universality candidates within Tsimane river groups.
#'
#' Inputs:
#'   - data/public/ratings/online_tsimane_ratings.csv
#'   - results/07_global_integration/tsimane_river_differences.csv
#'     (down-minus-up test from 06_tsimane_river_differences.R, shown under
#'     each panel title of the Extended Data figure)
#' Outputs:
#'   - figures/07_global_integration/tsimane_consonance_{down,up}_river.png
#'   - figures/07_global_integration/tsimane_river_universality.png
#'   - results/07_global_integration/tsimane_river_universality.csv
#'   - source_data/Fig_5b.csv, source_data/Fig_5c.csv (consonance panels)
#'   - source_data/ED_Fig_9.csv (all 15 candidates, with subtitle statistics)

source('analysis/util/setup.R')
source('analysis/06_universality/_regions.R')

DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
RES_DIR <- 'results/07_global_integration'
dir.create(RES_DIR, recursive = TRUE, showWarnings = FALSE)

shape_r <- UNIVERSALITY_REGIONS$shape
curve_r <- UNIVERSALITY_REGIONS$curvature
colour_r <- UNIVERSALITY_REGIONS$colour
chord_r <- UNIVERSALITY_REGIONS$chord
melody_r <- UNIVERSALITY_REGIONS$melody

straight_threshold <- max(abs(curve_r$straight))
shape_threshold <- curve_r$shape_threshold
tol <- chord_r$interval_tolerance


########################################################
# DATA HELPERS
########################################################
add_river <- function(df) {
    df %>%
        filter(iso2 == 'Tsimane') %>%
        mutate(down_up_river = river_group)
}

########################################################
# DATA
########################################################
raw <- load_experiment_data(DATA_PATH, exclude_failed = TRUE) %>%
    add_river() %>%
    filter(!is.na(answer))

shape <- raw %>%
    filter(type == 'shape') %>%
    add_relation('shape', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'log_ratio') %>%
    mutate(abs_log_ratio = abs(log_ratio))

curve <- raw %>%
    filter(type == 'curvature') %>%
    add_relation('curvature', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'cp_diff')

colour <- raw %>%
    filter(type == 'colour') %>%
    add_relation('colour', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'hue_dist')

melody <- raw %>%
    filter(type == 'melody') %>%
    add_relation('melody', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'interval')

chord <- raw %>%
    filter(type == 'chord') %>%
    add_relation('chord', x_col = 'stim1', y_col = 'stim2',
                 out_col = 'interval')


attach_neighbour_category <- function(df, coord_col, target_r, tol,
                                     target_label) {
    windows <- make_windows(target_r = target_r, tol = tol)
    classify_trials(df, coord_col = coord_col, windows = windows) %>%
        mutate(category = if_else(category == 'target', target_label, 'Flank'))
}


near_interval <- function(x, targets, tolerance) {
    vapply(x, function(i) any(abs(i - targets) <= tolerance), logical(1))
}


########################################################
# HYPOTHESIS DEFINITIONS
########################################################
claims <- list(
    list(
        hypothesis_id = '01_square',
        c1 = 'Square', c2 = 'Flank',
        data = attach_neighbour_category(
            shape, 'log_ratio',
            shape_r$square_target, shape_r$square_tolerance, 'Square'
        )
    ),
    list(
        hypothesis_id = '02_golden_ratio',
        c1 = 'Golden ratio', c2 = 'Flank',
        data = attach_neighbour_category(
            shape, 'abs_log_ratio',
            shape_r$golden_target, shape_r$golden_tolerance, 'Golden ratio'
        )
    ),
    list(
        hypothesis_id = '03_landscape_portrait',
        c1 = 'Wide', c2 = 'Long',
        data = shape %>%
            mutate(category = case_when(
                stim1 > stim2 ~ 'Wide',
                stim1 < stim2 ~ 'Long'
            ))
    ),
    list(
        hypothesis_id = '04_large_small',
        c1 = 'Large', c2 = 'Small',
        data = shape %>%
            mutate(category = case_when(
                (stim1 + stim2) > shape_r$size_split ~ 'Large',
                (stim1 + stim2) < shape_r$size_split ~ 'Small'
            ))
    ),
    list(
        hypothesis_id = '05_curve_straight',
        c1 = 'Curve', c2 = 'Straight',
        data = curve %>%
            mutate(category = if_else(
                abs(stim1) < straight_threshold & abs(stim2) < straight_threshold,
                'Straight', 'Curve'
            ))
    ),
    list(
        hypothesis_id = '06_s_curve',
        c1 = 'S-shape', c2 = 'No S-shape',
        data = curve %>%
            mutate(category = case_when(
                stim1 >  shape_threshold & stim2 < -shape_threshold ~ 'S-shape',
                stim1 < -shape_threshold & stim2 >  shape_threshold ~ 'S-shape',
                TRUE ~ 'No S-shape'
            ))
    ),
    list(
        hypothesis_id = '07_c_curve',
        c1 = 'C-shape', c2 = 'No C-shape',
        data = curve %>%
            mutate(category = case_when(
                stim1 < -shape_threshold & stim2 < -shape_threshold ~ 'C-shape',
                stim1 >  shape_threshold & stim2 >  shape_threshold ~ 'C-shape',
                TRUE ~ 'No C-shape'
            ))
    ),
    list(
        hypothesis_id = '08_colour_contrast',
        c1 = 'Less', c2 = 'More',
        data = colour %>%
            mutate(category = if_else(
                hue_dist <= colour_r$contrast_split, 'Less', 'More'
            ))
    ),
    list(
        hypothesis_id = '09_blue',
        c1 = 'Blue', c2 = 'Not Blue',
        data = colour %>%
            mutate(category = case_when(
                stim1 > colour_r$blue[1] & stim1 < colour_r$blue[2] ~ 'Blue',
                stim2 > colour_r$blue[1] & stim2 < colour_r$blue[2] ~ 'Blue',
                TRUE ~ 'Not Blue'
            ))
    ),
    list(
        hypothesis_id = '10_mud_colour',
        c1 = 'Not Mud colour', c2 = 'Mud colour',
        data = colour %>%
            mutate(category = case_when(
                stim1 > colour_r$mud[1] &
                    stim1 < colour_r$mud[2] ~ 'Mud colour',
                stim2 > colour_r$mud[1] &
                    stim2 < colour_r$mud[2] ~ 'Mud colour',
                TRUE ~ 'Not Mud colour'
            ))
    ),
    list(
        hypothesis_id = '11_consonance',
        c1 = 'Consonance', c2 = 'Dissonance',
        data = chord %>%
            mutate(category = case_when(
                near_interval(interval, chord_r$consonant, tol) ~ 'Consonance',
                near_interval(interval, chord_r$dissonant, tol) ~ 'Dissonance'
            ))
    ),
    list(
        hypothesis_id = '12_equal_temperament',
        c1 = '12-Tone', c2 = 'Non 12-Tone',
        data = chord %>%
            mutate(category = case_when(
                near_interval(interval, chord_r$equal_temperament, tol) ~
                    '12-Tone',
                TRUE ~ 'Non 12-Tone'
            ))
    ),
    list(
        hypothesis_id = '13_small_intervals',
        c1 = 'small', c2 = 'large',
        data = melody %>%
            mutate(category = case_when(
                abs(interval) > melody_r$minimum_interval &
                    abs(interval) <= melody_r$small_interval_max ~ 'small',
                abs(interval) > melody_r$small_interval_max ~ 'large'
            ))
    ),
    list(
        hypothesis_id = '14_high_low_melody',
        c1 = 'high', c2 = 'low',
        data = melody %>%
            mutate(category = case_when(
                stim1 >= melody_r$pitch_split &
                    stim2 >= melody_r$pitch_split ~ 'high',
                stim1 <= melody_r$pitch_split &
                    stim2 <= melody_r$pitch_split ~ 'low'
            ))
    ),
    list(
        hypothesis_id = '15_ascending_descending',
        c1 = 'ascending', c2 = 'descending',
        data = melody %>%
            mutate(category = case_when(
                interval > 0 ~ 'ascending',
                interval < 0 ~ 'descending'
            ))
    )
)


########################################################
# SUMMARIES AND PLOTS
########################################################
summarise_claim <- function(claim) {
    meta <- get_hypothesis_metadata(claim$hypothesis_id)
    c1 <- claim$c1
    c2 <- claim$c2

    participant_means <- claim$data %>%
        filter(category %in% c(c1, c2), !is.na(answer)) %>%
        group_by(down_up_river, participant_id, category) %>%
        summarise(m = mean(answer, na.rm = TRUE), .groups = 'drop')

    paired_means <- participant_means %>%
        pivot_wider(names_from = category, values_from = m) %>%
        filter(!is.na(.data[[c1]]), !is.na(.data[[c2]]))

    plot_df <- paired_means %>%
        pivot_longer(
            cols = all_of(c(c1, c2)),
            names_to = 'category',
            values_to = 'm'
        ) %>%
        group_by(down_up_river, category) %>%
        summarise(
            mean_rating = mean(m, na.rm = TRUE),
            se = sd(m, na.rm = TRUE) / sqrt(n()),
            n = n(),
            ci_lower = mean_rating - qt(0.975, df = n() - 1) * se,
            ci_upper = mean_rating + qt(0.975, df = n() - 1) * se,
            .groups = 'drop'
        ) %>%
        mutate(
            category = factor(category, levels = c(c1, c2)),
            down_up_river = factor(down_up_river,
                                   levels = c('Down River', 'Up River')),
            # Sort key so bars group by river first, then by category. The
            # prefix is stripped when the axis is labelled.
            bar_x = sprintf('%d_%d_%s',
                            as.integer(down_up_river),
                            as.integer(category),
                            as.character(category)),
            hypothesis_id = claim$hypothesis_id,
            candidate = meta$candidate,
            panel_label = sprintf('H%d: %s', meta$no, meta$candidate),
            no = meta$no
        )

    tests <- paired_means %>%
        group_by(down_up_river) %>%
        summarise(
            n_participants = n(),
            mean_c1 = mean(.data[[c1]]),
            mean_c2 = mean(.data[[c2]]),
            mean_diff = mean(.data[[c1]] - .data[[c2]]),
            tt_ = list(tryCatch(
                t.test(.data[[c1]], .data[[c2]], paired = TRUE),
                error = function(e) NULL
            )),
            .groups = 'drop'
        ) %>%
        mutate(
            t = map_dbl(tt_, ~ if (is.null(.x)) NA_real_ else unname(.x$statistic)),
            df = map_dbl(tt_, ~ if (is.null(.x)) NA_real_ else unname(.x$parameter)),
            p_value = map_dbl(tt_, ~ if (is.null(.x)) NA_real_ else .x$p.value)
        ) %>%
        select(-tt_
        ) %>%
        mutate(
            hypothesis_id = claim$hypothesis_id,
            candidate = meta$candidate,
            no = meta$no,
            c1 = c1, c2 = c2,
            .before = 1
        )

    list(plot_df = plot_df, tests = tests)
}


format_p <- function(p) {
    case_when(
        is.na(p) ~ '',
        p < 0.001 ~ 'P < 0.001',
        p < 0.01 ~ 'P < 0.01',
        p < 0.05 ~ 'P < 0.05',
        TRUE ~ 'n.s.'
    )
}

#' Bracket + label position for one within-river category contrast.
p_annot_df <- function(plot_df, tests, x_col, y_max, pad = 0.15) {
    plot_df %>%
        left_join(
            tests %>% select(hypothesis_id, down_up_river, p_value),
            by = c('hypothesis_id', 'down_up_river')
        ) %>%
        arrange(.data[[x_col]]) %>%
        group_by(hypothesis_id, panel_label, down_up_river) %>%
        summarise(
            xmin = first(.data[[x_col]]),
            xmax = last(.data[[x_col]]),
            y = pmin(y_max, max(ci_upper, na.rm = TRUE) + pad),
            label = format_p(p_value[1]),
            .groups = 'drop'
        )
}


#' Fig. 5b,c label: exact P to three decimals when significant, else n.s.
format_p_exact <- function(p) {
    case_when(
        is.na(p) ~ '',
        p < 0.001 ~ 'P < 0.001',
        p < 0.05 ~ sprintf('P = %.3f', p),
        TRUE ~ 'n.s.'
    )
}

plot_consonance_river <- function(plot_df, tests) {
    annot <- p_annot_df(plot_df, tests, 'category', y_max = 2.85) %>%
        left_join(
            tests %>% select(hypothesis_id, down_up_river, p_value),
            by = c('hypothesis_id', 'down_up_river')
        ) %>%
        mutate(label = format_p_exact(p_value))
    river_title <- recode(
        unique(as.character(plot_df$down_up_river)),
        'Down River' = 'Down-river',
        'Up River' = 'Up-river'
    )
    ggplot(plot_df, aes(category, mean_rating, colour = category)) +
        geom_col(fill = 'white', linewidth = 0.6, width = 0.65) +
        geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                      width = 0.2, linewidth = 0.45) +
        geom_segment(
            data = annot,
            aes(x = xmin, xend = xmax, y = y, yend = y),
            linewidth = 0.25, inherit.aes = FALSE
        ) +
        geom_text(
            data = annot,
            aes(x = xmin, y = y, label = label),
            inherit.aes = FALSE, size = 2.1, vjust = -0.5,
            nudge_x = 0.5, colour = 'black', family = 'Helvetica'
        ) +
        geom_text(
            aes(y = 1.06, label = category),
            angle = 90, hjust = 0, size = 2.1,
            colour = 'black', family = 'Helvetica'
        ) +
        scale_colour_manual(values = CONSONANCE_COLOURS, guide = 'none') +
        scale_y_continuous(breaks = 1:3) +
        coord_cartesian(ylim = c(1, 3)) +
        labs(x = NULL, y = 'Liking (1-4)',
             title = river_title) +
        theme(axis.text.x = element_blank(),
              axis.ticks.x = element_blank())
}

strip_bar_prefix <- function(x) sub('^[0-9]_[0-9]_', '', x)

plot_si <- function(plot_df, tests) {
    annot <- p_annot_df(plot_df, tests, 'bar_x', y_max = 3.75)
    ggplot(plot_df, aes(bar_x, mean_rating, fill = down_up_river)) +
        geom_col(width = 0.75, colour = 'black', linewidth = 0.25) +
        geom_errorbar(aes(ymin = ci_lower, ymax = ci_upper),
                      width = 0.25, linewidth = 0.3) +
        geom_segment(
            data = annot,
            aes(x = xmin, xend = xmax, y = y, yend = y),
            linewidth = 0.25, inherit.aes = FALSE
        ) +
        geom_text(
            data = annot,
            aes(x = xmin, y = y, label = label),
            inherit.aes = FALSE, size = 1.9, vjust = -0.5,
            nudge_x = 0.5, colour = 'black', family = 'Helvetica'
        ) +
        facet_wrap(~ panel_label, scales = 'free_x', ncol = 4) +
        scale_x_discrete(labels = strip_bar_prefix) +
        scale_fill_manual(values = RIVER_COLOURS, name = NULL) +
        scale_y_continuous(breaks = 1:4) +
        coord_cartesian(ylim = c(1, 4)) +
        labs(x = NULL, y = 'Liking (1-4)') +
        theme(
            axis.text.x = element_text(angle = 30, hjust = 1),
            legend.position = 'bottom',
            panel.spacing = unit(1.5, 'mm'),
            strip.text = element_text(size = 6, lineheight = 1.05)
        )
}


########################################################
# OUTPUTS
########################################################
all_out <- map(claims, summarise_claim)
all_tests <- map_dfr(all_out, 'tests') %>% arrange(no, down_up_river)
panel_levels <- all_out %>%
    map_dfr('plot_df') %>%
    distinct(no, panel_label) %>%
    arrange(no) %>%
    pull(panel_label)

all_plot <- map_dfr(all_out, 'plot_df') %>%
    mutate(panel_label = factor(panel_label, levels = panel_levels))

print(all_tests)
save_table(all_tests, file.path(RES_DIR, 'tsimane_river_universality.csv'))

consonance_plot_df <- all_plot %>% filter(hypothesis_id == '11_consonance')

# Fig. 5b (down-river) and 5c (up-river) source data: bars, t intervals and
# the paired t-test printed on each panel.
walk2(c('Down River', 'Up River'), c('Fig_5b', 'Fig_5c'), function(river, name) {
    save_source_data(
        consonance_plot_df %>%
            filter(down_up_river == river) %>%
            select(hypothesis_id, candidate, down_up_river, category,
                   n, mean_rating, se, ci_lower, ci_upper) %>%
            left_join(
                all_tests %>% select(hypothesis_id, down_up_river, t, df, p_value),
                by = c('hypothesis_id', 'down_up_river')
            ) %>%
            mutate(p_label = format_p_exact(p_value)),
        name
    )
})

walk(levels(consonance_plot_df$down_up_river), function(river) {
    river_plot <- plot_consonance_river(
        consonance_plot_df %>% filter(down_up_river == river),
        all_tests
    )
    slug <- str_replace_all(str_to_lower(river), ' ', '_')
    save_plot(
        sprintf('07_global_integration/tsimane_consonance_%s', slug),
        plot = river_plot,
        size = 'custom',
        width = 25,
        height = 40
    )
})

# Down-minus-up difference (06_tsimane_river_differences.R) under each title.
fmt_p3 <- function(p) ifelse(p < 0.001, '< 0.001', sprintf('= %.3f', p))
river_diffs <- read_csv(
    file.path(RES_DIR, 'tsimane_river_differences.csv'),
    show_col_types = FALSE
) %>%
    transmute(
        no,
        diff_label = gsub('-', '\u2212', sprintf(
            'down \u2212 up = %.2f, P %s, q %s',
            difference, fmt_p3(diff_p_two_sided), fmt_p3(diff_q)
        ))
    )
stopifnot(nrow(river_diffs) == 15, setequal(river_diffs$no, all_plot$no))
si_df <- all_plot %>%
    left_join(river_diffs, by = 'no') %>%
    mutate(panel_label = paste0(as.character(panel_label), '\n', diff_label))
si_df <- si_df %>%
    mutate(panel_label = factor(
        panel_label,
        levels = si_df %>% distinct(no, panel_label) %>% arrange(no) %>% pull(panel_label)
    ))

si_plot <- plot_si(si_df, all_tests)

# Extended Data Fig. 9 source data: one row per bar, with the within-river
# paired t-test label and the down-minus-up subtitle statistics.
save_source_data(
    si_df %>%
        arrange(no, down_up_river, category) %>%
        transmute(no, hypothesis_id, candidate, down_up_river, category,
                  n, mean_rating, se, ci_lower, ci_upper) %>%
        left_join(
            all_tests %>% select(hypothesis_id, down_up_river, t, df, p_value),
            by = c('hypothesis_id', 'down_up_river')
        ) %>%
        mutate(p_label = format_p(p_value)) %>%
        left_join(
            read_csv(
                file.path(RES_DIR, 'tsimane_river_differences.csv'),
                show_col_types = FALSE
            ) %>%
                select(no, diff_down_minus_up = difference, diff_ci_lower,
                       diff_ci_upper, diff_p_two_sided, diff_q),
            by = 'no'
        ) %>%
        left_join(river_diffs %>% rename(subtitle = diff_label), by = 'no'),
    'ED_Fig_9'
)

save_plot(
    '07_global_integration/tsimane_river_universality',
    plot = si_plot,
    size = 'full',
    height = 175
)
