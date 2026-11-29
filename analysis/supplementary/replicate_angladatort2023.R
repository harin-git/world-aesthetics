#' Replicate Anglada-Tort et al. (2023), Experiment 6.
#'
#' Melodic pleasantness is compared across signed intervals in the published
#' Experiment 6 data and our melody data.
#' Both studies use the same 1–7 response scale, so raw ratings are fitted with
#' the same one-dimensional kernel smoother. The 512-point Pearson correlation
#' is descriptive; the reported test correlates the two curves at the 27
#' whole-semitone intervals, which are roughly independent.
#'
#' Inputs:
#'   - data/replication_data/angladatort2023/exp6_melodic.pleasant_all.batches.csv
#'   - data/public/ratings/online_tsimane_ratings.csv
#'
#' Outputs:
#'   - results/extra_replications/angladatort2023_replication.csv
#'   - figures/extra_replications/angladatort2023.png

source('analysis/util/setup.R')


########################################################
# SETUP
########################################################
REFERENCE_DATA_PATH <- paste0(
    'data/replication_data/angladatort2023/',
    'exp6_melodic.pleasant_all.batches.csv'
)
PROJECT_DATA_PATH <- 'data/public/ratings/online_tsimane_ratings.csv'
RESULTS_PATH <- 'results/extra_replications/angladatort2023_replication.csv'
FIGURE_PATH <- 'extra_replications/angladatort2023'

INTERVAL_RANGE <- c(-13, 13)
BANDWIDTH <- 0.25
N_GRID <- 512L

REFERENCE_LABEL <- 'Anglada-Tort et al. (2023), Experiment 6'
PROJECT_LABEL <- 'Our online'
DATASET_LEVELS <- c(REFERENCE_LABEL, PROJECT_LABEL)


########################################################
# DATA
########################################################
reference_data <- read_csv(
    REFERENCE_DATA_PATH,
    col_select = c(pids, target_interval, answer),
    show_col_types = FALSE
) %>%
    transmute(
        # `participant_id` resets across batches; `pids` is globally unique.
        participant_id = pids,
        interval = target_interval,
        answer,
        dataset = REFERENCE_LABEL
    ) %>%
    filter(
        !is.na(participant_id),
        is.finite(interval),
        is.finite(answer)
    )

project_data <- load_experiment_data(
    PROJECT_DATA_PATH,
    columns = c(
        'iso2', 'type', 'participant_id', 'stim1', 'stim2', 'answer',
        'failed', 'failed_reason'
    ),
    exclude_failed = TRUE
) %>%
    filter(
        iso2 != 'Tsimane',
        type == 'melody',
        !is.na(participant_id),
        is.finite(stim1),
        is.finite(stim2),
        is.finite(answer)
    ) %>%
    transmute(
        participant_id,
        # Match the reference definition: second pitch minus first pitch.
        interval = stim2 - stim1,
        answer,
        dataset = PROJECT_LABEL
    )

combined_data <- bind_rows(reference_data, project_data) %>%
    mutate(dataset = factor(dataset, levels = DATASET_LEVELS))

sample_summary <- combined_data %>%
    group_by(dataset) %>%
    summarise(
        n_participants = n_distinct(participant_id),
        n_observations = n(),
        .groups = 'drop'
    )

if (nrow(sample_summary) != length(DATASET_LEVELS)) {
    stop('Both datasets must contain usable participant-standardized ratings.')
}


########################################################
# ANALYSIS
########################################################
smoothed_curves <- combined_data %>%
    group_by(dataset) %>%
    reframe(
        kde_fit(
            interval,
            answer,
            range = INTERVAL_RANGE,
            bandwidth = BANDWIDTH,
            n_grid = N_GRID
        )
    ) %>%
    rename(interval = x, mean_rating = y) %>%
    mutate(dataset = factor(dataset, levels = DATASET_LEVELS))

aligned_curves <- smoothed_curves %>%
    pivot_wider(names_from = dataset, values_from = mean_rating)

pearson_r <- cor(
    aligned_curves[[REFERENCE_LABEL]],
    aligned_curves[[PROJECT_LABEL]],
    use = 'complete.obs',
    method = 'pearson'
)

# Inference: neighbouring points on the 512-point curves are 0.05 semitones
# apart and nearly identical, so they cannot be treated as independent. Read
# both smoothed curves once per semitone instead (27 points, about four
# bandwidths apart) and test the Pearson correlation across those points.
integer_intervals <- seq(INTERVAL_RANGE[1], INTERVAL_RANGE[2])
integer_curves <- combined_data %>%
    group_by(dataset) %>%
    reframe(
        kde_fit(
            interval,
            answer,
            range = INTERVAL_RANGE,
            bandwidth = BANDWIDTH,
            n_grid = length(integer_intervals)
        )
    ) %>%
    pivot_wider(names_from = dataset, values_from = y)
stopifnot(isTRUE(all.equal(integer_curves$x, integer_intervals)))

integer_test <- cor.test(
    integer_curves[[REFERENCE_LABEL]],
    integer_curves[[PROJECT_LABEL]],
    method = 'pearson'
)

reference_summary <- sample_summary %>%
    filter(dataset == REFERENCE_LABEL)
project_summary <- sample_summary %>%
    filter(dataset == PROJECT_LABEL)

replication_result <- tibble(
    reference_study = 'Anglada-Tort et al. (2023)',
    reference_experiment = 'Experiment 6',
    project_sample = 'Our online melody participants',
    interval_definition = 'signed: second pitch minus first pitch',
    rating_scale = 'raw 7 point ratings in both datasets',
    smoother = 'Gaussian Nadaraya-Watson',
    interval_min = INTERVAL_RANGE[1],
    interval_max = INTERVAL_RANGE[2],
    bandwidth = BANDWIDTH,
    n_grid = N_GRID,
    reference_n_participants = reference_summary$n_participants,
    reference_n_observations = reference_summary$n_observations,
    project_n_participants = project_summary$n_participants,
    project_n_observations = project_summary$n_observations,
    pearson_r = pearson_r,
    correlation_interpretation = 'descriptive correlation of aligned curves',
    n_integer_intervals = length(integer_intervals),
    integer_pearson_r = unname(integer_test$estimate),
    integer_df = unname(integer_test$parameter),
    integer_lower = integer_test$conf.int[1],
    integer_upper = integer_test$conf.int[2],
    integer_p = integer_test$p.value
)

save_table(replication_result, RESULTS_PATH)


########################################################
# FIGURE
########################################################
curve_limits <- range(smoothed_curves$mean_rating, na.rm = TRUE)
curve_padding <- max(diff(curve_limits) * 0.08, 0.05)
curve_limits <- curve_limits + c(-curve_padding, curve_padding)

plot_curve <- function(dataset_name, line_colour, y_title = NULL) {
    smoothed_curves %>%
        filter(dataset == dataset_name) %>%
        ggplot(aes(x = interval, y = mean_rating)) +
        geom_vline(
            xintercept = seq(INTERVAL_RANGE[1], INTERVAL_RANGE[2]),
            colour = 'grey90',
            linewidth = 0.2
        ) +
        geom_line(colour = line_colour, linewidth = 0.7) +
        scale_x_continuous(
            breaks = seq(-12, 12, 4),
            limits = INTERVAL_RANGE,
            expand = expansion(mult = c(0, 0))
        ) +
        labs(
            title = dataset_name,
            x = 'Signed melodic interval (semitones)',
            y = y_title
        )
}

reference_plot <- plot_curve(
    REFERENCE_LABEL,
    COLOUR_PALETTE[1],
    'Mean pleasantness (7 point)'
)
project_plot <- plot_curve(PROJECT_LABEL, COLOUR_PALETTE[2])

replication_figure <- (
    reference_plot + labs(tag = 'a') |
        project_plot + labs(tag = 'b')
)

save_plot(
    FIGURE_PATH,
    plot = replication_figure,
    size = 'full',
    height = 72
)
