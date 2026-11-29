#' Sensitivity of the Tsimane colour taste space to colour-vision screening.
#' Private: needs the identifiable trial files and raw PsyNet exports, which
#' are not shared, so this check runs only on the authors' machine.
#'
#' Method: The Tsimane study used a simplified three-plate check (plates
#' showing 3, 5 and 6, answered by matching each plate to one of three
#' number buttons). Rebuild the Tsimane 300 x 300 colour taste space after
#' excluding participants who did not answer all three plates correctly, and
#' after excluding those who answered fewer than two correctly, then
#' correlate each map with the primary map. z-scores are within participant,
#' so excluding whole participants leaves the remaining ratings unchanged.
#' Participants with several colour-check records (session restarts) are
#' scored on their last complete attempt.
#'
#' Inputs:
#'   - data/private/clean/experiment_data.csv (response timeouts excluded)
#'   - data/experiment/main/Tsimane/raw/<session>/bolivia-aesthetics/
#'     {CustomColorBlindnessTrial,Participant}.csv
#'   - processed/02_taste_space/by_iso2_high/Tsimane_colour.csv (primary map)
#' Outputs:
#'   - results/extra_reliability/colour_vision_exclusion_tsimane.csv

source('analysis/util/setup.R')

N_GRID <- 300L
RAW_DIR <- 'data/experiment/main/Tsimane/raw'
PRIMARY_PATH <- 'processed/02_taste_space/by_iso2_high/Tsimane_colour.csv'
RESULTS_DIR <- 'results/extra_reliability'
dir.create(RESULTS_DIR, recursive = TRUE, showWarnings = FALSE)

# Field-entry corrections, as in analysis/01_data_processing/02_tsimane.R.
PID_FIXES <- c(
    AN71CNC = 'AN71CNL', AN72SMC = 'AN72SML', AN76ANC = 'AN76ANL',
    AN77YNC = 'AN77YNL', YA105PRN = 'YA105PRV', yA11STI = 'YA115STI',
    Y139DCM = 'YA139DCM'
)


########################################################
# DATA
########################################################
ratings <- load_experiment_data(
    'data/private/clean/experiment_data.csv',
    modalities = 'colour',
    columns = c('iso2', 'type', 'participant_id', 'stim1', 'stim2',
                'z_answer', 'failed', 'failed_reason'),
    exclude_failed = TRUE
) %>%
    filter(iso2 == 'Tsimane', is.finite(z_answer))

sessions <- list.files(RAW_DIR)
plates <- map_dfr(sessions, function(session) {
    dir <- file.path(RAW_DIR, session, 'bolivia-aesthetics')
    trials_path <- file.path(dir, 'CustomColorBlindnessTrial.csv')
    if (!file.exists(trials_path)) return(NULL)
    pids <- read_csv(file.path(dir, 'Participant.csv'),
                     col_types = cols(.default = col_character()),
                     col_select = c('id', 'pid'))
    read_csv(trials_path, col_types = cols(.default = col_character()),
             col_select = c('participant_id', 'creation_time', 'label',
                            'answer', 'correct_answer')) %>%
        left_join(pids, by = c(participant_id = 'id')) %>%
        mutate(session = session)
}) %>%
    mutate(pid = recode(pid, !!!PID_FIXES),
           correct = answer == correct_answer)

attempts <- plates %>%
    filter(!is.na(pid), !is.na(answer)) %>%
    group_by(pid, session, participant_id) %>%
    summarise(n_plates = n_distinct(label),
              n_correct = sum(correct),
              time = max(creation_time), .groups = 'drop') %>%
    filter(n_plates == 3L) %>%
    group_by(pid) %>%
    slice_max(time, n = 1, with_ties = FALSE) %>%
    ungroup()

participants <- ratings %>%
    distinct(participant_id) %>%
    left_join(attempts %>% select(pid, n_correct),
              by = c(participant_id = 'pid'))

message(sprintf('Tsimane colour participants: %d; missing colour check: %d',
                nrow(participants), sum(is.na(participants$n_correct))))
print(count(participants, n_correct))


########################################################
# MAPS AND CORRELATIONS
########################################################
primary <- read_csv(PRIMARY_PATH, show_col_types = FALSE)

screened_r <- function(min_correct) {
    keep <- participants %>%
        filter(is.na(n_correct) | n_correct >= min_correct)
    screened <- kernel_smooth(
        ratings %>% semi_join(keep, by = 'participant_id'),
        range = RANGES$colour, n_grid = N_GRID,
        Dx = DX_DEFAULT, l = L_DEFAULT, period = 360
    )
    stopifnot(nrow(primary) == nrow(screened),
              isTRUE(all.equal(primary$x, screened$x)),
              isTRUE(all.equal(primary$y, screened$y)))
    tibble(
        criterion = sprintf('%d of 3 correct', min_correct),
        n_participants = nrow(participants),
        n_missing_check = sum(is.na(participants$n_correct)),
        n_excluded = nrow(participants) - nrow(keep),
        n_retained = nrow(keep),
        r = cor(primary$value, screened$value)
    )
}

summary <- map_dfr(c(3L, 2L), screened_r) %>%
    mutate(
        n_all_correct = sum(participants$n_correct == 3L, na.rm = TRUE),
        mean_proportion_correct = mean(participants$n_correct / 3,
                                       na.rm = TRUE)
    )
print(summary)
save_table(summary,
           file.path(RESULTS_DIR, 'colour_vision_exclusion_tsimane.csv'))
