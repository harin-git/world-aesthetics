#' Process the lab replication experiment.
#'
#' Participant emails link the counterbalanced online and in-person sessions.
#' The script assigns anonymous lab IDs, combines modality trials, and computes
#' repeat-trial consistency on the seven-point response scale.
#'
#' Inputs:
#'   - data/experiment/lab/raw_participant.csv
#'   - data/experiment/lab/hl-aes-lab/regular/data/*Trial.csv
#'
#' Outputs:
#'   - data/experiment/lab/clean_participants.csv
#'   - data/experiment/lab/clean_responses.csv
#'   - data/experiment/lab/participant_consistency.csv

source('analysis/util/setup.R')


########################################################
# PARTICIPANT DATA
########################################################
BASE_DIR <- 'data/experiment/lab/hl-aes-lab/regular'

participant <- read_csv(
    'data/experiment/lab/raw_participant.csv',
    show_col_types = FALSE
)
participant_key <- participant %>%
    distinct(email) %>%
    mutate(new_id = paste0('lab-', row_number()))
participant <- participant %>%
    left_join(participant_key, by = 'email')

clean_participant <- participant %>%
    group_by(new_id) %>%
    slice(1) %>%
    select(-participant_id) %>%
    select(participant_id = new_id, age, gender)

save_table(
    clean_participant,
    'data/experiment/lab/clean_participants.csv'
)


########################################################
# RESPONSE DATA
########################################################
modality_store <- list()
for (modality in c(
    'Curvature',
    'Colour',
    'Chord',
    'Melody',
    'Shape'
)) {
    modality_store[[modality]] <- read_csv(
        file.path(
            BASE_DIR,
            'data',
            paste0(modality, 'Trial.csv')
        ),
        show_col_types = FALSE
    )
}
modality_data <- bind_rows(modality_store)

clean_modality <- modality_data %>%
    select(
        type,
        participant_id,
        answer,
        time_taken,
        complete,
        is_repeat_trial,
        stim1,
        stim2
    ) %>%
    mutate(
        type = case_when(
            type == 'CurvatureTrial' ~ 'curvature',
            type == 'ColourTrial' ~ 'colour',
            type == 'ChordTrial' ~ 'chord',
            type == 'MelodyTrial' ~ 'melody',
            type == 'ShapeTrial' ~ 'shape'
        )
    ) %>%
    filter(participant_id %in% participant$participant_id) %>%
    left_join(
        participant %>%
            select(participant_id, online_lab, new_id),
        by = 'participant_id'
    ) %>%
    select(-participant_id) %>%
    rename(participant_id = new_id)

save_table(
    clean_modality,
    'data/experiment/lab/clean_responses.csv'
)


########################################################
# REPEAT-TRIAL CONSISTENCY
########################################################
repeated_responses <- clean_modality %>%
    select(
        participant_id,
        type,
        stim1,
        stim2,
        answer,
        is_repeat_trial
    ) %>%
    group_by(participant_id, type, stim1, stim2) %>%
    filter(length(answer) == 2) %>%
    mutate(
        is_repeat_trial = if_else(
            is_repeat_trial,
            'repeated',
            'original'
        )
    ) %>%
    pivot_wider(
        names_from = is_repeat_trial,
        values_from = answer
    )

internal_consistency <- repeated_responses %>%
    group_by(participant_id, type) %>%
    summarise(mean_MAD = mean(abs(repeated - original))) %>%
    mutate(consistency_score = 1 - mean_MAD / (7 - 1))

save_table(
    internal_consistency,
    'data/experiment/lab/participant_consistency.csv'
)

