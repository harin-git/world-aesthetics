#' Process raw Tsimane field-experiment data.
#'
#' Four village sessions are combined across five modalities, auxiliary sound
#' and T-shirt trials, and participant records. Known field-entry errors are
#' corrected before deriving cleaned responses and repeat-trial consistency.
#' Ratings use a four-point scale rather than the online seven-point scale.
#'
#' Inputs:
#'   - data/experiment/main/Tsimane/raw/
#'   - data/tsimane/registration_with_demography.csv
#'
#' Outputs:
#'   - data/experiment/main/Tsimane/clean_responses.csv
#'   - data/experiment/main/Tsimane/sanity_check_sound_tshirt.csv
#'   - data/experiment/main/Tsimane/participant_consistency.csv
#'   - data/experiment/main/Tsimane/clean_participants.csv

source('analysis/util/setup.R')


########################################################
# COMBINE VILLAGE SESSIONS
########################################################
DATA_DIR <- 'data/experiment/main/Tsimane/raw'
all_villages <- list.files(DATA_DIR)

main_store <- list()
non_main_store <- list()

for (village in all_villages) {
    message(sprintf('Processing %s village', village))
    village_dir <- file.path(
        DATA_DIR,
        village,
        'bolivia-aesthetics'
    )

    modality_store <- list()
    for (modality in c(
        'Curvature',
        'Colour',
        'Chord',
        'Melody',
        'Shape'
    )) {
        modality_store[[modality]] <- read_csv(
            file.path(village_dir, paste0(modality, 'Trial.csv')),
            show_col_types = FALSE
        )
    }
    modality_data <- bind_rows(modality_store)

    non_musical_sound <- read_csv(
        file.path(village_dir, 'SoundTrial.csv'),
        show_col_types = FALSE
    ) %>%
        select(
            participant_id,
            stim_type = trial_maker_id,
            stim = name,
            answer
        )

    tshirt_path <- file.path(
        village_dir,
        'TrainingTshirtTrial.csv'
    )
    if (file.exists(tshirt_path)) {
        tshirts <- read_csv(
            tshirt_path,
            show_col_types = FALSE
        ) %>%
            select(participant_id, stim = name, answer) %>%
            mutate(stim_type = 'tshirt')
    } else {
        tshirts <- tibble(
            participant_id = NA,
            stim = NA,
            answer = NA,
            stim_type = NA
        )
    }
    non_main <- bind_rows(non_musical_sound, tshirts)

    participant <- read_csv(
        file.path(village_dir, 'Participant.csv'),
        show_col_types = FALSE
    ) %>%
        filter(progress == 1) %>%
        select(participant_id = id, pid) %>%
        mutate(village = village)

    main_store[[village]] <- left_join(
        participant,
        modality_data,
        by = 'participant_id'
    )
    non_main_store[[village]] <- left_join(
        participant,
        non_main,
        by = 'participant_id'
    )
}

main_data <- bind_rows(main_store)
non_main_data <- bind_rows(non_main_store)


########################################################
# CLEAN FIELD DATA
########################################################
correct_pid <- function(df) {
    df %>%
        mutate(
            pid = case_when(
                pid == 'AN71CNC' ~ 'AN71CNL',
                pid == 'AN72SMC' ~ 'AN72SML',
                pid == 'AN76ANC' ~ 'AN76ANL',
                pid == 'AN77YNC' ~ 'AN77YNL',
                pid == 'YA105PRN' ~ 'YA105PRV',
                pid == 'yA11STI' ~ 'YA115STI',
                pid == 'Y139DCM' ~ 'YA139DCM',
                TRUE ~ pid
            )
        )
}

name_village <- function(df) {
    df %>%
        mutate(
            village = case_when(
                substr(village, 1, 2) == 'LI' ~ 'Limóncito',
                substr(village, 1, 2) == 'EM' ~ 'Emeiya',
                substr(village, 1, 2) == 'AN' ~ 'Anachere',
                substr(village, 1, 2) == 'YA' ~ 'Yaranda'
            )
        )
}

main_data <- main_data %>%
    correct_pid() %>%
    name_village()
non_main_data <- non_main_data %>%
    correct_pid() %>%
    name_village()

clean_main_data <- main_data %>%
    mutate(
        type = case_when(
            class == 'CurvatureTrial' ~ 'curvature',
            class == 'ColourTrial' ~ 'colour',
            class == 'ChordTrial' ~ 'chord',
            class == 'MelodyTrial' ~ 'melody',
            class == 'ShapeTrial' ~ 'shape'
        ),
        iso2 = 'Tsimane'
    ) %>%
    select(
        iso2,
        type,
        participant_id = pid,
        village,
        answer,
        time_taken,
        complete,
        is_repeat_trial,
        stim1,
        stim2
    )

clean_non_main_data <- non_main_data %>%
    select(
        participant_id = pid,
        village,
        stim_type,
        stim,
        answer
    )

save_table(
    clean_main_data,
    'data/experiment/main/Tsimane/clean_responses.csv'
)
save_table(
    clean_non_main_data,
    'data/experiment/main/Tsimane/sanity_check_sound_tshirt.csv'
)


########################################################
# DERIVE CONSISTENCY AND DEMOGRAPHICS
########################################################
repeated_responses <- clean_main_data %>%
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
    mutate(
        consistency_score = 1 - mean_MAD / (4 - 1),
        iso2 = 'Tsimane'
    )

save_table(
    internal_consistency,
    'data/experiment/main/Tsimane/participant_consistency.csv'
)

clean_demography <- read_csv(
    'data/tsimane/registration_with_demography.csv',
    show_col_types = FALSE
) %>%
    filter(ID_clean %in% clean_main_data$participant_id) %>%
    mutate(progress = 1) %>%
    select(
        participant_id = ID_clean,
        age = Age,
        gender = Gender
    ) %>%
    mutate(
        iso2 = 'Tsimane',
        gender = case_when(
            gender == 'F' ~ 'female',
            gender == 'M' ~ 'male',
            TRUE ~ NA_character_
        ),
        age = ifelse(age > 65, NA, age)
    )

save_table(
    clean_demography,
    'data/experiment/main/Tsimane/clean_participants.csv'
)
