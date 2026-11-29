#' Process raw PsyNet data from the online populations.
#'
#' Each experiment batch is unpacked into trial, participant, prescreen, and
#' repeat-trial consistency tables. Completed participants define the cleaned
#' response and participant subsets. Tsimane data are handled in 02_tsimane.R.
#'
#' Inputs:
#'   - data/experiment/main/<iso2>/<batch>/regular/data/
#'
#' Outputs:
#'   - data/experiment/main/<iso2>/{responses,participants}.csv
#'   - data/experiment/main/<iso2>/clean_{responses,participants}.csv
#'   - data/experiment/main/<iso2>/participant_consistency.csv

source('analysis/util/setup.R')


########################################################
# SETUP
########################################################
DATA_DIR <- 'data/experiment/main'
SKIP_PROCESSED <- FALSE

populations <- list.dirs(
    DATA_DIR,
    full.names = FALSE,
    recursive = FALSE
)


########################################################
# PROCESS POPULATIONS
########################################################
for (population in populations) {
    clean_response_path <- file.path(
        DATA_DIR,
        population,
        'clean_responses.csv'
    )
    if (SKIP_PROCESSED && file.exists(clean_response_path)) {
        message(sprintf('Skipping %s', population))
        next
    }

    if (population == 'Tsimane') {
        message(sprintf(
            'Skipping %s as processing is done separately',
            population
        ))
        next
    }

    message(sprintf('Starting %s', population))
    population_dir <- file.path(DATA_DIR, population)
    experiment_batches <- list.dirs(
        population_dir,
        full.names = FALSE,
        recursive = FALSE
    )

    all_responses <- list()
    all_participants <- list()
    all_responses_clean <- list()
    all_participants_clean <- list()
    all_internal_consistency <- list()

    for (experiment_batch in experiment_batches) {
        batch_path <- file.path(population_dir, experiment_batch)
        message(sprintf('Processing %s', batch_path))

        split_batch_path <- str_split(batch_path, '-')[[1]]
        current_iso2 <- population
        modality_type <- split_batch_path[2]

        raw_trials <- read_csv(
            file.path(batch_path, 'regular/data/Trials.csv'),
            show_col_types = FALSE
        )
        json_list <- lapply(raw_trials$definition, jsonlite::fromJSON)
        json_data <- do.call(rbind, json_list) %>%
            as_tibble()
        json_data$stim1 <- json_data$stim1 %>%
            unlist() %>%
            as.numeric()
        json_data$stim2 <- json_data$stim2 %>%
            unlist() %>%
            as.numeric()

        responses <- raw_trials %>%
            select(
                participant_id,
                answer,
                time_taken,
                complete,
                is_repeat_trial
            ) %>%
            cbind(json_data)
        responses$participant_id <- paste(
            experiment_batch,
            responses$participant_id,
            sep = '_'
        )
        responses <- cbind(
            iso2 = current_iso2,
            type = modality_type,
            responses
        )

        repeated_responses <- responses %>%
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
                consistency_score = 1 - mean_MAD / (7 - 1),
                iso2 = current_iso2
            )

        raw_participants <- read_csv(
            file.path(batch_path, 'regular/data/Participant.csv'),
            show_col_types = FALSE
        )
        participants <- raw_participants %>%
            mutate(
                creation_time = as.POSIXct(
                    creation_time,
                    format = '%Y-%m-%d %H:%M:%S'
                ),
                end_time = as.POSIXct(
                    end_time,
                    format = '%Y-%m-%d %H:%M:%S'
                ),
                time_taken = as.numeric(
                    difftime(end_time, creation_time, units = 'mins')
                )
            ) %>%
            select(
                participant_id = id,
                worker_id,
                progress,
                time_taken,
                age,
                gender
            )

        if (modality_type %in% c('chord', 'melody')) {
            audio_prescreen <- read_csv(
                file.path(
                    batch_path,
                    'regular/data/BeepHeadphoneTrial.csv'
                ),
                show_col_types = FALSE
            ) %>%
                group_by(participant_id) %>%
                summarise(
                    audio_prescreen = mean(
                        as.numeric(score),
                        na.rm = TRUE
                    ),
                    .groups = 'drop'
                )
            participants <- left_join(
                participants,
                audio_prescreen,
                by = 'participant_id'
            )
        } else if (modality_type == 'colour') {
            colour_prescreen <- read_csv(
                file.path(
                    batch_path,
                    'regular/data/ColorBlindnessTrial.csv'
                ),
                show_col_types = FALSE
            ) %>%
                group_by(participant_id) %>%
                summarise(
                    colour_prescreen = mean(
                        as.numeric(score),
                        na.rm = TRUE
                    ),
                    .groups = 'drop'
                )
            participants <- left_join(
                participants,
                colour_prescreen,
                by = 'participant_id'
            )
        }

        participants$participant_id <- paste(
            experiment_batch,
            participants$participant_id,
            sep = '_'
        )
        participants <- cbind(
            iso2 = current_iso2,
            type = modality_type,
            participants
        )

        all_responses[[batch_path]] <- responses
        all_participants[[batch_path]] <- participants

        participants_clean <- participants %>%
            filter(progress == 1)
        responses_clean <- responses %>%
            filter(
                participant_id %in% participants_clean$participant_id
            )

        all_responses_clean[[batch_path]] <- responses_clean
        all_participants_clean[[batch_path]] <- participants_clean
        all_internal_consistency[[batch_path]] <- internal_consistency
    }

    combined_responses <- bind_rows(all_responses)
    combined_participants <- bind_rows(all_participants)
    combined_responses_clean <- bind_rows(all_responses_clean)
    combined_participants_clean <- bind_rows(all_participants_clean)
    combined_internal_consistency <- bind_rows(
        all_internal_consistency
    )

    save_table(
        combined_responses,
        file.path(DATA_DIR, population, 'responses.csv')
    )
    save_table(
        combined_participants,
        file.path(DATA_DIR, population, 'participants.csv')
    )
    save_table(
        combined_responses_clean,
        file.path(DATA_DIR, population, 'clean_responses.csv')
    )
    save_table(
        combined_participants_clean,
        file.path(DATA_DIR, population, 'clean_participants.csv')
    )
    save_table(
        combined_internal_consistency,
        file.path(DATA_DIR, population, 'participant_consistency.csv')
    )

    message(sprintf(
        'Total number of participants: %d',
        nrow(combined_participants_clean)
    ))
}
