#' Combine cleaned experiment data into public analysis tables.
#'
#' Main online and Tsimane records receive population-group labels, while the
#' lab replication receives its session label. Ratings are z-scored within
#' participant and modality before the public tables are written.
#'
#' Inputs:
#'   - data/experiment/main/<population>/clean_{responses,participants}.csv
#'   - data/experiment/lab/clean_{responses,participants}.csv
#'
#' Outputs:
#'   - data/private/public/ratings/{online_tsimane,lab}_ratings.csv
#'   - data/private/public/participant/{online_tsimane,lab}_participants.csv
#'     (identifiable; 08_anonymise.R writes the shared versions)

source('analysis/util/setup.R')

MAIN_EXP_DIR <- 'data/experiment/main'
main_populations <- list.dirs(
    MAIN_EXP_DIR,
    full.names = FALSE,
    recursive = FALSE
)


########################################################
# COMBINE RATINGS
########################################################
all_exp_response <- map_dfr(
    main_populations,
    \(population) {
        read_csv(
            file.path(
                MAIN_EXP_DIR,
                population,
                'clean_responses.csv'
            ),
            show_col_types = FALSE
        )
    }
)

agg_exp_response <- all_exp_response %>%
    mutate(
        group = ifelse(
            iso2 == 'Tsimane',
            'Small-scale',
            'Online'
        ),
        .before = 'iso2'
    ) %>%
    select(
        group,
        iso2,
        type,
        participant_id,
        stim1,
        stim2,
        answer
    ) %>%
    group_by(group, iso2, type, participant_id) %>%
    mutate(z_answer = scale(answer)) %>%
    ungroup()

save_table(
    agg_exp_response,
    'data/private/public/ratings/online_tsimane_ratings.csv'
)

agg_lab_responses <- read_csv(
    'data/experiment/lab/clean_responses.csv',
    show_col_types = FALSE
) %>%
    mutate(group = 'Lab', iso2 = 'DE') %>%
    select(
        group,
        iso2,
        type,
        participant_id,
        online_lab,
        stim1,
        stim2,
        answer
    ) %>%
    group_by(group, iso2, type, participant_id) %>%
    mutate(
        z_answer = scale(answer),
        online_lab = str_remove_all(online_lab, '"')
    ) %>%
    ungroup()

save_table(
    agg_lab_responses,
    'data/private/public/ratings/lab_ratings.csv'
)


########################################################
# COMBINE PARTICIPANTS
########################################################
all_exp_participant <- map_dfr(
    main_populations,
    \(population) {
        read_csv(
            file.path(
                MAIN_EXP_DIR,
                population,
                'clean_participants.csv'
            ),
            show_col_types = FALSE
        )
    }
)

agg_exp_participant <- all_exp_participant %>%
    mutate(
        group = ifelse(
            iso2 == 'Tsimane',
            'Small-scale',
            'Online'
        ),
        .before = 'iso2'
    ) %>%
    select(
        group,
        iso2,
        participant_id,
        time_taken,
        age,
        gender,
        audio_prescreen,
        colour_prescreen
    )

save_table(
    agg_exp_participant,
    'data/private/public/participant/online_tsimane_participants.csv'
)

agg_lab_participant <- read_csv(
    'data/experiment/lab/clean_participants.csv',
    show_col_types = FALSE
) %>%
    mutate(
        group = 'Lab',
        iso2 = 'DE',
        .before = 'participant_id'
    )

save_table(
    agg_lab_participant,
    'data/private/public/participant/lab_participants.csv'
)
