#' Write the anonymised participant-level tables that every analysis reads.
#'
#' This anonymises timestamps, batch and local PsyNet identifiers, village and
#' collection-date codes, replaces every participant identifier with a new
#' code, and adds the Tsimane' river group as its own column. Everything it
#' writes under data/public/ is deposited on Zenodo, so the public and local
#' analyses read identical files.
#'
#' New identifiers keep the sort order of the old ones (sorted in C locale),
#' and row order is unchanged, so seeded resampling draws the same
#' participants as before.
#'
#' Inputs:
#'   - data/private/clean/experiment_data.csv
#'   - data/private/clean/prescreen_data.csv
#'   - data/private/public/ratings/lab_ratings.csv
#'   - data/private/public/participant/{online_tsimane,lab}_participants.csv
#'   - data/private/tsimane/registration_gi.csv
#'   - data/private/clean/participant_data.csv (test-language locale only)
#'   - data/experiment/main/<population>/participant_consistency.csv
#'   - data/experiment/main/Tsimane/sanity_check_sound_tshirt.csv
#'
#' Outputs (shared):
#'   - data/public/ratings/online_tsimane_ratings.csv (every trial)
#'   - data/public/ratings/lab_ratings.csv
#'   - data/public/participant/{online_tsimane,lab}_participants.csv
#'   - data/public/participant/prescreen.csv
#'   - data/public/participant/participant_consistency.csv
#'   - data/public/participant/tsimane_sound_tshirt.csv
#' Outputs (not shared):
#'   - data/clean/tsimane/registration_gi.csv (raw questionnaire answers,
#'     recoded by 07_global_integration/01_code_tsimane_integration.R)
#'   - data/private/participant_id_key.csv (old-to-new key, private)

source('analysis/util/setup.R')

PRIVATE_DIR <- 'data/private'
MAIN_EXP_DIR <- 'data/experiment/main'

# Tsimane' villages down river (more integrated); the rest are up river.
DOWN_RIVER_VILLAGES <- c('YA', 'LI')

# Every column is read and written as text, so numbers are copied exactly as
# they appear in the originals rather than re-printed.
read_text <- function(path) {
    read_csv(path, col_types = cols(.default = col_character()),
             show_col_types = FALSE)
}
read_private <- function(path) read_text(file.path(PRIVATE_DIR, path))

river_group_of <- function(id) {
    if_else(substr(id, 1, 2) %in% DOWN_RIVER_VILLAGES,
            'Down River', 'Up River')
}


########################################################
# LOAD IDENTIFIABLE ORIGINALS
########################################################
experiment <- read_private('clean/experiment_data.csv')
prescreen <- read_private('clean/prescreen_data.csv')
ratings_lab <- read_private('public/ratings/lab_ratings.csv')
participants_main <- read_private('public/participant/online_tsimane_participants.csv')
participants_lab <- read_private('public/participant/lab_participants.csv')
registration <- read_private('tsimane/registration_gi.csv')

consistency <- map_dfr(
    list.dirs(MAIN_EXP_DIR, full.names = FALSE, recursive = FALSE),
    \(population) read_text(
        file.path(MAIN_EXP_DIR, population, 'participant_consistency.csv')
    )
)
sound_tshirt <- read_text(
    file.path(MAIN_EXP_DIR, 'Tsimane', 'sanity_check_sound_tshirt.csv')
)


########################################################
# IDENTIFIER KEY
########################################################
# One key across every table, so joins between them still work.
all_ids <- c(
    experiment$participant_id, prescreen$participant_id,
    ratings_lab$participant_id,
    participants_main$participant_id, participants_lab$participant_id,
    registration$ID_clean, consistency$participant_id,
    sound_tshirt$participant_id
)
old_ids <- sort(unique(all_ids[!is.na(all_ids)]), method = 'radix')
id_key <- tibble(
    old_id = old_ids,
    new_id = sprintf('P%06d', seq_along(old_ids))
)
stopifnot(identical(order(id_key$new_id, method = 'radix'),
                    seq_len(nrow(id_key))))
rekey <- function(id) id_key$new_id[match(id, id_key$old_id)]


########################################################
# ANONYMISE
########################################################
EXPERIMENT_COLUMNS <- c(
    'iso2', 'type', 'participant_id', 'failed', 'failed_reason', 'complete',
    'is_repeat_trial', 'repeat_trial_index', 'answer', 'stim1', 'stim2',
    'pair', 'answer_scale_min', 'answer_scale_max', 'country', 'iso3',
    'region', 'region_colour', 'global_region', 'country_short',
    'n_trials_session', 'zero_variance', 'z_answer'
)
experiment_public <- experiment %>%
    mutate(group = if_else(iso2 == 'Tsimane', 'Small-scale', 'Online'),
           .before = iso2) %>%
    mutate(river_group = if_else(iso2 == 'Tsimane',
                                 river_group_of(participant_id),
                                 NA_character_)) %>%
    select(group, all_of(EXPERIMENT_COLUMNS), river_group) %>%
    mutate(participant_id = rekey(participant_id))

prescreen_public <- prescreen %>%
    select(-batch_id, -local_participant_id) %>%
    mutate(participant_id = rekey(participant_id))

ratings_lab_public <- ratings_lab %>%
    mutate(participant_id = rekey(participant_id))
# Test language (locale) for each online participant.
locales <- read_private('clean/participant_data.csv') %>%
    distinct(participant_id, locale)
participants_main_public <- participants_main %>%
    left_join(locales, by = 'participant_id') %>%
    mutate(participant_id = rekey(participant_id))
stopifnot(nrow(participants_main_public) == nrow(participants_main))
participants_lab_public <- participants_lab %>%
    mutate(participant_id = rekey(participant_id))

registration_public <- registration %>%
    mutate(river_group = river_group_of(ID_clean),
           ID_clean = rekey(ID_clean)) %>%
    relocate(river_group, .after = ID_clean)

consistency_public <- consistency %>%
    mutate(participant_id = rekey(participant_id))

sound_tshirt_public <- sound_tshirt %>%
    mutate(river_group = river_group_of(participant_id),
           participant_id = rekey(participant_id)) %>%
    select(-village)

tables <- list(
    'data/public/ratings/online_tsimane_ratings.csv' = experiment_public,
    'data/public/ratings/lab_ratings.csv' = ratings_lab_public,
    'data/public/participant/online_tsimane_participants.csv' = participants_main_public,
    'data/public/participant/lab_participants.csv' = participants_lab_public,
    'data/public/participant/prescreen.csv' = prescreen_public,
    'data/public/participant/participant_consistency.csv' = consistency_public,
    'data/public/participant/tsimane_sound_tshirt.csv' = sound_tshirt_public,
    'data/clean/tsimane/registration_gi.csv' = registration_public
)

# Every identifier must have a new code, and no old code may survive.
for (name in names(tables)) {
    df <- tables[[name]]
    id_col <- intersect(c('participant_id', 'ID_clean'), names(df))
    stopifnot(length(id_col) == 1, !anyNA(df[[id_col]]),
              all(grepl('^P[0-9]{6}$', df[[id_col]])))
}

iwalk(tables, \(df, path) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    write_csv(df, path, na = 'NA')
    message(sprintf('Wrote %s (%d rows)', path, nrow(df)))
})
write_csv(id_key, file.path(PRIVATE_DIR, 'participant_id_key.csv'))
