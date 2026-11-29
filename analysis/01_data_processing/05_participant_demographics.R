#' Summarise participant demographics by population.
#'
#' Online, Tsimane, and lab participant tables are combined to report sample
#' size, age, and the proportion of participants recorded as female. Rating
#' tables are used to report total observations and missing z-scores.
#'
#' Inputs:
#'   - data/public/ratings/{online_tsimane,lab}_ratings.csv
#'   - data/public/participant/{online_tsimane,lab}_participants.csv
#'   - data/public/meta/region.csv (country names and regions for Fig. 1b)
#'
#' Outputs:
#'   - results/01_data_processing/demographics_by_population.csv
#'   - source_data/ED_Table_1.csv
#'   - source_data/Fig_1b.csv (participants per online country, by region)
#'   - source_data/Fig_1c.csv (Tsimane participants)

source('analysis/util/setup.R')


########################################################
# LOAD AND CHECK DATA
########################################################
online_tsimane_ratings <- read_csv(
    'data/public/ratings/online_tsimane_ratings.csv',
    show_col_types = FALSE
)
lab_ratings <- read_csv(
    'data/public/ratings/lab_ratings.csv',
    show_col_types = FALSE
)
all_ratings <- bind_rows(online_tsimane_ratings, lab_ratings)

online_tsimane_participants <- read_csv(
    'data/public/participant/online_tsimane_participants.csv',
    show_col_types = FALSE
)
lab_participants <- read_csv(
    'data/public/participant/lab_participants.csv',
    show_col_types = FALSE
)
all_participants <- bind_rows(online_tsimane_participants, lab_participants)

online_tsimane_ratings %>%
    summarise(across(everything(), ~ sum(is.na(.))))
lab_ratings %>%
    summarise(across(everything(), ~ sum(is.na(.))))
online_tsimane_participants %>%
    summarise(across(everything(), ~ sum(is.na(.))))
lab_participants %>%
    summarise(across(everything(), ~ sum(is.na(.))))

missing_z_answers <- sum(is.na(all_ratings$z_answer))
message(sprintf('There are %s missing z-answers', missing_z_answers))

total_n_ratings <- nrow(all_ratings)
message(sprintf('There are %s total ratings', total_n_ratings))

total_n_excl_missing_ratings <- total_n_ratings - missing_z_answers
message(sprintf(
    'There are %s total ratings excluding missing z-answers',
    total_n_excl_missing_ratings
))

total_n_participants <- n_distinct(all_participants$participant_id)
message(sprintf(
    'There are %s total participants',
    total_n_participants
))


########################################################
# SUMMARISE DEMOGRAPHICS
########################################################
demographics_by_population <- all_participants %>%
    group_by(group, iso2) %>%
    summarise(
        n_unique = n(),
        mean_age = mean(age, na.rm = TRUE),
        sd_age = sd(age, na.rm = TRUE),
        n_gender_nonmissing = sum(!is.na(gender)),
        n_female = sum(gender == 'female', na.rm = TRUE),
        pct_female = n_female / n_gender_nonmissing * 100,
        .groups = 'drop'
    )

save_table(
    demographics_by_population,
    'results/01_data_processing/demographics_by_population.csv'
)
# Extended Data Table 1: one row per population, as printed.
LANGUAGE_NAMES <- c(
    ar = 'Arabic', bg = 'Bulgarian', cs = 'Czech', da = 'Danish',
    de = 'German', el = 'Greek', en = 'English', es = 'Spanish',
    et = 'Estonian', fi = 'Finnish', fr = 'French', he = 'Hebrew',
    hr = 'Croatian', hu = 'Hungarian', id = 'Indonesian', it = 'Italian',
    ja = 'Japanese', ko = 'Korean', lt = 'Lithuanian', lv = 'Latvian',
    ms = 'Malay', nl = 'Dutch', no = 'Norwegian', pl = 'Polish',
    pt = 'Portuguese', ro = 'Romanian', ru = 'Russian', sk = 'Slovak',
    sl = 'Slovenian', sr = 'Serbian', sv = 'Swedish', sw = 'Swahili',
    th = 'Thai', tl = 'Tagalog', tr = 'Turkish', uk = 'Ukrainian',
    vi = 'Vietnamese', zh = 'Chinese'
)
population_language <- online_tsimane_participants %>%
    filter(group == 'Online') %>%
    group_by(iso2) %>%
    summarise(language = paste(sort(unique(LANGUAGE_NAMES[locale])),
                               collapse = ', '),
              .groups = 'drop') %>%
    bind_rows(tibble(iso2 = 'Tsimane', language = "Tsimane'"))
responses_by_population <- all_ratings %>%
    count(group, iso2, name = 'n_responses')
ed_table_1 <- demographics_by_population %>%
    left_join(population_language, by = 'iso2') %>%
    left_join(responses_by_population, by = c('group', 'iso2')) %>%
    mutate(language = if_else(group == 'Lab', 'German', language)) %>%
    select(group, iso2, language, n_participants = n_unique, n_responses,
           mean_age, sd_age, pct_female)
stopifnot(!anyNA(ed_table_1$language), !anyNA(ed_table_1$n_responses))
save_source_data(ed_table_1, 'ED_Table_1')

# Fig. 1b/c are assembled outside R; export the per-country counts they show.
region_meta <- read_csv('data/public/meta/region.csv', show_col_types = FALSE)
save_source_data(
    demographics_by_population %>%
        filter(group == 'Online') %>%
        left_join(region_meta, by = 'iso2') %>%
        transmute(iso2, iso3, country, region, region_colour,
                  n_participants = n_unique),
    'Fig_1b'
)
save_source_data(
    demographics_by_population %>%
        filter(iso2 == 'Tsimane') %>%
        transmute(group, iso2, n_participants = n_unique, mean_age, sd_age,
                  n_female, pct_female),
    'Fig_1c'
)
