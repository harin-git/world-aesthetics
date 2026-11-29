#' Recode Tsimane registration responses and score global integration.
#'
#' Map each registration item to its target scale, divide by the
#' prespecified item maximum, and average nonmissing scaled items per person.
#'
#' Inputs:
#'   - data/clean/tsimane/registration_gi.csv (anonymised by 08_anonymise.R)
#' Outputs:
#'   - data/public/tsimane/registration_gi_cleaned.csv
#'   - data/public/tsimane/registration_gi_cleaned_codebook.csv

library(tidyverse)

DATA_PATH <- 'data/clean/tsimane/registration_gi.csv'
OUTPUT_PATH <- 'data/public/tsimane/registration_gi_cleaned.csv'
CODEBOOK_PATH <- 'data/public/tsimane/registration_gi_cleaned_codebook.csv'


########################################################
# RECODING HELPERS
########################################################
extract_leading_num <- function(x) {
    x <- trimws(x)
    match <- regmatches(x, regexpr('^-?[0-9]*\\.?[0-9]+', x))
    ifelse(
        length(match) == 1 && nchar(match) > 0,
        as.numeric(match),
        NA_real_
    )
}


# Target: 0 = no, 1 = yes.
# Source: 1 = No, 2 = Si.
recode_reside_town <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('^[Ss]i', x, ignore.case = TRUE) ~ 1,
        x == '1' ~ 0,
        startsWith(x, '2') ~ 1,
        TRUE ~ NA_real_
    )
}


# Target: 0 = never, 1 = yearly, 2 = monthly, 3 = weekly or more.
# Source numeric categories are offset by one.
recode_visit <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('semana|week', x, ignore.case = TRUE) ~ 3,
        grepl('dos veces al mes|once a month', x, ignore.case = TRUE) ~ 2,
        grepl('4 times a year', x, ignore.case = TRUE) ~ 1,
        TRUE ~ {
            value <- extract_leading_num(x)
            ifelse(!is.na(value), value - 1, NA_real_)
        }
    )
}


# Target: 0 = never, 0.5 = used to, 1 = yes.
# Source: 1 = never, 0.5 = used to, 2 = yes.
recode_motor <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('parap', x, ignore.case = TRUE) ~ 0,
        startsWith(x, '0.5') ~ 0.5,
        startsWith(x, '2') ~ 1,
        x == '1' ~ 0,
        TRUE ~ NA_real_
    )
}


recode_company <- function(x) {
    value <- sapply(trimws(x), extract_leading_num)
    ifelse(!is.na(value), value - 1, NA_real_)
}


recode_traders <- function(x) {
    value <- sapply(trimws(x), extract_leading_num)
    ifelse(!is.na(value), value - 1, NA_real_)
}


# Target: 0 = no, 0.5 = little, 1 = fluent.
recode_spanish <- function(x) {
    value <- sapply(trimws(x), extract_leading_num)
    case_when(
        is.na(value) ~ NA_real_,
        value == 1 ~ 0,
        value == 2 ~ 0.5,
        value == 3 ~ 1,
        TRUE ~ NA_real_
    )
}


recode_education <- function(x) {
    value <- sapply(trimws(x), extract_leading_num)
    pmin(value, 12)
}


# Target: 0 = never, 0.5 = used to, 1 = yes.
recode_electricity <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('panel|foco', x, ignore.case = TRUE) ~ 1,
        startsWith(x, '0.5') ~ 0.5,
        x == '2' ~ 1,
        x == '1' ~ 0,
        TRUE ~ NA_real_
    )
}


# Target: 0 = never, 0.5 = used to, 1 = yes.
recode_television <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('no one|nobody', x, ignore.case = TRUE) ~ 0,
        startsWith(x, '0.5') ~ 0.5,
        x == '2' ~ 1,
        x == '1' ~ 0,
        TRUE ~ NA_real_
    )
}


# Smartphone status was not collected; phone access maps to non-smartphone.
recode_cellphone <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        startsWith(x, '0.5') ~ 1,
        startsWith(x, '2') ~ 2,
        x == '3' ~ 2,
        x == '1' ~ 0,
        TRUE ~ NA_real_
    )
}


# Target: 0 = never, 0.5 = used to, 1 = yes.
recode_radio <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('parlante', x, ignore.case = TRUE) ~ 1,
        startsWith(x, '0.5') ~ 0.5,
        x == '2' ~ 1,
        x == '1' ~ 0,
        TRUE ~ NA_real_
    )
}


# Target: 0 = never, 1 = yearly, 2 = sometimes, 3 = weekly or more.
recode_church <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('no church', x, ignore.case = TRUE) &
            grepl('practice|home', x, ignore.case = TRUE) ~ 1,
        grepl('no church', x, ignore.case = TRUE) ~ 0,
        grepl('semana|week', x, ignore.case = TRUE) ~ 3,
        grepl(
            'vez al mes|once a month|times a month',
            x,
            ignore.case = TRUE
        ) ~ 2,
        TRUE ~ {
            value <- extract_leading_num(x)
            ifelse(!is.na(value), value - 1, NA_real_)
        }
    )
}


# Target: 0 = none, 0.5 = some, 1 = many.
recode_hymns <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('^[Pp]ocos', x) ~ 0.5,
        TRUE ~ {
            value <- extract_leading_num(x)
            case_when(
                is.na(value) ~ NA_real_,
                value == 0 ~ 0,
                value == 1 ~ 0,
                value == 2 ~ 0.5,
                value == 3 ~ 1,
                value <= 5 ~ 0.5,
                value > 5 ~ 1
            )
        }
    )
}


# The field version asked how much people like singing (1 = a lot ... 4 = not at
# all), not McPherson's five-level frequency item. Reverse the four liking levels
# into equally spaced scores 3, 2, 1, 0 so no level is skipped; 'never' = 0.
recode_sing <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('never', x, ignore.case = TRUE) ~ 0,
        TRUE ~ {
            value <- extract_leading_num(x)
            case_when(
                is.na(value) ~ NA_real_,
                value == 1 ~ 3,
                value == 2 ~ 2,
                value == 3 ~ 1,
                value == 4 ~ 0,
                TRUE ~ NA_real_
            )
        }
    )
}


# Only binary instrument use was collected; map no to 0 and yes to 1.
recode_instrument <- function(x) {
    x <- trimws(x)
    case_when(
        is.na(x) | x == 'NA' ~ NA_real_,
        grepl('poco|guitarra|violin', x, ignore.case = TRUE) ~ 1,
        x == '2' ~ 1,
        x == '1' ~ 0,
        TRUE ~ NA_real_
    )
}


########################################################
# RECODE REGISTRATION DATA
########################################################
raw <- read_csv(
    DATA_PATH,
    col_types = cols(.default = col_character())
)

participant_data <- raw %>%
    mutate(
        q01_reside_town = recode_reside_town(reside_town),
        q02_visit_city = sapply(visit_san_borja, recode_visit),
        q03_motor_vehicle = recode_motor(motor_vehicle),
        q05_company_work = recode_company(company_work),
        q06_trade_goods = recode_traders(traders),
        q07_speak_spanish = recode_spanish(speak_spanish),
        q08_education = recode_education(education),
        q09_electricity = recode_electricity(electricity),
        q10_television = recode_television(television),
        q11_cell_phone = recode_cellphone(cell_phone),
        q12_radio = recode_radio(radio),
        q13_church = sapply(church_attendance, recode_church),
        q14_hymns = sapply(know_hymns, recode_hymns),
        q15_sing = sapply(sing, recode_sing),
        q16_play_instrument = recode_instrument(play_instrument)
    ) %>%
    select(
        ID_clean,
        river_group,
        Gender,
        Age,
        q01_reside_town,
        q02_visit_city,
        q03_motor_vehicle,
        q05_company_work,
        q06_trade_goods,
        q07_speak_spanish,
        q08_education,
        q09_electricity,
        q10_television,
        q11_cell_phone,
        q12_radio,
        q13_church,
        q14_hymns,
        q15_sing,
        q16_play_instrument
    )


########################################################
# GLOBAL INTEGRATION SCORE
########################################################
question_maxima <- c(
    q01_reside_town = 1,
    q02_visit_city = 3,
    q03_motor_vehicle = 1,
    q05_company_work = 2,
    q06_trade_goods = 3,
    q07_speak_spanish = 1,
    q08_education = 12,
    q09_electricity = 1,
    q10_television = 1,
    q11_cell_phone = 2,   # smartphone level (3) was not collected
    q12_radio = 1,
    q13_church = 3,
    q14_hymns = 1,
    q15_sing = 3,
    q16_play_instrument = 1   # recoded as yes/no (0/1)
)

participant_data <- participant_data %>%
    rowwise() %>%
    mutate(global_integration = mean(
        c_across(all_of(names(question_maxima))) / question_maxima,
        na.rm = TRUE
    )) %>%
    ungroup()


########################################################
# OUTPUTS
########################################################
dir.create(dirname(OUTPUT_PATH), recursive = TRUE, showWarnings = FALSE)
write_csv(participant_data, OUTPUT_PATH)

cat('=== Recoded registration_gi_cleaned.csv ===\n')
cat(sprintf('Rows: %d\n\n', nrow(participant_data)))

for (variable in names(participant_data)[5:ncol(participant_data)]) {
    values <- participant_data[[variable]]
    cat(sprintf(
        '%-22s  range [%5.2f, %5.2f]  NAs: %d\n',
        variable,
        min(values, na.rm = TRUE),
        max(values, na.rm = TRUE),
        sum(is.na(values))
    ))
}

cat(sprintf(
    paste0(
        '\nGlobal integration: M = %.2f, SD = %.2f, ',
        'range [%.2f, %.2f], NAs: %d\n'
    ),
    mean(participant_data$global_integration, na.rm = TRUE),
    sd(participant_data$global_integration, na.rm = TRUE),
    min(participant_data$global_integration, na.rm = TRUE),
    max(participant_data$global_integration, na.rm = TRUE),
    sum(is.na(participant_data$global_integration))
))

codebook <- tribble(
    ~question_num, ~variable, ~question_text, ~coding,
    1, 'q01_reside_town',
    'Have you ever lived in any town outside your community for more than six months?',
    '0 = no, 1 = yes',
    2, 'q02_visit_city',
    'How often do you visit San Borja, Yucumo, Trinidad, or other larger cities?',
    '0 = never, 1 = once a year, 2 = once a month, 3 = every week or more',
    3, 'q03_motor_vehicle',
    'Do you own a motorcycle, car, or motorized canoe?',
    '0 = never, 0.5 = used to, 1 = yes',
    5, 'q05_company_work',
    'Have you worked for a company in the area in the last year (cattle, logging, trader)?',
    '0 = never, 1 = occasionally, 2 = often',
    6, 'q06_trade_goods',
    'How often do you buy, sell, or trade goods?',
    '0 = never, 1 = once a year, 2 = once a month, 3 = every week or more',
    7, 'q07_speak_spanish',
    'Do you speak Spanish?',
    '0 = no, 0.5 = little, 1 = fluent',
    8, 'q08_education',
    'What is the highest grade of schooling you have completed?',
    '0-12 for none to 12th grade',
    9, 'q09_electricity',
    'Do you have electricity in your home (grid, solar panel, or generator)?',
    '0 = never, 0.5 = used to, 1 = yes',
    10, 'q10_television',
    'Do you have a working television in your home?',
    '0 = never, 0.5 = used to, 1 = yes',
    11, 'q11_cell_phone',
    'Do you own a working cell phone? What type?',
    '0 = never, 1 = used to, 2 = yes (smartphone not distinguished)',
    12, 'q12_radio',
    'Do you have a working radio in your home?',
    '0 = never, 0.5 = used to, 1 = yes',
    13, 'q13_church',
    'How often do you attend church?',
    '0 = never, 1 = once a year, 2 = sometimes, 3 = every Sunday or more',
    14, 'q14_hymns',
    'How many Christian hymns do you know how to sing (either in Tsimane or Spanish)?',
    '0 = None, 0.5 = Some, 1 = Many',
    15, 'q15_sing',
    'Do you sing? If yes, where and how often?',
    'Liking for singing, reversed: 0 = not at all or never sings, 1 = not much, 2 = a little, 3 = a lot',
    16, 'q16_play_instrument',
    'Do you play a musical instrument? If yes, where and how often?',
    '0 = no, 1 = yes (only use was recorded, not frequency)'
)

write_csv(codebook, CODEBOOK_PATH)
cat(sprintf('\nCodebook written to %s\n', CODEBOOK_PATH))
