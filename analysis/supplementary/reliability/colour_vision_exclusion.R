#' Sensitivity of colour taste spaces to colour-vision screening.
#' Private: needs the identifiable trial files and raw PsyNet exports, which
#' are not shared, so this check runs only on the authors' machine.
#'
#' Method: Rebuild each online population's 300 x 300 colour taste space after
#' excluding participants who answered fewer than 4 of the 6 Ishihara plates
#' correctly or reported diagnosed colour blindness, then correlate each map
#' (and the equally weighted global map) with the primary map. z-scores are
#' within participant, so excluding whole participants leaves the remaining
#' ratings unchanged. Tsimane used a different, simplified colour check and is
#' not screened here.
#'
#' Inputs:
#'   - data/private/clean/experiment_data.csv (response timeouts excluded)
#'   - data/private/clean/prescreen_data.csv (Ishihara plate scores)
#'   - data/experiment/main/<ISO2>/<batch>/regular/data/Response.csv
#'     (self-reported colour blindness, question 'color_blind')
#'   - processed/02_taste_space/by_iso2_high/<ISO2>_colour.csv (primary maps)
#' Outputs:
#'   - processed/_extra/colour_vision_exclusion/<ISO2>_colour.csv
#'   - results/extra_reliability/colour_vision_exclusion_by_country.csv
#'   - results/extra_reliability/colour_vision_exclusion_summary.csv

source('analysis/util/setup.R')
suppressPackageStartupMessages(library(parallel))

ISHIHARA_MIN_CORRECT <- 4L
N_GRID <- 300L
PRIMARY_DIR <- 'processed/02_taste_space/by_iso2_high'
MAP_DIR <- 'processed/_extra/colour_vision_exclusion'
RESULTS_DIR <- 'results/extra_reliability'
N_CORES <- as.integer(Sys.getenv('N_CORES', detect_cores()))
dir.create(MAP_DIR, recursive = TRUE, showWarnings = FALSE)
dir.create(RESULTS_DIR, recursive = TRUE, showWarnings = FALSE)

# Localised 'yes' labels of the colour-blindness question across the 39
# deployment languages; every other recorded answer is a 'no'.
YES_LABELS <- c(
    'Yes', 'Sí', 'Sì', 'Sim', 'Oui', 'Ja', 'Jah', 'Jā', 'Kyllä', 'Da', 'Да',
    'Так', 'Tak', 'Áno', 'Ano', 'Taip', 'Igen', 'Evet', 'Ναι', 'כן', 'نعم',
    'Ya', 'ใช่', 'Ndio', 'Oo', 'Có', '예', 'はい', '是'
)


########################################################
# DATA
########################################################
ratings <- load_experiment_data(
    'data/private/clean/experiment_data.csv',
    modalities = 'colour',
    columns = c('iso2', 'type', 'batch_id', 'participant_id',
                'local_participant_id', 'stim1', 'stim2', 'z_answer',
                'failed', 'failed_reason'),
    exclude_failed = TRUE
) %>%
    filter(iso2 != 'Tsimane', is.finite(z_answer))

ishihara <- read_csv('data/private/clean/prescreen_data.csv', show_col_types = FALSE) %>%
    filter(type == 'colour') %>%
    select(participant_id, colour_vision_n, colour_vision_correct)

response_paths <- ratings %>%
    distinct(iso2, batch_id) %>%
    mutate(path = file.path('data/experiment/main', iso2, batch_id,
                            'regular/data/Response.csv'))
stopifnot(all(file.exists(response_paths$path)))

self_report <- pmap_dfr(response_paths, function(iso2, batch_id, path) {
    read_csv(path, col_types = cols(.default = col_character()),
             col_select = c('participant_id', 'question', 'answer')) %>%
        filter(question == 'color_blind') %>%
        transmute(
            participant_id = paste(batch_id, participant_id, sep = '_'),
            self_report_answer = answer
        )
}) %>%
    group_by(participant_id) %>%
    summarise(self_report_answer = last(self_report_answer), .groups = 'drop')

participants <- ratings %>%
    distinct(iso2, participant_id) %>%
    left_join(ishihara, by = 'participant_id') %>%
    left_join(self_report, by = 'participant_id') %>%
    mutate(
        fails_ishihara = !is.na(colour_vision_correct) &
            colour_vision_correct < ISHIHARA_MIN_CORRECT,
        reports_colour_blind = self_report_answer %in% YES_LABELS,
        excluded = fails_ishihara | reports_colour_blind
    )

screen_counts <- participants %>%
    summarise(
        n_participants = n(),
        n_missing_ishihara = sum(is.na(colour_vision_correct)),
        n_missing_self_report = sum(is.na(self_report_answer)),
        n_fails_ishihara = sum(fails_ishihara),
        n_reports_colour_blind = sum(reports_colour_blind),
        n_excluded = sum(excluded),
        pct_excluded = 100 * mean(excluded)
    )
print(screen_counts)

retained <- ratings %>%
    semi_join(participants %>% filter(!excluded), by = 'participant_id')


########################################################
# MAPS AND CORRELATIONS
########################################################
countries <- sort(unique(ratings$iso2))
by_country <- mclapply(countries, function(iso) {
    primary <- read_csv(file.path(PRIMARY_DIR, sprintf('%s_colour.csv', iso)),
                        show_col_types = FALSE)
    screened <- kernel_smooth(
        retained %>% filter(iso2 == iso),
        range = RANGES$colour, n_grid = N_GRID,
        Dx = DX_DEFAULT, l = L_DEFAULT, period = 360
    )
    stopifnot(nrow(primary) == nrow(screened),
              isTRUE(all.equal(primary$x, screened$x)),
              isTRUE(all.equal(primary$y, screened$y)))
    write_csv(screened %>% mutate(iso2 = iso, .before = 1),
              file.path(MAP_DIR, sprintf('%s_colour.csv', iso)))
    tibble(iso2 = iso, r = cor(primary$value, screened$value))
}, mc.cores = N_CORES) %>%
    bind_rows()

counts_by_country <- participants %>%
    group_by(iso2) %>%
    summarise(n_participants = n(), n_excluded = sum(excluded),
              .groups = 'drop')
by_country <- by_country %>% left_join(counts_by_country, by = 'iso2')
save_table(by_country,
           file.path(RESULTS_DIR, 'colour_vision_exclusion_by_country.csv'))

mean_map <- function(dir, isos) {
    maps <- map(isos, \(iso) read_csv(file.path(dir, sprintf('%s_colour.csv', iso)),
                                      show_col_types = FALSE)$value)
    Reduce(`+`, maps) / length(maps)
}
global_r <- cor(mean_map(PRIMARY_DIR, countries), mean_map(MAP_DIR, countries))

summary <- screen_counts %>%
    mutate(
        n_countries = length(countries),
        r_median = median(by_country$r),
        r_min = min(by_country$r),
        r_min_country = by_country$iso2[which.min(by_country$r)],
        r_max = max(by_country$r),
        r_global_online = global_r
    )
save_table(summary, file.path(RESULTS_DIR, 'colour_vision_exclusion_summary.csv'))
print(summary, width = Inf)
