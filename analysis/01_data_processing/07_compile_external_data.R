#' Compile the six national indicators tested in the study for each country.
#'
#' KOF Globalisation Index, Human Development Index, urban population share,
#' learning-adjusted years of schooling, GDP per capita (PPP) and internet use.
#' Each series is reduced to the latest non-missing country observation, and
#' the year of that observation is kept beside each value. Only the countries
#' in the study are kept.
#'
#' Inputs (third-party downloads, not shared):
#'   - data/demographic/{education,economy,population,technology}/*.csv
#'   - data/demographic/composite/globalisation_index_KOFGI_2024_public.csv
#'   - data/demographic/composite/human_development_HDI.csv
#'   - data/public/meta/region.csv
#'
#' Outputs:
#'   - data/public/meta/national_indicators.csv
#'   - data/public/meta/national_indicators_provenance.csv

source('analysis/util/setup.R')


########################################################
# OUR WORLD IN DATA INDICATORS
########################################################
# year_max is applied before taking the latest year.

sources <- tribble(
    ~var,  ~path,                                                ~year_max, ~label,                              ~units,                            ~url,
    'edu', 'data/demographic/education/education.csv',           2025L,    'Learning-adjusted years of school', 'years',                           'https://ourworldindata.org/grapher/learning-adjusted-years-of-school-lays',
    'gdp', 'data/demographic/economy/gdp.csv',                   2025L,    'GDP per capita (PPP)',              '2021 international $ / person',  'https://ourworldindata.org/grapher/gdp-per-capita-worldbank',
    'urb', 'data/demographic/population/urbanisation.csv',       2025L,    'Urban population share',            'percent',                        'https://ourworldindata.org/grapher/share-of-population-urban',
    'web', 'data/demographic/technology/internet.csv',           2025L,    'Internet users',                    'percent of population',          'https://ourworldindata.org/grapher/share-of-individuals-using-the-internet'
)

owid <- pmap(sources, function(var, path, year_max, ...) {
    read_csv(path, show_col_types = FALSE) %>%
        latest_value(var, year_max = year_max, value_col = 4L) %>%
        rename(iso3 = Code, !!paste0(var, '_year') := Year)
})


########################################################
# KOF GLOBALISATION INDEX (0–100 composite of economic / social / political)
########################################################

glo <- read_csv(
    'data/demographic/composite/globalisation_index_KOFGI_2024_public.csv',
    show_col_types = FALSE
) %>%
    latest_value(
        'glo',
        code_col = 'code',
        year_col = 'year',
        value_col = 'KOFGI'
    ) %>%
    rename(iso3 = Code, glo_year = Year)


# Merge by iso3, attach iso2 / country name, drop regional aggregates
iso3_all <- unique(c(unlist(map(owid, ~ .$iso3)), glo$iso3))
full_demo <- tibble(iso3 = iso3_all)
for (df in owid) {
    full_demo <- left_join(full_demo, df, by = 'iso3')
}
full_demo <- left_join(full_demo, glo, by = 'iso3')

full_demo <- full_demo %>%
    filter(!is.na(iso3), nchar(iso3) == 3) %>%
    mutate(
        iso2    = countrycode::countrycode(iso3, 'iso3c', 'iso2c', warn = FALSE),
        country = countrycode::countrycode(iso3, 'iso3c', 'country.name', warn = FALSE),
        .before = iso3
    ) %>%
    # Drop regional aggregates and retired codes that do not map to iso2
    filter(!is.na(iso2))


########################################################
# UNDP HDI (HDR 2025 value; reference year 2023). Already keyed by iso2.
########################################################
hdi <- read_csv('data/demographic/composite/human_development_HDI.csv',
                show_col_types = FALSE) %>%
    transmute(iso2, hdi = value, hdi_year = 2023L)

full_demo <- full_demo %>%
    left_join(hdi, by = 'iso2') %>%
    select(
        iso2, iso3, country,
        edu, edu_year, gdp, gdp_year,
        urb, urb_year, web, web_year,
        glo, glo_year, hdi, hdi_year
    ) %>%
    filter(iso2 %in% load_region_meta('data/public/meta/region.csv')$iso2) %>%
    arrange(iso2)


########################################################
# PROVENANCE
########################################################
provenance <- bind_rows(
    sources %>%
        transmute(
            variable       = var,
            source_file    = path,
            source_column  = label,
            units          = units,
            selection_rule = sprintf(
                'Latest non-missing country observation with Year <= %s',
                year_max
            ),
            release        = 'Local OWID download',
            source_url     = url
        ),
    tibble(
        variable       = 'glo',
        source_file    = 'data/demographic/composite/globalisation_index_KOFGI_2024_public.csv',
        source_column  = 'KOFGI',
        units          = 'index (0-100)',
        selection_rule = 'Latest non-missing country observation (series ends 2022)',
        release        = 'KOF Globalisation Index 2024',
        source_url     = 'https://kof.ethz.ch/en/forecasts-and-indicators/indicators/kof-globalisation-index.html'
    ),
    tibble(
        variable       = 'hdi',
        source_file    = 'data/demographic/composite/human_development_HDI.csv',
        source_column  = 'value',
        units          = 'index (0-1)',
        selection_rule = 'HDR 2025 country value (reference year 2023)',
        release        = 'UNDP Human Development Report 2025',
        source_url     = 'https://hdr.undp.org/content/human-development-report-2025'
    )
)

# save the data and provenance
save_table(full_demo, 'data/public/meta/national_indicators.csv')
save_table(provenance, 'data/public/meta/national_indicators_provenance.csv')

message(sprintf(
    'Wrote %d countries to data/public/meta/national_indicators.csv (glo, hdi, urb, edu, gdp, web)',
    nrow(full_demo)
))
