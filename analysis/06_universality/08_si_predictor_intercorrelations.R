#' Supplementary figure: intercorrelations between societal predictors.
#'
#' Inputs:
#' - data/public/meta/national_indicators.csv
#' - results/06_universality/11_consonance_society_results.csv (society list)
#' - results/04_taste_similarity/predictor_mantel_collinearity.csv
#' Outputs:
#' - results/06_universality/predictor_intercorrelations.csv
#' - figures/06_universality/si_predictor_intercorrelations.{png,pdf}

source('analysis/util/setup.R')

NATIONAL <- c(glo = 'KOFGI', hdi = 'HDI', edu = 'Education', gdp = 'GDP',
              urb = 'Urbanisation', web = 'Internet')
DYADIC <- c(glo = 'Globalisation', edu = 'Education', lang = 'Language',
            rel = 'Religion', geo = 'Geography')

online <- read_csv('results/06_universality/11_consonance_society_results.csv',
                   show_col_types = FALSE) %>%
    filter(iso2 != 'Tsimane') %>%
    pull(iso2)
stopifnot(length(online) == 61)

predictors <- load_predictors('data/public/meta/national_indicators.csv') %>%
    filter(iso2 %in% online)

national <- tidyr::expand_grid(var1 = names(NATIONAL),
                               var2 = names(NATIONAL)) %>%
    rowwise() %>%
    mutate(
        n = sum(is.finite(predictors[[var1]]) & is.finite(predictors[[var2]])),
        r = cor(predictors[[var1]], predictors[[var2]],
                use = 'pairwise.complete.obs')
    ) %>%
    ungroup() %>%
    mutate(panel = 'a', lab1 = NATIONAL[var1], lab2 = NATIONAL[var2])

mantel <- read_csv('results/04_taste_similarity/predictor_mantel_collinearity.csv',
                   show_col_types = FALSE)
dyadic <- tidyr::expand_grid(var1 = names(DYADIC), var2 = names(DYADIC)) %>%
    left_join(bind_rows(mantel %>% select(var1, var2, r, n = n_countries),
                        mantel %>% select(var1 = var2, var2 = var1, r,
                                          n = n_countries)),
              by = c('var1', 'var2')) %>%
    mutate(r = if_else(var1 == var2, 1, r),
           panel = 'b', lab1 = DYADIC[var1], lab2 = DYADIC[var2])
stopifnot(!any(is.na(dyadic$r)))

save_table(bind_rows(national, dyadic) %>% filter(var1 != var2),
           'results/06_universality/predictor_intercorrelations.csv')

heat <- function(df, levels, title) {
    df %>%
        mutate(lab1 = factor(lab1, levels = levels),
               lab2 = factor(lab2, levels = rev(levels))) %>%
        filter(as.integer(lab1) <= length(levels) + 1 -
                   as.integer(lab2)) %>%
        ggplot(aes(lab1, lab2, fill = r)) +
        geom_tile(colour = 'white', linewidth = 0.4) +
        geom_text(aes(label = sprintf('%.2f', r),
                      colour = abs(r) > 0.6),
                  size = 2, family = 'Helvetica') +
        scale_fill_gradient2(low = COLOUR_PALETTE[2], mid = 'white',
                             high = COLOUR_PALETTE[1], limits = c(-1, 1),
                             name = 'r') +
        scale_colour_manual(values = c(`TRUE` = 'white', `FALSE` = 'black'),
                            guide = 'none') +
        coord_equal() +
        labs(x = NULL, y = NULL, title = title) +
        theme(axis.text.x = element_text(angle = 40, hjust = 1),
              axis.line = element_blank(), axis.ticks = element_blank(),
              plot.title = element_text(face = 'bold', hjust = 0),
              plot.title.position = 'plot')
}

p <- heat(national, unname(NATIONAL), 'a') +
    heat(dyadic, unname(DYADIC), 'b') +
    plot_layout(guides = 'collect', widths = c(6, 5))

save_plot('06_universality/si_predictor_intercorrelations', plot = p,
          size = 'full', height = 75, pdf = TRUE)

print(national %>% filter(var1 < var2) %>% select(lab1, lab2, r, n), n = 30)
print(dyadic %>% filter(var1 < var2) %>% select(lab1, lab2, r, n))
