#' Plot the global aesthetic-similarity MDS.
#'
#' Country coordinates from metric-free MDS are labelled and coloured by
#' geographic region without recomputing the embedding.
#'
#' Inputs:
#' - `processed/04_taste_similarity/aesthetic/global_aesthetics_mds.csv`
#'
#' Outputs:
#' - `figures/04_taste_similarity/global_aesthetic_mds.png`
#' - `source_data/Fig_3a.csv` (global MDS coordinates as plotted)

source('analysis/util/setup.R')

########################################################
# SETUP
########################################################
AESTHETIC_DIR <- 'processed/04_taste_similarity/aesthetic'
FIGURE_DIR <- '04_taste_similarity'

########################################################
# PLOTTING FUNCTION
########################################################
plot_aesthetic_mds <- function(mds_df) {
    ggplot(mds_df, aes(Dim.1, Dim.2, colour = region_colour)) +
        geom_point(size = 0.8) +
        ggrepel::geom_text_repel(
            aes(label = country_short),
            size = 2,
            max.overlaps = 80,
            segment.size = 0.2,
            box.padding = 0.2
        ) +
        scale_colour_identity() +
        labs(x = 'MDS 1', y = 'MDS 2') +
        theme(legend.position = 'none')
}


########################################################
# GLOBAL AESTHETIC SIMILARITY
########################################################
global_mds <- read_csv(
    file.path(AESTHETIC_DIR, 'global_aesthetics_mds.csv'),
    show_col_types = FALSE
)

p_global_mds <- plot_aesthetic_mds(global_mds)
save_source_data(
    p_global_mds$data %>%
        select(iso2, country, country_short, region, region_colour,
               Dim.1, Dim.2),
    'Fig_3a'
)

save_plot(
    file.path(FIGURE_DIR, 'global_aesthetic_mds'),
    plot = p_global_mds,
    size = 'full',
    height = 70
)


########################################################
# SENSE AND MODALITY AESTHETIC SIMILARITY (SI)
########################################################
# The Tsimane differ so much from every online population that, embedded jointly,
# they take up one MDS dimension and compress the online configuration. The
# online populations are therefore embedded on their own, and the Tsimane are
# added afterwards: config distances among online populations are regressed on
# their dissimilarities, the Tsimane's dissimilarities are mapped through that
# fit to target distances, and the Tsimane are placed where their distances to
# the online points best match those targets. Because that position lies far
# outside the online cloud, it is drawn at the panel edge in its true direction
# from the online centroid and marked off-scale.

region_meta_mds <- read_csv(file.path(AESTHETIC_DIR, 'global_aesthetics_mds.csv'),
                            show_col_types = FALSE) %>%
    distinct(iso2, country_short, region, region_colour)

place_outlier <- function(config, delta_online, delta_new) {
    d_conf <- as.matrix(dist(config))
    up <- upper.tri(d_conf)
    fit <- lm(d_conf[up] ~ delta_online[up])
    target <- coef(fit)[1] + coef(fit)[2] * delta_new
    loss <- function(x) sum((sqrt((config[, 1] - x[1])^2 + (config[, 2] - x[2])^2) - target)^2)
    centre <- colMeans(config)
    starts <- map(seq(0, 2 * pi, length.out = 13)[-13],
                  \(th) centre + mean(target) * c(cos(th), sin(th)))
    best <- map(starts, \(x0) optim(x0, loss)) %>% keep(\(o) o$convergence == 0)
    best[[which.min(map_dbl(best, 'value'))]]$par
}

online_mds <- function(group) {
    sim <- as.matrix(read_csv(file.path(AESTHETIC_DIR, sprintf('%s_sim.csv', group)),
                              show_col_types = FALSE))
    rownames(sim) <- colnames(sim)
    online <- setdiff(colnames(sim), 'Tsimane')
    fit <- run_iso_mds(1 - sim[online, online])
    points <- tibble(iso2 = online, Dim.1 = fit$points[, 1], Dim.2 = fit$points[, 2])
    tsimane_r <- NA_real_
    edge_ratio <- NA_real_
    if ('Tsimane' %in% colnames(sim)) {
        tsimane_r <- median(sim['Tsimane', online])
        pos <- place_outlier(fit$points, 1 - sim[online, online], 1 - sim['Tsimane', online])
        centre <- colMeans(fit$points)
        # Off-scale rule: the Tsimane are drawn just beyond the most distant online
        # population (1.12 x its distance from the centroid), never inside the cloud.
        r_online <- sqrt(rowSums(sweep(fit$points, 2, centre)^2))
        dv <- pos - centre
        r_t <- sqrt(sum(dv^2))
        edge_ratio <- r_t / max(r_online)
        shrink <- min(1, 1.12 * max(r_online) / r_t)
        points <- bind_rows(points, tibble(iso2 = 'Tsimane', Dim.1 = centre[1] + dv[1] * shrink,
                                           Dim.2 = centre[2] + dv[2] * shrink))
    }
    points <- points %>%
        left_join(region_meta_mds, by = 'iso2') %>%
        mutate(off_scale = iso2 == 'Tsimane',
               country_short = case_when(
                   !off_scale ~ country_short,
                   edge_ratio > 1.12 ~ 'Tsimane (off-scale)',
                   TRUE ~ 'Tsimane'))
    list(points = points, stress = fit$stress / 100, tsimane_r = tsimane_r,
         edge_ratio = edge_ratio, n = length(online))
}

groups <- c('visual', 'auditory', MODALITIES)
fits <- set_names(map(groups, online_mds), groups)
stopifnot(!anyNA(fits$visual$points$region))

region_levels <- bind_rows(map(fits, 'points')) %>% distinct(region, region_colour) %>%
    mutate(last = region == 'Small-scale') %>% arrange(last, region)
region_values <- set_names(region_levels$region_colour, region_levels$region)

sense_titles <- c(visual = 'Visual (shape, curvature, colour)',
                  auditory = 'Auditory (chord, melody)')
sense_panels <- map2(names(sense_titles), c('a', 'b'), function(g, tag) {
    plot_aesthetic_mds(fits[[g]]$points) +
        geom_point(data = filter(fits[[g]]$points, off_scale), shape = 17, size = 1.6) +
        labs(title = sense_titles[[g]], tag = tag) +
        theme(plot.title = element_text(size = 8, hjust = 0.5), aspect.ratio = 1)
})

modality_panels <- map2(MODALITIES, seq_along(MODALITIES), function(m, i) {
    p <- ggplot(fits[[m]]$points, aes(Dim.1, Dim.2, colour = region, shape = off_scale)) +
        geom_point(aes(size = off_scale)) +
        # Mark the Tsimane as off-scale in the panels where they were pulled in;
        # the label sits just above the triangle.
        geom_text(data = fits[[m]]$points %>%
                      filter(country_short == 'Tsimane (off-scale)') %>%
                      mutate(hj = if_else(Dim.1 > mean(fits[[m]]$points$Dim.1), 0.9, 0.1)),
                  aes(Dim.1, Dim.2, label = 'off-scale', hjust = hj), colour = 'grey30',
                  size = 1.8, vjust = -0.9, inherit.aes = FALSE) +
        scale_colour_manual(values = region_values, name = NULL, drop = FALSE,
                            limits = names(region_values)) +
        scale_shape_manual(values = c(`FALSE` = 16, `TRUE` = 17), guide = 'none') +
        scale_size_manual(values = c(`FALSE` = 0.9, `TRUE` = 1.6), guide = 'none') +
        guides(colour = guide_legend(nrow = 2, override.aes = list(size = 2))) +
        labs(title = str_to_title(m), x = 'MDS 1', y = if (i == 1) 'MDS 2' else NULL) +
        theme(plot.title = element_text(size = 8, hjust = 0.5),
              axis.text = element_blank(), axis.ticks = element_blank(),
              aspect.ratio = 1, legend.position = 'bottom')
    if (i == 1) p <- p + labs(tag = 'c')
    p
})

p_sense_mds <- wrap_plots(sense_panels, nrow = 1) /
    (wrap_plots(modality_panels, nrow = 1) + plot_layout(guides = 'collect') &
         theme(legend.position = 'bottom')) +
    plot_layout(heights = c(2.6, 1))

save_plot(
    file.path(FIGURE_DIR, 'modality_mds'),
    plot = p_sense_mds,
    size = 'full',
    height = 150
)

mds_summary <- imap_dfr(fits, \(f, g) tibble(group = g, n_online = f$n,
                                              stress = f$stress,
                                              tsimane_median_r = f$tsimane_r,
                                              tsimane_distance_vs_edge = f$edge_ratio))
save_table(mds_summary, 'results/04_taste_similarity/sense_modality_mds_summary.csv')
print(mds_summary)
